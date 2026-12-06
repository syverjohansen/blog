"""Opt-in Odds-API.io GET snapshots. Private storage only; no publication or bets.

Official contract: https://docs.odds-api.io/guides/outrights
No network happens on import. One invocation performs at most one API request.
"""
from __future__ import annotations

import argparse
from datetime import datetime, timezone
from decimal import Decimal, InvalidOperation
import gzip
import hashlib
import http.client
import io
import json
import os
from pathlib import Path
import stat
import sys
from urllib.parse import urlencode, unquote
import uuid

SCHEMA = "daehl-e.odds-api-private-snapshot/v1"
HOST = "api.odds-api.io"
SPORTS = {"cross-country", "biathlon"}
MARKETS = {"Winner", "Top 3", "Top 10"}
MAX_BYTES = 16 * 1024 * 1024
ATTRIBUTION = {"text": "Market prices: Odds-API.io",
               "url": "https://odds-api.io/outrights/winter-sports",
               "rel": None}


class CaptureError(ValueError):
    """Safe diagnostic: never contains response bodies, URLs or credentials."""
    def __init__(self, message, *, failure_durable=None):
        super().__init__(message)
        self.failure_durable = failure_durable


def utc_now():
    return datetime.now(timezone.utc).isoformat()


def canonical(value):
    return json.dumps(value, ensure_ascii=False, sort_keys=True,
                      separators=(",", ":"), allow_nan=False).encode("utf-8")


def instant(value):
    if not isinstance(value, str):
        raise CaptureError("missing or invalid provider timestamp")
    try:
        parsed = datetime.fromisoformat(value.replace("Z", "+00:00"))
        if parsed.tzinfo is None:
            raise ValueError()
        return parsed
    except ValueError:
        raise CaptureError("missing or invalid provider timestamp") from None


def native_id(value):
    if type(value) is int and value > 0:
        return str(value)
    if isinstance(value, str) and value.isascii() and value.isdigit() and int(value) > 0:
        return value
    raise CaptureError("invalid provider native ID")


def request_spec(action, *, sport=None, outright_id=None, bookmakers=None,
                 status="pending,live"):
    """Closed GET allowlist. No bookmaker/account mutation endpoints."""
    if action == "list":
        if sport not in SPORTS or not isinstance(status, str) or not set(status.split(",")) <= {
                "pending", "live", "settled", "cancelled"} or not status:
            raise CaptureError("invalid sport or status")
        return "/outrights", {"sport": sport, "kind": "race", "status": status}
    if action == "selected-bookmakers":
        return "/bookmakers/selected", {}
    if action not in {"odds", "results"}:
        raise CaptureError("unsupported read-only action")
    params = {"id": native_id(outright_id)}
    if action == "odds":
        if not isinstance(bookmakers, list) or not 1 <= len(bookmakers) <= 30:
            raise CaptureError("supply one to thirty exact selected bookmaker names")
        if any(
                not isinstance(b, str) or not b.strip() or "," in b or len(b) > 100
                for b in bookmakers) or len(set(bookmakers)) != len(bookmakers):
            raise CaptureError("invalid bookmaker names")
        params["bookmakers"] = ",".join(bookmakers)
    return "/outrights/" + action, params


class Client:
    """Fixed HTTPS host, query authentication, no redirect/retry or URL logging."""
    def __init__(self, api_key, *, connection_factory=http.client.HTTPSConnection):
        if not isinstance(api_key, str) or not api_key.strip():
            raise CaptureError("ODDS_API_KEY is required")
        self.__key = api_key
        self.__connection_factory = connection_factory

    @classmethod
    def from_env(cls):
        return cls(os.environ.get("ODDS_API_KEY"))

    def reject_secret(self, raw, parsed=None):
        def inspect(text):
            # JSON decoding must precede this check too: \\u0025 can hide %XX.
            # Fail closed on excessive reversible nesting rather than persist it.
            for _ in range(16):
                if self.__key in text:
                    raise CaptureError("response contains credential material; not retained")
                decoded = unquote(text)
                if decoded == text:
                    return
                text = decoded
            raise CaptureError("excessively encoded response material; not retained")
        inspect(raw.decode("utf-8", errors="replace"))
        stack = [parsed]
        while stack:
            node = stack.pop()
            if isinstance(node, str):
                inspect(node)
            elif isinstance(node, dict):
                stack.extend(node.keys())
                stack.extend(node.values())
            elif isinstance(node, list):
                stack.extend(node)

    def get(self, endpoint, params):
        allowed = {"/outrights", "/outrights/odds", "/outrights/results",
                   "/bookmakers/selected"}
        if endpoint not in allowed or "apiKey" in params:
            raise CaptureError("invalid internal request")
        self.reject_secret(canonical(params))
        conn = None
        try:
            conn = self.__connection_factory(HOST, timeout=20)
            target = "/v3" + endpoint + "?" + urlencode({**params, "apiKey": self.__key})
            started = utc_now()
            conn.request("GET", target, headers={"Accept": "application/json",
                                                "Accept-Encoding": "gzip"})
            response = conn.getresponse()
            status = response.status
            # Never retain error bodies (which can echo authenticated URLs).
            if status != 200:
                raise CaptureError("provider HTTP " + str(status) + "; no retry")
            compressed = response.read(MAX_BYTES + 1)
            if len(compressed) > MAX_BYTES:
                raise CaptureError("provider response exceeds size bound")
            if response.getheader("Content-Encoding", "").lower() == "gzip":
                with gzip.GzipFile(fileobj=io.BytesIO(compressed)) as zipped:
                    raw = zipped.read(MAX_BYTES + 1)
            else:
                raw = compressed
            if len(raw) > MAX_BYTES:
                raise CaptureError("decompressed response exceeds size bound")
            self.reject_secret(raw)
            def unique_object(pairs):
                value = {}
                for key, item in pairs:
                    if key in value:
                        raise CaptureError("duplicate provider JSON field; body not retained")
                    value[key] = item
                return value
            parsed = json.loads(raw, object_pairs_hook=unique_object, parse_constant=lambda _: (_ for _ in ()).throw(
                CaptureError("nonfinite provider JSON")))
            self.reject_secret(raw, parsed)
            if isinstance(parsed, dict) and "error" in parsed:
                raise CaptureError("provider error response; body not retained")
            headers = {key: response.getheader(key) for key in (
                "Date", "x-ratelimit-limit", "x-ratelimit-remaining", "x-ratelimit-reset")
                if response.getheader(key) is not None}
            self.reject_secret(canonical(headers))
            return raw, parsed, {"request_started_at": started,
                                 "received_at": utc_now(), "http_status": status,
                                 "response_headers": headers}
        except CaptureError:
            raise
        except Exception:
            # Suppress provider errors / exceptions whose repr could embed query keys.
            raise CaptureError("provider transport or JSON failure; no retry") from None
        finally:
            if conn is not None:
                try:
                    conn.close()
                except Exception:
                    pass


def _check_directory(fd, name, *, private_leaf=False):
    node = os.fstat(fd)
    if not stat.S_ISDIR(node.st_mode) or node.st_uid not in {0, os.getuid()}:
        raise CaptureError("private store has an untrusted ancestor owner")
    # Sticky, root/owner-owned shared directories protect the next owned child
    # from unrelated writers. Non-sticky group/world-write ancestors do not.
    if node.st_mode & (stat.S_IWGRP | stat.S_IWOTH) and not node.st_mode & stat.S_ISVTX:
        raise CaptureError("private store has an untrusted writable ancestor")
    if private_leaf and (node.st_uid != os.getuid() or stat.S_IMODE(node.st_mode) != 0o700):
        raise CaptureError("private root must be owner-owned mode 0700")
    try:
        os.stat(".git", dir_fd=fd, follow_symlinks=False)
    except FileNotFoundError:
        pass
    else:
        raise CaptureError("private store must be outside Git and site output trees")
    if name in {"static", "public", "content"}:
        raise CaptureError("private store must be outside Git and site output trees")
    return node.st_dev, node.st_ino


def _open_directory_chain(path, *, create=False):
    """Walk from / using checked directory FDs; never resolve ancestor symlinks."""
    flags = os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW
    fd = os.open("/", flags)
    chain = []
    try:
        chain.append(_check_directory(fd, "/"))
        parts = path.parts[1:]
        for index, part in enumerate(parts):
            if create:
                try:
                    os.mkdir(part, mode=0o700, dir_fd=fd)
                except FileExistsError:
                    pass
            child = os.open(part, flags, dir_fd=fd)
            os.close(fd)
            fd = child
            chain.append(_check_directory(fd, part, private_leaf=index == len(parts) - 1))
        if not parts:
            _check_directory(fd, "/", private_leaf=True)
        return fd, chain
    except BaseException:
        os.close(fd)
        raise


class PrivateDirectory:
    """Pinned directory inode plus checked absolute-chain identity, not a pathname IO handle."""
    def __init__(self, path, fd, chain):
        self.path, self.fd, self.chain = path, fd, chain

    @classmethod
    def open(cls, path, *, create=False):
        path = Path(os.path.abspath(Path(path).expanduser()))
        fd, chain = _open_directory_chain(path, create=create)
        return cls(path, fd, chain)

    def validate(self):
        fd, chain = _open_directory_chain(self.path)
        try:
            if chain != self.chain or _check_directory(self.fd, self.path.name, private_leaf=True) != chain[-1]:
                raise CaptureError("private store path identity changed")
        finally:
            os.close(fd)

    def child(self, name):
        self.validate()
        os.mkdir(name, mode=0o700, dir_fd=self.fd)
        fd = os.open(name, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW, dir_fd=self.fd)
        try:
            identity = _check_directory(fd, name, private_leaf=True)
            child = PrivateDirectory(self.path / name, fd, [*self.chain, identity])
            child.validate()
            return child
        except BaseException:
            os.close(fd)
            raise

    def __enter__(self):
        return self

    def __exit__(self, *_):
        os.close(self.fd)


def private_root(path):
    """Compatibility validator; capture keeps its own open anchored directory."""
    try:
        with PrivateDirectory.open(path, create=True) as directory:
            return directory.path
    except OSError:
        raise CaptureError("private directory unavailable or unsafe") from None


def write_private(directory, name, raw):
    # All names are internal constants, all directories are exclusive UUID roots.
    if not isinstance(directory, PrivateDirectory):
        with PrivateDirectory.open(directory) as anchored:
            return write_private(anchored, name, raw)
    if Path(name).name != name or name in {".", ".."}:
        raise CaptureError("invalid internal private filename")
    directory.validate()
    fd = os.open(name, os.O_WRONLY | os.O_CREAT | os.O_EXCL | os.O_NOFOLLOW,
                 0o600, dir_fd=directory.fd)
    with os.fdopen(fd, "wb") as out:
        out.write(raw)
        out.flush()
        os.fsync(out.fileno())
    directory.validate()


def event_metadata(event, *, results_response=False):
    if not isinstance(event, dict):
        raise CaptureError("provider event is not an object")
    sport = event.get("sport", {}).get("slug")
    if (sport not in SPORTS and not (results_response and sport is None)) or event.get("kind") != "race":
        raise CaptureError("unsupported sport or standings target")
    if event.get("date") is not None or not results_response:
        instant(event.get("date"))
    if event.get("gender") not in {"men", "women"}:
        raise CaptureError("winter gender missing")
    if not isinstance(event.get("discipline"), str) or not event["discipline"]:
        raise CaptureError("winter discipline missing")
    count = event.get("bookmakerCount")
    if count is not None and (type(count) is not int or count < 0):
        raise CaptureError("invalid bookmaker count")
    if event.get("name") is not None and not isinstance(event["name"], str):
        raise CaptureError("invalid provider event name")
    return {"provider_outright_id": native_id(event.get("id")),
            **{k: event.get(k) for k in ("name", "date", "status", "kind", "gender", "discipline")},
            "sport": sport, "provider_bookmaker_count": event.get("bookmakerCount")}


def binding_for(event, bindings):
    """Explicit event-scoped ID binding only. Names are never automatic joins."""
    if bindings is None:
        return None, {}
    required = {"provider_outright_id", "canonical_event_id", "sport", "kind",
                "gender", "discipline", "date", "review_receipt_sha256", "athletes"}
    if not isinstance(bindings, dict) or set(bindings) != required:
        raise CaptureError("binding fieldset mismatch")
    # Results API deliberately omits sport/date; do not invent provider evidence.
    if bindings["sport"] not in SPORTS:
        raise CaptureError("invalid binding sport")
    instant(bindings["date"])
    if any(event[k] is not None and bindings[k] != event[k] for k in (
            "provider_outright_id", "sport", "kind", "gender", "discipline", "date")):
        raise CaptureError("event binding contradicts provider event")
    if not isinstance(bindings["canonical_event_id"], str) or not bindings["canonical_event_id"]:
        raise CaptureError("canonical event ID missing")
    def digest(value):
        return isinstance(value, str) and len(value) == 64 and all(c in "0123456789abcdef" for c in value)
    if not digest(bindings["review_receipt_sha256"]) or not isinstance(bindings["athletes"], list):
        raise CaptureError("binding review receipt missing")
    athletes = {}; canonical_ids = set()
    for row in bindings["athletes"]:
        if not isinstance(row, dict) or set(row) != {
                "provider_participant_id", "canonical_athlete_id", "evidence_sha256"}:
            raise CaptureError("athlete binding fieldset mismatch")
        pid = native_id(row["provider_participant_id"]); aid = row["canonical_athlete_id"]
        if pid in athletes or not isinstance(aid, str) or not aid or aid in canonical_ids or not digest(row["evidence_sha256"]):
            raise CaptureError("duplicate or invalid athlete binding")
        canonical_ids.add(aid); athletes[pid] = aid
    return bindings["canonical_event_id"], athletes


def normalize(action, payload, bindings=None):
    if action == "selected-bookmakers":
        if not isinstance(payload, dict):
            raise CaptureError("selected bookmakers response must be an object")
        return {"provider_selected_bookmakers": payload, "used_for_prices": False}
    if action == "list":
        if not isinstance(payload, list):
            raise CaptureError("outright listing must be an array")
        events = [event_metadata(e) for e in payload]
        if len({e["provider_outright_id"] for e in events}) != len(events):
            raise CaptureError("duplicate provider event")
        return {"events": events, "event_mapping_status": "unmatched"}
    event = event_metadata(payload, results_response=action == "results")
    canonical_event, athletes = binding_for(event, bindings)
    out = {"event": event, "canonical_event_id": canonical_event,
           "event_mapping_status": "explicit_supplied_binding" if canonical_event else "unmatched",
           "binding_is_independently_approved": False, "observations": [],
           "results": [], "winners": None, "unsupported_markets": [],
           "event_context_gaps": [k for k in ("sport", "date") if event[k] is None],
           "coverage_gaps": {"missing_markets_by_bookmaker": {},
                             "missing_requested_bookmakers": None}}
    def identity(row):
        pid = native_id(row.get("participantId"))
        if row.get("label") is not None and not isinstance(row["label"], str):
            raise CaptureError("invalid provider participant label")
        return {"provider_participant_id": pid, "label": row.get("label"),
                "canonical_athlete_id": athletes.get(pid),
                "identity_status": "explicit_supplied_binding" if pid in athletes else "unmatched"}
    if action == "odds":
        books = payload.get("bookmakers")
        if not isinstance(books, dict):
            raise CaptureError("bookmaker payload missing")
        seen = set()
        for book, markets in books.items():
            if not isinstance(book, str) or not isinstance(markets, list):
                raise CaptureError("invalid bookmaker markets")
            out["coverage_gaps"]["missing_markets_by_bookmaker"][book] = sorted(
                MARKETS - {m.get("name") for m in markets})
            for market in markets:
                name = market.get("name")
                if name not in MARKETS:
                    out["unsupported_markets"].append({"bookmaker": book, "market": name})
                    continue
                instant(market.get("updatedAt"))
                if not isinstance(market.get("odds"), list):
                    raise CaptureError("runner prices missing")
                for runner in market["odds"]:
                    ident = identity(runner); key = (book, name, ident["provider_participant_id"])
                    if key in seen:
                        raise CaptureError("duplicate bookmaker market participant")
                    seen.add(key)
                    value = runner.get("odds")
                    try:
                        if not isinstance(value, str) or not Decimal(value).is_finite() or Decimal(value) <= 1:
                            raise ValueError()
                    except (InvalidOperation, ValueError):
                        raise CaptureError("invalid decimal back odds") from None
                    lay = runner.get("layOdds")
                    if lay is not None:
                        try:
                            if not isinstance(lay, str) or not Decimal(lay).is_finite() or Decimal(lay) <= 1:
                                raise ValueError()
                        except (InvalidOperation, ValueError):
                            raise CaptureError("invalid decimal lay odds") from None
                    out["observations"].append({**ident, "bookmaker": book, "market": name,
                        "decimal_back_odds": value, "decimal_lay_odds": runner.get("layOdds"),
                        "provider_updated_at": market["updatedAt"],
                        "de_vig_probability": None, "field_completeness": "unknown",
                        "tie_rule": "bookmaker_dead_heat", "comparison_ready": False})
    elif action == "results":
        if not isinstance(payload.get("results"), list) or not isinstance(payload.get("winners"), dict):
            raise CaptureError("provider results missing")
        seen = set()
        for row in payload["results"]:
            ident = identity(row); pid = ident["provider_participant_id"]
            if pid in seen:
                raise CaptureError("duplicate result participant")
            seen.add(pid)
            position = row.get("position")
            if position is not None and (type(position) is not int or position < 1):
                raise CaptureError("invalid result position")
            out["results"].append({**ident, "position": position, "status": row.get("status"),
                                   "tied": row.get("tied"), "madeCut": row.get("madeCut")})
        winners = {}
        for name, ids in payload["winners"].items():
            if not isinstance(name, str) or not isinstance(ids, list):
                raise CaptureError("invalid provider winners list")
            winners[name] = [native_id(i) for i in ids]
            if len(set(winners[name])) != len(ids):
                raise CaptureError("duplicate provider winner ID")
        out["winners"] = winners
        out["settlement_confirmed"] = event["status"] == "settled"
        out["bookmaker_payout_rules_applied"] = False
    return out


def capture(client, root, action, *, bindings=None, **kwargs):
    endpoint, params = request_spec(action, **kwargs)
    request = {"endpoint": endpoint, "params": params, "method": "GET"}
    client.reject_secret(canonical({"request": request, "bindings": bindings}))
    capture_id = datetime.now(timezone.utc).strftime("%Y%m%dT%H%M%S") + "-" + uuid.uuid4().hex
    with PrivateDirectory.open(root, create=True) as parent:
        with parent.child(capture_id) as directory:
            return _capture_in_directory(client, directory, capture_id, action,
                                         request, bindings)


def _capture_in_directory(client, directory, capture_id, action, request, bindings):
    endpoint, params = request["endpoint"], request["params"]
    attempt_durable = False
    request_started = False
    response_retention = "none"
    snapshot_retention = "none"
    try:
        write_private(directory, "attempt.json", canonical({"schema": SCHEMA,
            "capture_id": capture_id, "created_at": utc_now(), "request": request,
            "request_limit": 1, "retry": False, "status": "planned"}))
        attempt_durable = True
        request_started = True
        raw, payload, transport = client.get(endpoint, params)
        response_retention = "possible_partial"
        write_private(directory, "response.json", raw)
        response_retention = "complete"
        try:
            normalized = normalize(action, payload, bindings)
            if action in {"odds", "results"} and normalized["event"]["provider_outright_id"] != params["id"]:
                raise CaptureError("response outright ID differs from request")
            if action == "list" and any(e["sport"] != params["sport"] for e in normalized["events"]):
                raise CaptureError("response sport differs from request")
            if action == "odds":
                normalized["coverage_gaps"]["missing_requested_bookmakers"] = sorted(
                    set(params["bookmakers"].split(",")) - set(payload["bookmakers"]))
        except CaptureError:
            raise
        except Exception:
            raise CaptureError("unsupported provider schema; raw response retained privately") from None
        snapshot = {"schema": SCHEMA, "capture_id": capture_id,
            "private_only": True, "request": request, "transport": transport,
            "raw_response_sha256": hashlib.sha256(raw).hexdigest(),
            "binding_sha256": hashlib.sha256(canonical(bindings)).hexdigest() if bindings else None,
            "bindings": bindings, "normalized": normalized,
            "timestamp_authority": "producer_clock_not_independent_retention",
            "independent_retention": None, "comparison_ready": False,
            "attribution": ATTRIBUTION}
        client.reject_secret(canonical(snapshot))
        snapshot_retention = "possible_partial"
        write_private(directory, "snapshot.json", canonical(snapshot))
        snapshot_retention = "complete"
        write_private(directory, "outcome.json", canonical({"status": "captured_private",
            "snapshot_sha256": hashlib.sha256(canonical(snapshot)).hexdigest(), "completed_at": utc_now()}))
        return {"capture_id": capture_id, "status": "captured_private",
                "raw_response_sha256": snapshot["raw_response_sha256"], "comparison_ready": False}
    except (CaptureError, OSError) as exc:
        # Never echo OS exceptions, paths, provider text or injected messages.
        # One best-effort outcome write; never repeat the provider request.
        outcome = {"status": "failed_no_retry", "reason": "capture_failed_no_retry",
                   "category": "storage" if isinstance(exc, OSError) else "contract_or_transport",
                   "attempt_durable": attempt_durable, "request_started": request_started,
                   "response_retention": response_retention,
                   "snapshot_retention": snapshot_retention, "completed_at": utc_now()}
        try:
            write_private(directory, "outcome.json", canonical(outcome))
        except (CaptureError, OSError):
            raise CaptureError("capture failed; failure outcome is undurable; no retry",
                               failure_durable=False) from None
        raise CaptureError("capture failed; owner-only failure outcome recorded; no retry",
                           failure_durable=True) from None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=["list", "selected-bookmakers", "odds", "results"])
    parser.add_argument("--sport", choices=sorted(SPORTS))
    parser.add_argument("--id", dest="outright_id")
    parser.add_argument("--bookmaker", action="append", dest="bookmakers")
    parser.add_argument("--status", default="pending,live")
    parser.add_argument("--bindings", type=Path)
    parser.add_argument("--store-root", type=Path, default=Path.home() / "Library/Application Support/daehl-e/odds-api-private")
    args = parser.parse_args()
    try:
        bindings = json.loads(args.bindings.read_text()) if args.bindings else None
        result = capture(Client.from_env(), args.store_root, args.action, bindings=bindings,
                         sport=args.sport, outright_id=args.outright_id,
                         bookmakers=args.bookmakers, status=args.status)
        print(json.dumps(result))  # Strict metadata allowlist; no raw prices/labels/key.
        return 0
    except CaptureError as exc:
        if exc.failure_durable is True:
            message = "Capture failed; owner-only failure outcome recorded. No retry."
        elif exc.failure_durable is False:
            message = "Capture failed; failure outcome could not be persisted (undurable). No retry."
        else:
            message = "Capture preflight failed before a durable outcome. No retry."
        print(message, file=sys.stderr)
        return 2
    except (OSError, ValueError):
        print("Capture failed before a durable outcome. No retry.", file=sys.stderr)
        return 2


if __name__ == "__main__":
    raise SystemExit(main())
