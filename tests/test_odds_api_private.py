"""Synthetic contract/security fixtures only. No real key, provider IO or prices."""
import copy
import gzip
import hashlib
import io
import json
import os
from pathlib import Path
import stat
import tempfile
import unittest
from unittest.mock import patch
from types import SimpleNamespace

from jsonschema import Draft202012Validator, FormatChecker

from pipelines import odds_api_private as api


KEY = "SYNTHETIC-TEST-KEY-NEVER-A-CREDENTIAL"


def event():
    return {"id": 1701, "name": "Synthetic women's sprint", "date": "2026-12-12T10:00:00Z",
            "status": "pending", "sport": {"slug": "cross-country"}, "kind": "race",
            "gender": "women", "discipline": "sprint"}


def odds():
    # Entirely invented athletes, bookmaker and prices, not vendor raw tables.
    return {**event(), "bookmakers": {"SyntheticBook": [
        {"name": market, "updatedAt": "2026-12-11T11:00:00Z", "odds": [
            {"participantId": 91001, "label": "Fixture One", "odds": "2.50"},
            {"participantId": 91002, "label": "Fixture Two", "odds": "4.00", "layOdds": "4.20"}]}
        for market in ["Winner", "Top 3", "Top 10"]]}}


def results():
    return {**event(), "status": "settled", "results": [
        {"participantId": 91001, "label": "Fixture One", "position": 3,
         "tied": True, "madeCut": None, "status": "finished"},
        {"participantId": 91002, "label": "Fixture Two", "position": None,
         "tied": False, "madeCut": None, "status": "dnf"}],
        "winners": {"Winner": [], "Top 3": [91001], "Top 10": [91001]}}


def binding():
    e = api.event_metadata(event())
    return {**{k: e[k] for k in ["provider_outright_id", "sport", "kind", "gender", "discipline", "date"]},
            "canonical_event_id": "research:synthetic:event", "review_receipt_sha256": "a" * 64,
            "athletes": [{"provider_participant_id": "91001", "canonical_athlete_id": "legacy-001",
                          "evidence_sha256": "b" * 64}]}


class FakeResponse:
    def __init__(self, payload, status=200, compressed=False, raw=None):
        self.status = status
        self.raw = raw if raw is not None else api.canonical(payload)
        if compressed:
            self.raw = gzip.compress(self.raw)
        self.headers = {"Date": "Fri, 11 Dec 2026 11:01:00 GMT", "x-ratelimit-limit": "5000"}
        if compressed:
            self.headers["Content-Encoding"] = "gzip"
        self.reads = 0

    def getheader(self, name, default=None):
        return self.headers.get(name, default)

    def read(self, limit):
        self.reads += 1
        return self.raw[:limit]


class FakeConnection:
    def __init__(self, response):
        self.response = response
        self.requests = []
        self.closed = False

    def request(self, method, target, headers):
        self.requests.append((method, target, headers))

    def getresponse(self):
        return self.response

    def close(self):
        self.closed = True


class PrivateOddsTests(unittest.TestCase):
    def setUp(self):
        network_guard = patch("socket.socket", side_effect=AssertionError("fixture network forbidden"))
        network_guard.start()
        self.addCleanup(network_guard.stop)
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name).resolve() / "owner-private"

    def client(self, payload, **kwargs):
        response = FakeResponse(payload, **kwargs)
        conn = FakeConnection(response)
        factory_calls = []
        def factory(host, timeout):
            factory_calls.append((host, timeout))
            return conn
        return api.Client(KEY, connection_factory=factory), conn, response, factory_calls

    def captured(self, action="odds", payload=None, **kwargs):
        c, conn, response, calls = self.client(odds() if payload is None else payload)
        out = api.capture(c, self.root, action, outright_id="1701",
                          bookmakers=["SyntheticBook"], **kwargs)
        folder = self.root / out["capture_id"]
        return json.loads((folder / "snapshot.json").read_text()), folder, out

    def test_get_only_fixed_host_key_never_retained(self):
        c, conn, response, calls = self.client(odds())
        result = api.capture(c, self.root, "odds", outright_id="1701", bookmakers=["SyntheticBook"])
        self.assertEqual(calls, [("api.odds-api.io", 20)])
        self.assertEqual(len(conn.requests), 1)
        self.assertEqual(conn.requests[0][0], "GET")
        self.assertIn("apiKey=", conn.requests[0][1])
        self.assertTrue(conn.closed)
        for file in self.root.rglob("*"):
            if file.is_file():
                self.assertNotIn(KEY, file.read_text())
        self.assertEqual(set(result), {"capture_id", "status", "raw_response_sha256", "comparison_ready"})

    def test_permissions_hash_and_pre_request_attempt(self):
        snapshot, folder, _ = self.captured()
        self.assertEqual(stat.S_IMODE(self.root.stat().st_mode), 0o700)
        self.assertEqual(stat.S_IMODE(folder.stat().st_mode), 0o700)
        for file in folder.iterdir():
            self.assertEqual(stat.S_IMODE(file.stat().st_mode), 0o600)
        attempt = json.loads((folder / "attempt.json").read_text())
        self.assertLessEqual(attempt["created_at"], snapshot["transport"]["request_started_at"])
        self.assertEqual(snapshot["raw_response_sha256"], hashlib.sha256((folder / "response.json").read_bytes()).hexdigest())
        self.assertIsNone(snapshot["independent_retention"])
        self.assertFalse(snapshot["comparison_ready"])

    def test_all_three_markets_ids_timestamps_and_unknown_matches(self):
        snapshot, _, _ = self.captured()
        rows = snapshot["normalized"]["observations"]
        self.assertEqual(len(rows), 6)
        self.assertEqual({r["market"] for r in rows}, {"Winner", "Top 3", "Top 10"})
        self.assertEqual({r["provider_participant_id"] for r in rows}, {"91001", "91002"})
        self.assertTrue(all(r["canonical_athlete_id"] is None for r in rows))
        self.assertTrue(all(r["de_vig_probability"] is None for r in rows))
        self.assertTrue(all(r["provider_updated_at"] == "2026-12-11T11:00:00Z" for r in rows))

    def test_explicit_binding_and_no_name_guess(self):
        n = api.normalize("odds", odds(), binding())
        self.assertEqual(n["canonical_event_id"], "research:synthetic:event")
        self.assertEqual({r["canonical_athlete_id"] for r in n["observations"]}, {"legacy-001", None})
        self.assertFalse(n["binding_is_independently_approved"])
        for field, value in [("provider_outright_id", "999"), ("sport", "biathlon"),
                             ("gender", "men"), ("date", "2026-12-13T10:00:00Z"),
                             ("discipline", "distance"), ("kind", "standings")]:
            bad = binding(); bad[field] = value
            with self.subTest(field=field), self.assertRaises(api.CaptureError):
                api.normalize("odds", odds(), bad)

    def test_duplicate_and_type_binding_guards(self):
        for mutate in [lambda b: b["athletes"].append(copy.deepcopy(b["athletes"][0])),
                       lambda b: b["athletes"][0].update(canonical_athlete_id=1),
                       lambda b: b["athletes"][0].update(provider_participant_id=True),
                       lambda b: b.update(review_receipt_sha256="not-a-hash")]:
            b = binding(); mutate(b)
            with self.assertRaises(api.CaptureError):
                api.normalize("odds", odds(), b)

    def test_results_preserve_status_ties_and_native_ids(self):
        n = api.normalize("results", results(), binding())
        self.assertTrue(n["settlement_confirmed"])
        self.assertFalse(n["bookmaker_payout_rules_applied"])
        self.assertEqual(n["results"][1]["status"], "dnf")
        self.assertIsNone(n["results"][1]["position"])
        self.assertTrue(n["results"][0]["tied"])
        self.assertEqual(n["winners"]["Top 3"], ["91001"])

    def test_unsettled_empty_results_not_missing_loss(self):
        for status in ["pending", "live", "cancelled"]:
            p = {**event(), "status": status, "results": [], "winners": {}}
            n = api.normalize("results", p)
            self.assertFalse(n["settlement_confirmed"])
            self.assertEqual(n["results"], [])
            self.assertEqual(n["winners"], {})

    def test_actual_results_schema_omits_date_and_sport(self):
        p = results(); del p["date"]; del p["sport"]
        n = api.normalize("results", p, binding())
        self.assertIsNone(n["event"]["date"])
        self.assertIsNone(n["event"]["sport"])
        self.assertEqual(n["event_context_gaps"], ["sport", "date"])
        self.assertEqual(n["canonical_event_id"], "research:synthetic:event")
        self.assertFalse(n["binding_is_independently_approved"])

    def test_missing_markets_and_bookmakers_are_gaps_not_zero_probabilities(self):
        payload = odds(); payload["bookmakers"]["SyntheticBook"] = payload["bookmakers"]["SyntheticBook"][:1]
        c, _, _, _ = self.client(payload)
        out = api.capture(c, self.root, "odds", outright_id="1701",
                          bookmakers=["SyntheticBook", "MissingBook"])
        n = json.loads((self.root / out["capture_id"] / "snapshot.json").read_text())["normalized"]
        self.assertEqual(n["coverage_gaps"]["missing_requested_bookmakers"], ["MissingBook"])
        self.assertEqual(n["coverage_gaps"]["missing_markets_by_bookmaker"]["SyntheticBook"], ["Top 10", "Top 3"])
        self.assertEqual(len(n["observations"]), 2)

    def test_listing_and_selected_bookmakers_connection_shape(self):
        c, _, _, _ = self.client([{**event(), "bookmakerCount": 0}])
        out = api.capture(c, self.root, "list", sport="cross-country")
        n = json.loads((self.root / out["capture_id"] / "snapshot.json").read_text())["normalized"]
        self.assertEqual(n["events"][0]["provider_bookmaker_count"], 0)
        self.assertEqual(n["event_mapping_status"], "unmatched")
        # Official selected-bookmakers response is a broad object, not an array.
        c, _, _, _ = self.client({"bookmakers": ["SyntheticBook"]})
        out = api.capture(c, self.root, "selected-bookmakers")
        n = json.loads((self.root / out["capture_id"] / "snapshot.json").read_text())["normalized"]
        self.assertEqual(n["provider_selected_bookmakers"], {"bookmakers": ["SyntheticBook"]})
        self.assertFalse(n["used_for_prices"])
        with self.assertRaises(api.CaptureError):
            api.normalize("selected-bookmakers", ["SyntheticBook"])

    def test_other_tie_markets_not_silently_merged(self):
        payload = odds(); payload["bookmakers"]["SyntheticBook"][0]["name"] = "Top 10 (Incl. Ties)"
        n = api.normalize("odds", payload)
        self.assertEqual(len(n["observations"]), 4)
        self.assertEqual(n["unsupported_markets"], [{"bookmaker": "SyntheticBook", "market": "Top 10 (Incl. Ties)"}])

    def test_gzip_success(self):
        c, conn, response, _ = self.client(odds(), compressed=True)
        raw, parsed, _ = c.get("/outrights/odds", {"id": "1701", "bookmakers": "SyntheticBook"})
        self.assertEqual(parsed, odds())
        self.assertEqual(raw, api.canonical(odds()))

    def test_gzip_bomb_bound(self):
        c, _, _, _ = self.client({}, compressed=True, raw=b" " * (api.MAX_BYTES + 1))
        with self.assertRaisesRegex(api.CaptureError, "size bound"):
            c.get("/outrights", {"sport": "cross-country"})

    def test_error_and_redirect_no_body_or_retry(self):
        for status in [301, 401, 403, 429, 503]:
            c, conn, response, calls = self.client({"echo": KEY}, status=status)
            root = self.root / str(status)
            with self.subTest(status=status), self.assertRaises(api.CaptureError):
                api.capture(c, root, "list", sport="biathlon")
            self.assertEqual(len(calls), 1)
            self.assertEqual(response.reads, 0)
            self.assertFalse(list(root.rglob("response.json")))
            outcome = next(root.rglob("outcome.json")).read_text()
            self.assertNotIn(KEY, outcome)
            self.assertIn("failed_no_retry", outcome)

    def test_echoed_secret_and_invalid_json_not_retained(self):
        for raw in [api.canonical({"url": "?apiKey=" + KEY}),
                    ('{"echo":"' + "".join("\\u%04x" % ord(c) for c in KEY) + '"}').encode(),
                    b"not-json"]:
            c, _, _, _ = self.client({}, raw=raw)
            root = self.root / str(hashlib.sha256(raw).hexdigest())
            with self.assertRaises(api.CaptureError):
                api.capture(c, root, "list", sport="cross-country")
            self.assertFalse(list(root.rglob("response.json")))

    def test_wrong_event_and_malformed_schema_retained_only_private_failure(self):
        for payload in [{**odds(), "id": 999}, {**odds(), "bookmakers": ["wrong-shape"]},
                        {**odds(), "sport": None}]:
            c, _, _, _ = self.client(payload)
            root = self.root / uuid_for(payload)
            with self.assertRaises(api.CaptureError):
                api.capture(c, root, "odds", outright_id="1701", bookmakers=["SyntheticBook"])
            self.assertEqual(len(list(root.rglob("response.json"))), 1)
            self.assertEqual(len(list(root.rglob("outcome.json"))), 1)
            self.assertFalse(list(root.rglob("snapshot.json")))

    def test_invalid_price_duplicate_and_timestamp(self):
        mutations = [lambda p: p["bookmakers"]["SyntheticBook"][0]["odds"][0].update(odds="NaN"),
                     lambda p: p["bookmakers"]["SyntheticBook"][0]["odds"][0].update(odds="1"),
                     lambda p: p["bookmakers"]["SyntheticBook"][0]["odds"].append(copy.deepcopy(p["bookmakers"]["SyntheticBook"][0]["odds"][0])),
                     lambda p: p["bookmakers"]["SyntheticBook"][0].update(updatedAt="2026-12-11")]
        for mutate in mutations:
            p = odds(); mutate(p)
            with self.assertRaises(api.CaptureError):
                api.normalize("odds", p)

    def test_private_store_rejects_git_worldread_symlink_and_site_paths(self):
        git = self.root / "checkout"; git.mkdir(parents=True); (git / ".git").mkdir()
        public = self.root / "public"
        wide = self.root / "wide"; wide.mkdir(mode=0o755); os.chmod(wide, 0o755)
        target = self.root / "target"; target.mkdir(mode=0o700)
        link = self.root / "link"; link.symlink_to(target, target_is_directory=True)
        for path in [git / "nested", public / "odds", wide, link / "nested"]:
            with self.subTest(path=path), self.assertRaises(api.CaptureError):
                api.private_root(path)

    def test_no_overwrites_and_unique_capture_ids(self):
        a, _, _ = self.captured(); b, _, _ = self.captured()
        self.assertNotEqual(a["capture_id"], b["capture_id"])
        folder = self.root / a["capture_id"]
        original = (folder / "snapshot.json").read_bytes()
        with self.assertRaises(FileExistsError):
            api.write_private(folder, "snapshot.json", b"replacement")
        self.assertEqual((folder / "snapshot.json").read_bytes(), original)

    def test_safe_specs_and_no_missing_key_network(self):
        self.assertEqual(api.request_spec("list", sport="biathlon")[1]["kind"], "race")
        for action, kwargs in [("PUT", {}), ("list", {"sport": "football"}),
                               ("odds", {"outright_id": True, "bookmakers": ["A"]}),
                               ("odds", {"outright_id": 1, "bookmakers": ["A"] * 31})]:
            with self.assertRaises(api.CaptureError):
                api.request_spec(action, **kwargs)
        with patch.dict(os.environ, {}, clear=True), self.assertRaises(api.CaptureError):
            api.Client.from_env()

    def test_schema_top_fieldset_and_attribution(self):
        snapshot, _, _ = self.captured()
        schema = json.loads((Path(api.__file__).with_suffix(".schema.json")).read_text())
        self.assertEqual(set(snapshot), set(schema["required"]))
        self.assertFalse(schema["additionalProperties"])
        self.assertEqual(snapshot["attribution"]["text"], "Market prices: Odds-API.io")
        self.assertEqual(snapshot["attribution"]["url"], "https://odds-api.io/outrights/winter-sports")
        self.assertIsNone(snapshot["attribution"]["rel"])

    def test_full_draft202012_schema_all_actions_and_format_checker(self):
        schema = json.loads(Path(api.__file__).with_suffix(".schema.json").read_text())
        Draft202012Validator.check_schema(schema)
        validator = Draft202012Validator(schema, format_checker=FormatChecker())
        payload_results = {k: v for k, v in results().items() if k not in {"sport", "date"}}
        for action, payload, kwargs in [
                ("list", [event()], {"sport": "cross-country"}),
                ("selected-bookmakers", {"bookmakers": ["SyntheticBook"]}, {}),
                ("odds", odds(), {"outright_id": "1701", "bookmakers": ["SyntheticBook"]}),
                ("results", payload_results, {"outright_id": "1701"})]:
            client, _, _, _ = self.client(payload)
            root = self.root / action
            out = api.capture(client, root, action, **kwargs)
            snapshot = json.loads((root / out["capture_id"] / "snapshot.json").read_text())
            validator.validate(snapshot)
            bad = copy.deepcopy(snapshot); bad["private_only"] = False
            self.assertTrue(list(validator.iter_errors(bad)))
            bad = copy.deepcopy(snapshot); bad["transport"]["received_at"] = "not-a-timestamp"
            self.assertTrue(list(validator.iter_errors(bad)))

    def test_reviewer_writable_ancestor_swap_rejected_before_io(self):
        shared = self.root / "shared"; shared.mkdir(parents=True)
        for mode in [0o777, 0o770]:
            os.chmod(shared, mode)
            client, conn, _, _ = self.client(odds())
            with self.subTest(mode=oct(mode)), self.assertRaises(api.CaptureError):
                api.capture(client, shared / "store", "odds", outright_id="1701", bookmakers=["SyntheticBook"])
            self.assertEqual(conn.requests, [])
            self.assertFalse((shared / "store").exists())

    def test_sticky_owned_shared_parent_allowed_and_unknown_owner_rejected(self):
        shared = self.root / "sticky"; shared.mkdir(parents=True); os.chmod(shared, 0o1777)
        client, _, _, _ = self.client(odds())
        out = api.capture(client, shared / "store", "odds", outright_id="1701", bookmakers=["SyntheticBook"])
        self.assertEqual(out["status"], "captured_private")
        fd = os.open(shared, os.O_RDONLY | os.O_DIRECTORY)
        self.addCleanup(os.close, fd)
        observed = os.fstat(fd)
        fake = SimpleNamespace(st_mode=observed.st_mode, st_uid=os.getuid() + 10001,
                               st_dev=observed.st_dev, st_ino=observed.st_ino)
        with patch.object(api.os, "fstat", return_value=fake), self.assertRaises(api.CaptureError):
            api._check_directory(fd, "sticky")

    def test_trusted_parent_path_swap_cannot_redirect_price_persistence(self):
        client, conn, _, _ = self.client(odds())
        destination = self.root.parent / "fake-git"; destination.mkdir(mode=0o700)
        (destination / ".git").mkdir()
        transport = client.get
        def replace_after_attempt(endpoint, params):
            self.root.rename(destination / "relocated")
            self.root.symlink_to(destination / "relocated", target_is_directory=True)
            return transport(endpoint, params)
        with patch.object(client, "get", side_effect=replace_after_attempt):
            with self.assertRaises(api.CaptureError) as caught:
                api.capture(client, self.root, "odds", outright_id="1701", bookmakers=["SyntheticBook"])
        self.assertFalse(caught.exception.failure_durable)
        self.assertEqual(len(conn.requests), 1)
        self.assertFalse(list(destination.rglob("response.json")))
        self.assertFalse(list(destination.rglob("snapshot.json")))
        self.assertEqual(len(list(destination.rglob("attempt.json"))), 1)

    def test_real_directory_replacement_inode_is_rejected(self):
        client, _, _, _ = self.client(odds())
        moved = self.root.parent / "moved"
        transport = client.get
        def replace_after_attempt(endpoint, params):
            self.root.rename(moved); self.root.mkdir(mode=0o700)
            return transport(endpoint, params)
        with patch.object(client, "get", side_effect=replace_after_attempt):
            with self.assertRaises(api.CaptureError) as caught:
                api.capture(client, self.root, "odds", outright_id="1701", bookmakers=["SyntheticBook"])
        self.assertFalse(caught.exception.failure_durable)
        self.assertFalse(list(moved.rglob("response.json")))
        self.assertFalse(list(self.root.rglob("*.json")))

    def test_git_marker_added_after_attempt_blocks_response_write(self):
        client, _, _, _ = self.client(odds()); transport = client.get
        def add_git_marker(endpoint, params):
            (self.root / ".git").mkdir()
            return transport(endpoint, params)
        with patch.object(client, "get", side_effect=add_git_marker):
            with self.assertRaises(api.CaptureError) as caught:
                api.capture(client, self.root, "odds", outright_id="1701", bookmakers=["SyntheticBook"])
        self.assertFalse(caught.exception.failure_durable)
        self.assertFalse(list(self.root.rglob("response.json")))
        self.assertFalse(list(self.root.rglob("snapshot.json")))

    def test_file_opens_are_fd_relative_and_final_component_nofollow(self):
        original = os.open; calls = []
        def record(name, flags, *args, **kwargs):
            calls.append((str(name), flags, kwargs.get("dir_fd")))
            return original(name, flags, *args, **kwargs)
        with patch.object(api.os, "open", side_effect=record):
            self.captured()
        files = [c for c in calls if c[0].endswith(".json")]
        self.assertEqual(len(files), 4)
        self.assertTrue(all(fd is not None and flags & os.O_NOFOLLOW for _, flags, fd in files))
        self.assertTrue(all(name == "/" or ("/" not in name and fd is not None)
                            for name, _, fd in calls))

    def test_reviewer_composed_json_percent_echo_never_persisted(self):
        encoded = "".join("%%%02X" % ord(ch) for ch in KEY)
        composed = encoded.replace("%", r"\u0025")
        cases = [('{' + '"echo":"' + composed + '"}').encode(),
                 ('{"outer":[{"inner":"' + composed + '"}]}').encode(),
                 ('{"' + composed + '":"dictionary-key"}').encode(),
                 api.canonical({"double": encoded.replace("%", "%25")})]
        for raw in cases:
            client, conn, _, _ = self.client({}, raw=raw)
            root = self.root / hashlib.sha256(raw).hexdigest()
            with self.assertRaises(api.CaptureError) as caught:
                api.capture(client, root, "selected-bookmakers")
            self.assertTrue(caught.exception.failure_durable)
            self.assertEqual(len(conn.requests), 1)
            self.assertFalse(list(root.rglob("response.json")))
            for f in root.rglob("*.json"):
                self.assertNotIn(KEY, f.read_text())

    def test_duplicate_json_fields_reject_before_any_response_persistence(self):
        encoded = "".join("%%%02X" % ord(ch) for ch in KEY).replace("%", r"\u0025")
        # Exact review case first; include both positions, nesting and harmless duplicates.
        cases = [
            ('{"echo":"' + encoded + '","echo":"safe"}').encode(),
            ('{"echo":"safe","echo":"' + encoded + '"}').encode(),
            ('{"outer":[{"echo":"' + encoded + '","echo":"safe"}]}').encode(),
            b'{"echo":"first","echo":"second"}',
            b'{"outer":{"n":1,"n":2}}',
            b'{"echo":"first","\\u0065cho":"second"}',
        ]
        for raw in cases:
            c, conn, _, _ = self.client({}, raw=raw)
            root = self.root / hashlib.sha256(raw).hexdigest()
            with self.subTest(raw_hash=root.name), self.assertRaises(api.CaptureError) as caught:
                api.capture(c, root, "selected-bookmakers")
            self.assertTrue(caught.exception.failure_durable)
            self.assertEqual(len(conn.requests), 1)
            self.assertFalse(list(root.rglob("response.json")))
            self.assertFalse(list(root.rglob("snapshot.json")))
            outcome = json.loads(next(root.rglob("outcome.json")).read_text())
            self.assertEqual(outcome["response_retention"], "none")
            self.assertNotIn(encoded, json.dumps(outcome))
            self.assertNotIn(KEY, json.dumps(outcome))

    def test_duplicate_field_client_rejects_and_distinct_valid_objects_pass(self):
        c, _, _, _ = self.client({}, raw=b'{"bookmakers":[],"bookmakers":[]}')
        with self.assertRaisesRegex(api.CaptureError, "duplicate provider JSON field"):
            c.get("/bookmakers/selected", {})
        raw = b'{"bookmakers":[{"name":"SyntheticBook"}],"limit":2}'
        c, _, _, _ = self.client({}, raw=raw)
        returned, parsed, _ = c.get("/bookmakers/selected", {})
        self.assertEqual(returned, raw)
        self.assertEqual(parsed["limit"], 2)

    def test_transient_response_error_has_static_durable_failure_outcome(self):
        client, conn, _, _ = self.client(odds())
        original = api.write_private
        def transient(directory, name, raw):
            if name == "response.json":
                raise OSError("synthetic-path/" + KEY)
            return original(directory, name, raw)
        with patch.object(api, "write_private", side_effect=transient):
            with self.assertRaises(api.CaptureError) as caught:
                api.capture(client, self.root, "odds", outright_id="1701", bookmakers=["SyntheticBook"])
        self.assertTrue(caught.exception.failure_durable)
        self.assertEqual(len(conn.requests), 1)
        outcome = json.loads(next(self.root.rglob("outcome.json")).read_text())
        self.assertEqual(outcome["category"], "storage")
        self.assertTrue(outcome["attempt_durable"])
        self.assertTrue(outcome["request_started"])
        self.assertEqual(outcome["response_retention"], "possible_partial")
        self.assertNotIn(KEY, json.dumps(outcome))
        self.assertNotIn("synthetic-path", json.dumps(outcome))

    def test_snapshot_storage_error_reports_completed_raw_retention(self):
        client, _, _, _ = self.client(odds()); original = api.write_private
        def transient(directory, name, raw):
            if name == "snapshot.json":
                raise OSError("fake-only")
            return original(directory, name, raw)
        with patch.object(api, "write_private", side_effect=transient):
            with self.assertRaises(api.CaptureError) as caught:
                api.capture(client, self.root, "odds", outright_id="1701", bookmakers=["SyntheticBook"])
        self.assertTrue(caught.exception.failure_durable)
        outcome = json.loads(next(self.root.rglob("outcome.json")).read_text())
        self.assertEqual(outcome["response_retention"], "complete")
        self.assertEqual(outcome["snapshot_retention"], "possible_partial")

    def test_failure_outcome_storage_error_explicitly_undurable(self):
        client, conn, _, _ = self.client(odds()); original = api.write_private
        def broken(directory, name, raw):
            if name in {"response.json", "outcome.json"}:
                raise OSError("fake-only")
            return original(directory, name, raw)
        with patch.object(api, "write_private", side_effect=broken):
            with self.assertRaises(api.CaptureError) as caught:
                api.capture(client, self.root, "odds", outright_id="1701", bookmakers=["SyntheticBook"])
        self.assertFalse(caught.exception.failure_durable)
        self.assertIn("undurable", str(caught.exception))
        self.assertEqual(len(conn.requests), 1)
        self.assertFalse(list(self.root.rglob("outcome.json")))

    def test_cli_distinguishes_durable_and_undurable_without_error_text(self):
        for durable in [True, False]:
            stderr = io.StringIO()
            with patch("sys.argv", ["private-capture", "list", "--sport", "biathlon"]), \
                    patch.object(api.Client, "from_env", return_value=object()), \
                    patch.object(api, "capture", side_effect=api.CaptureError(KEY, failure_durable=durable)), \
                    patch("sys.stderr", stderr):
                self.assertEqual(api.main(), 2)
            self.assertNotIn(KEY, stderr.getvalue())
            self.assertEqual("undurable" in stderr.getvalue(), not durable)


def uuid_for(payload):
    return hashlib.sha256(api.canonical(payload)).hexdigest()


if __name__ == "__main__":
    unittest.main()
