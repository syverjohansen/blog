"""Synthetic contract/security fixtures only. No real key, provider IO or prices."""
import copy
import gzip
import hashlib
import json
import os
from pathlib import Path
import stat
import tempfile
import unittest
from unittest.mock import patch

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
        c, _, _, _ = self.client(["SyntheticBook"])
        out = api.capture(c, self.root, "selected-bookmakers")
        n = json.loads((self.root / out["capture_id"] / "snapshot.json").read_text())["normalized"]
        self.assertEqual(n["provider_selected_bookmakers"], ["SyntheticBook"])
        self.assertFalse(n["used_for_prices"])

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
        wide = self.root / "wide"; wide.mkdir(mode=0o755)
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


def uuid_for(payload):
    return hashlib.sha256(api.canonical(payload)).hexdigest()


if __name__ == "__main__":
    unittest.main()
