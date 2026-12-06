"""Tiny synthetic window-collector fixtures; sockets forbidden, no credentials read."""
from datetime import datetime, timezone
import copy
import hashlib
import io
import json
import os
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

from pipelines import odds_api_private as api
from pipelines import odds_api_collector as collector
from test_odds_api_private import FakeConnection, FakeResponse, KEY, event, odds, binding


NOW = datetime(2026, 12, 6, tzinfo=timezone.utc)


def config(**changes):
    return {**json.loads(collector.PROFILE.read_text()), **changes}


def race(pid=1701, sport="cross-country", count=2, date="2026-12-12T10:00:00Z", status="pending"):
    return {**event(), "id": pid, "sport": {"slug": sport}, "bookmakerCount": count,
            "date": date, "status": status}


def prices(e):
    return {**odds(), **{k: v for k, v in e.items() if k != "bookmakerCount"}}


def match_plan():
    return {"schema": collector.MATCH_SCHEMA, "events": [{"binding": binding(),
        "source_event_identity": {"namespace": "FIS:CC", "event_id": "999001",
            "stage": "final", "canonical_event_id": "research:synthetic:event",
            "source_url": "https://www.fis-ski.com/DB/general/results.html?raceid=999001",
            "evidence_sha256": "c" * 64}}]}


class CollectorTests(unittest.TestCase):
    def setUp(self):
        guard = patch("socket.socket", side_effect=AssertionError("network forbidden"))
        guard.start(); self.addCleanup(guard.stop)
        self.temp = tempfile.TemporaryDirectory(); self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name).resolve() / "private"

    def client(self, payloads):
        conns = []; remaining = list(payloads)
        def factory(*args, **kwargs):
            if not remaining:
                raise AssertionError("unexpected extra provider request")
            item = remaining.pop(0)
            response = FakeResponse(item) if not isinstance(item, FakeResponse) else item
            conn = FakeConnection(response); conns.append(conn)
            return conn
        return api.Client(KEY, connection_factory=factory), conns, remaining

    def run_data(self, output):
        return json.loads((self.root / output["run_id"] / "outcome.json").read_text())

    def test_fresh_listing_order_and_full_book_vector_before_prices(self):
        a, b = race(), race(1801, "biathlon", date="2026-12-13T10:00:00Z")
        client, calls, remaining = self.client([{"bookmakers": ["SyntheticBook", "SecondBook"], "count": 2}, [a], [b], prices(a), prices(b)])
        out = collector.collect(client, self.root, config(), now=NOW)
        self.assertEqual(out["request_attempts_charged"], 5)
        self.assertEqual(out["priced_races_captured"], 2)
        self.assertFalse(remaining)
        paths = [c.requests[0][1] for c in calls]
        self.assertTrue(paths[0].startswith("/v3/bookmakers/selected?"))
        self.assertIn("sport=cross-country", paths[1]); self.assertIn("kind=race", paths[1])
        self.assertIn("sport=biathlon", paths[2])
        self.assertTrue(all("bookmakers=SyntheticBook%2CSecondBook" in p for p in paths[3:]))
        self.assertTrue(all(r["comparison_ready"] is False for r in self.run_data(out)["captures"]))

    def test_global_discovery_duplicates_reject_before_price_even_when_filtered(self):
        for changes in ({"status": "live"}, {"count": 0},
                        {"date": "2026-12-20T10:00:00Z"}):
            with self.subTest(changes=changes):
                client, calls, _ = self.client([
                    {"bookmakers": ["SyntheticBook"], "count": 1},
                    [race()], [race(sport="biathlon", **changes)]])
                with self.assertRaises(api.CaptureError):
                    collector.collect(client, self.root, config(), now=NOW)
                self.assertEqual(len(calls), 3)

    def test_offset_dates_select_earliest_instant_not_lexical_spelling(self):
        later = race(1801, date="2026-12-12T09:00:00-05:00")
        earlier = race(1802, date="2026-12-12T10:00:00Z")
        client, calls, _ = self.client([
            {"bookmakers": ["SyntheticBook"], "count": 1},
            [earlier, later], [], prices(earlier)])
        out = collector.collect(client, self.root, config(max_request_attempts=4), now=NOW)
        self.assertEqual(len(calls), 4)
        self.assertEqual(self.run_data(out)["captures"][0]["event"]["provider_outright_id"], "1802")

    def test_catchable_abort_records_conservative_terminal_without_retry(self):
        for abort, code in ((KeyboardInterrupt(), 130), (SystemExit(7), 7),
                            (SystemExit(KEY), 1), (SystemExit(None), 0)):
            with self.subTest(code=code):
                calls = []
                class AbortConnection(FakeConnection):
                    def getresponse(self):
                        raise abort
                def factory(*args, **kwargs):
                    conn = (FakeConnection(FakeResponse({"bookmakers": ["SyntheticBook"], "count": 1}))
                            if not calls else AbortConnection(FakeResponse({})))
                    calls.append(conn)
                    return conn
                with self.assertRaises(collector.CollectorInterrupted) as caught:
                    collector.collect(api.Client(KEY, connection_factory=factory), self.root, config(), now=NOW)
                self.assertEqual(caught.exception.exit_code, code)
                self.assertTrue(caught.exception.failure_durable)
                self.assertEqual(len(calls), 2)
        for path in self.root.glob("collector-*/outcome.json"):
            terminal = json.loads(path.read_text())
            self.assertEqual(terminal["status"], "interrupted_no_retry")
            self.assertEqual(terminal["request_attempts_charged"], 2)
            self.assertEqual(terminal["completed_step_receipts"], 1)
            self.assertEqual(terminal["active_step"], "step-0002")
            self.assertEqual(terminal["active_child_request_retention"], "unknown_may_have_requested_or_retained")
            self.assertFalse(terminal["uncatchable_termination_covered"])
            self.assertEqual(len(list(path.parent.rglob("snapshot.json"))), 1)
            self.assertEqual(len(list(path.parent.rglob("attempt.json"))), 2)
        for path in self.root.rglob("*.json"):
            self.assertNotIn(KEY, path.read_text())

    def test_abort_terminal_storage_failure_preserves_exit_and_marks_undurable(self):
        client, _, _ = self.client([])
        original = api.write_private
        def fail(directory, filename, raw):
            if filename in {"failure.json", "outcome.json"}:
                raise OSError(KEY)
            return original(directory, filename, raw)
        with patch.object(api, "capture", side_effect=KeyboardInterrupt()), \
                patch.object(api, "write_private", side_effect=fail):
            with self.assertRaises(collector.CollectorInterrupted) as caught:
                collector.collect(client, self.root, config(), now=NOW)
        self.assertEqual(caught.exception.exit_code, 130)
        self.assertFalse(caught.exception.failure_durable)
        self.assertNotIn(KEY, str(caught.exception))

    def test_cli_sanitized_abort_exit_semantics(self):
        for code in (130, 7, 0):
            with patch("sys.argv", ["collector", "--store-root", str(self.root), "--execute"]), \
                    patch.object(api.Client, "from_env", return_value=object()), \
                    patch.object(collector, "collect", side_effect=collector.CollectorInterrupted(code, failure_durable=True)), \
                    patch("sys.stderr", io.StringIO()) as output:
                self.assertEqual(collector.main(), code)
                self.assertIn("interrupted", output.getvalue())
                self.assertNotIn(KEY, output.getvalue())

    def test_zero_priced_live_past_outside_and_explicit_uncollected(self):
        rows = [race(count=0), race(1702, status="live"), race(1703, date="2026-12-05T10:00:00Z"),
                race(1704, date="2026-12-20T10:00:00Z")]
        client, calls, _ = self.client([{"bookmakers": ["SyntheticBook"], "count": 1}, rows, []])
        out = collector.collect(client, self.root, config(), now=NOW)
        self.assertEqual(len(calls), 3); self.assertEqual(out["priced_races_captured"], 0)
        reasons = {r["reason"] for r in self.run_data(out)["held"]}
        self.assertEqual(reasons, {"no_current_priced_bookmaker_in_listing", "not_pending"})

    def test_exact_boundary_and_finite_budget(self):
        a, b = race(), race(1702)
        client, calls, _ = self.client([{"bookmakers": ["SyntheticBook"], "count": 1}, [b, a], [], prices(a)])
        out = collector.collect(client, self.root, config(max_request_attempts=4), now=NOW)
        self.assertEqual(len(calls), 4); self.assertEqual(out["held_races"], 1)
        self.assertEqual(self.run_data(out)["held"][0]["reason"], "finite_budget_not_collected")

    def test_no_support_or_missing_market_does_not_create_probabilities(self):
        a = race(); p = prices(a); p["bookmakers"]["SyntheticBook"] = p["bookmakers"]["SyntheticBook"][:1]
        client, _, _ = self.client([{"bookmakers": ["SyntheticBook"], "count": 1}, [a], [], p])
        out = collector.collect(client, self.root, config(), now=NOW)
        row = self.run_data(out)["captures"][0]
        self.assertEqual(row["observations_by_market"], {"Winner": 2, "Top 3": 0, "Top 10": 0})
        self.assertEqual(row["unmapped_provider_participants"], 2)
        self.assertEqual(row["matching_authority"], "unmatched")
        self.assertEqual(row["field_completeness"], "unknown")

    def test_listing_positive_count_is_not_a_price_coverage_guarantee(self):
        a = race(count=20); p = prices(a); p["bookmakers"] = {}
        client, calls, _ = self.client([{"bookmakers": ["SyntheticBook"], "count": 1}, [a], [], p])
        out = collector.collect(client, self.root, config(), now=NOW)
        self.assertEqual(len(calls), 4)
        self.assertEqual(out["race_responses_captured"], 1)
        self.assertEqual(out["priced_races_captured"], 0)
        self.assertEqual(self.run_data(out)["captures"][0]["observations_by_market"]["Winner"], 0)

    def test_explicit_match_requires_source_event_proof_and_keeps_unknown_athlete(self):
        a = race(); client, _, _ = self.client([{"bookmakers": ["SyntheticBook"], "count": 1}, [a], [], prices(a)])
        out = collector.collect(client, self.root, config(), match_plan=match_plan(), now=NOW)
        row = self.run_data(out)["captures"][0]
        self.assertEqual(row["unmapped_provider_participants"], 1)
        self.assertEqual(row["source_event_identity"]["namespace"], "FIS:CC")
        self.assertFalse(row["comparison_ready"])
        self.assertIn("not_independent_approval", row["matching_authority"])

    def test_missing_conflicting_or_name_only_match_plan_rejects_before_network(self):
        for mutate in [lambda p: p["events"][0].pop("source_event_identity"),
                       lambda p: p["events"][0]["source_event_identity"].update(evidence_sha256="bad"),
                       lambda p: p["events"][0]["source_event_identity"].update(stage="qualification"),
                       lambda p: p["events"][0]["source_event_identity"].update(namespace="IBU"),
                       lambda p: p["events"][0]["source_event_identity"].update(source_url="https://example.com"),
                       lambda p: p["events"][0]["binding"]["athletes"][0].update(name="Fixture One")]:
            plan = match_plan(); mutate(plan); client, calls, _ = self.client([])
            with self.assertRaises(api.CaptureError):
                collector.collect(client, self.root, config(), match_plan=plan, now=NOW)
            self.assertFalse(calls)

    def test_changed_event_context_stops_without_retry(self):
        a = race(); p = prices(a); p["date"] = "2026-12-13T10:00:00Z"
        client, calls, _ = self.client([{"bookmakers": ["SyntheticBook"], "count": 1}, [a], [], p])
        with self.assertRaises(api.CaptureError) as caught:
            collector.collect(client, self.root, config(), now=NOW)
        self.assertTrue(caught.exception.failure_durable); self.assertEqual(len(calls), 4)
        failure = json.loads(next(self.root.glob("collector-*/failure.json")).read_text())
        self.assertEqual(failure["request_attempts_charged"], 4)

    def test_one_provider_failure_preserves_earlier_inputs_and_stops(self):
        client, calls, _ = self.client([{"bookmakers": ["SyntheticBook"], "count": 1},
                                       FakeResponse({}, status=429)])
        with self.assertRaises(api.CaptureError):
            collector.collect(client, self.root, config(), now=NOW)
        self.assertEqual(len(calls), 2)
        self.assertEqual(len(list(self.root.rglob("snapshot.json"))), 1)
        self.assertTrue(list(self.root.glob("collector-*/failure.json")))

    def test_run_ledger_storage_failure_is_static_and_never_retries(self):
        client, calls, _ = self.client([{"bookmakers": ["SyntheticBook"], "count": 1}])
        original = api.write_private
        def fail_step(directory, name, raw):
            if name == "step-0002-plan.json":
                raise OSError("fake-path/" + KEY)
            return original(directory, name, raw)
        with patch.object(api, "write_private", side_effect=fail_step):
            with self.assertRaises(api.CaptureError) as caught:
                collector.collect(client, self.root, config(), now=NOW)
        self.assertTrue(caught.exception.failure_durable); self.assertEqual(len(calls), 1)
        failure = next(self.root.glob("collector-*/failure.json")).read_text()
        self.assertNotIn(KEY, failure); self.assertNotIn("fake-path", failure)

    def test_bad_config_or_adapter_pin_never_requests(self):
        for change in [{"max_request_attempts": True}, {"max_request_attempts": 14},
                       {"max_priced_races": 11}, {"adapter_sha256": "0" * 64},
                       {"window_end_utc": "2026-12-20T00:00:00Z"}]:
            client, calls, _ = self.client([])
            with self.assertRaises(api.CaptureError):
                collector.collect(client, self.root, config(**change), now=NOW)
            self.assertFalse(calls)

    def test_closed_window_and_no_execute_never_read_secret(self):
        client, calls, _ = self.client([])
        with self.assertRaises(api.CaptureError):
            collector.collect(client, self.root, config(), now=datetime(2026, 12, 15, tzinfo=timezone.utc))
        self.assertFalse(calls)
        with patch("sys.argv", ["collector", "--store-root", str(self.root)]), \
                patch.object(api.Client, "from_env", side_effect=AssertionError("must not read secret")), \
                patch("sys.stderr", io.StringIO()):
            self.assertEqual(collector.main(), 2)

    def test_selected_count_or_duplicate_books_fail_before_lists(self):
        for value in [{"bookmakers": ["SyntheticBook"], "count": 20},
                      {"bookmakers": ["SyntheticBook", "SyntheticBook"], "count": 2}]:
            client, calls, _ = self.client([value])
            with self.assertRaises(api.CaptureError):
                collector.collect(client, self.root, config(), now=NOW)
            self.assertEqual(len(calls), 1)

    def test_private_permissions_attempt_before_request_no_raw_stdout_or_config_key(self):
        a = race(); client, _, _ = self.client([{"bookmakers": ["SyntheticBook"], "count": 1}, [a], [], prices(a)])
        out = collector.collect(client, self.root, config(), now=NOW)
        self.assertEqual(set(out), {"run_id", "status", "request_attempts_charged", "race_responses_captured", "priced_races_captured", "held_races", "comparison_ready"})
        for f in self.root.rglob("*"):
            if f.is_file():
                self.assertEqual(f.stat().st_mode & 0o777, 0o600)
                self.assertNotIn(KEY, f.read_text())
        plan = next(self.root.glob("collector-*/plan.json"))
        self.assertFalse(json.loads(plan.read_text())["comparison_ready"])
        self.assertEqual(hashlib.sha256(Path(api.__file__).read_bytes()).hexdigest(), collector.ADAPTER_SHA256)


if __name__ == "__main__":
    unittest.main()
