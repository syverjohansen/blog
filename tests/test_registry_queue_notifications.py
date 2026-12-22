"""Pure supplied reports; no SMTP, GitHub, provider, history or rating calls."""

from pathlib import Path
import importlib.util, json, sys, tempfile, types, unittest
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[1]


def load_module(path, name):
    stub = types.ModuleType("fantasyxc_roster_digest")
    stub.send_digest = lambda **kwargs: (_ for _ in ()).throw(
        AssertionError("no SMTP in source tests")
    )
    with patch.dict(sys.modules, {"fantasyxc_roster_digest": stub}):
        spec = importlib.util.spec_from_file_location(name, path)
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
    return module


class RegistryQueueNotificationTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.module = load_module(
            ROOT / ".github/scripts/daily_results_digest.py",
            "registry_queue_notification_supplied",
        )

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.root = Path(self.tmp.name)

    def tearDown(self):
        self.tmp.cleanup()

    def entrant(self, record=1, key="a", state="unresolved", ready=False, native=None):
        return dict(
            source_record=record,
            sector="JP",
            provider="FIS",
            source_sex="M",
            native_id=native,
            provider_code="",
            queue_item_id="identity:" + key * 64,
            occurrence_id=key * 64,
            event_key="supplied-event",
            identity_state=state,
            canonical_application_ready=ready,
            canonical_local_id="42" if state == "known" else None,
            source_role="canonical_local" if state == "known" else None,
            source_label="Supplied source",
            reason="missing source identity"
            if state != "known"
            else "known metadata pending",
            history_state="unchecked",
            model_admission="pending",
        )

    def report(self, entrants):
        path = self.root / "intake/report.json"
        path.parent.mkdir(exist_ok=True)
        path.write_text(
            json.dumps(
                dict(
                    schema_version="nordicnumbers.result-identity-intake/v1",
                    status="success",
                    publication_state="candidate_not_published",
                    source_appearance_count=len(entrants),
                    entrants=entrants,
                )
            )
        )
        return path

    def test_no_native_claims_are_distinct_and_do_not_fail_legacy_notification(self):
        self.report([self.entrant(), self.entrant(2, key="b")])
        legacy = self.root / "intake/identity/unresolved_identities.csv"
        legacy.parent.mkdir()
        legacy.write_text(
            "event_sex,fis_competitor_id,fis_code,reason\nM,,,missing\nM,,,missing\n"
        )
        rows, reports, matched = self.module.collect([self.root])
        self.assertEqual(len(rows), 2)
        keys = [self.module.review_key("ski-jumping", r) for r in rows]
        self.assertEqual(len(set(keys)), 2)
        self.assertEqual(matched, set())
        self.assertTrue(all(r["evidence_report_sha256"] for r in rows))

    def test_same_provider_queue_item_retains_occurrences_and_known_pending_separate(
        self,
    ):
        self.report(
            [
                self.entrant(),
                self.entrant(2),
                self.entrant(3, key="b", state="known", ready=False, native="100"),
            ]
        )
        rows, _, matched = self.module.collect([self.root])
        self.assertEqual(len(rows), 2)
        first = next(r for r in rows if r["queue_item_id"].endswith("a" * 64))
        self.assertEqual(
            [p["source_record"] for p in first["source_occurrences"]], [1, 2]
        )
        known = next(r for r in rows if r["identity_state"] == "known")
        self.assertEqual(known["canonical_local_id"], "42")
        self.assertEqual(known["history_state"], "unchecked")
        self.assertEqual(known["status"], "canonical_pending")
        self.assertEqual(matched, set())

    def test_resolution_marks_only_exact_queue_item_for_issue_closure(self):
        self.report(
            [
                self.entrant(state="known", ready=True, native="100"),
                self.entrant(2, key="b"),
            ]
        )
        rows, _, matched = self.module.collect([self.root])
        self.assertEqual(len(rows), 1)
        self.assertEqual(matched, {("M", "registry-queue:identity:" + "a" * 64)})

    def test_malformed_partition_or_queue_key_is_still_integrity_error(self):
        self.report([self.entrant(2)])
        with self.assertRaisesRegex(ValueError, "appearances"):
            self.module.collect([self.root])
        row = self.entrant()
        row["queue_item_id"] = "42"
        self.report([row])
        with self.assertRaisesRegex(ValueError, "queue key"):
            self.module.collect([self.root])

    def test_legacy_code_keys_and_csv_collection_unchanged(self):
        path = self.root / "unresolved_identities.csv"
        path.write_text(
            "event_sex,fis_competitor_id,fis_code,fis_name,reason\nM,204198,7658,Source Name,missing\n"
        )
        rows, _, matched = self.module.collect([self.root])
        self.assertEqual(len(rows), 1)
        self.assertEqual(
            self.module.review_key("ski-jumping", rows[0]), "ski-jumping/M/7658"
        )
        self.assertEqual(matched, set())
        self.assertNotIn("queue_item_id", rows[0])

    def test_review_issue_never_promises_state_seed_or_alias_automatic_adoption(self):
        self.report([self.entrant(state="known", ready=False, native="100")])
        rows, _, matched = self.module.collect([self.root])
        calls = []

        def api(endpoint, method="GET", payload=None):
            calls.append((endpoint, method, payload))
            if "/labels?" in endpoint:
                return [[{"name": "athlete-identity"}]]
            if "/issues?" in endpoint:
                return [[]]
            if method == "POST":
                return dict(
                    number=1,
                    state="open",
                    body=payload["body"],
                    html_url="fixture://issue/1",
                )
            raise AssertionError((endpoint, method))

        with patch.object(self.module, "api", api):
            self.module.sync_issues(
                "fixture/repo", "ski-jumping", rows, matched, "fixture://run"
            )
        body = next(
            payload["body"] for endpoint, method, payload in calls if method == "POST"
        )
        self.assertIn("history=unchecked", body)
        self.assertIn("no state seed or automatic alias", body)
        self.assertNotIn("Canonical ID used: `42`", body)


if __name__ == "__main__":
    unittest.main()
