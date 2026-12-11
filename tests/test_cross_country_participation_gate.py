import copy, hashlib, json, tempfile, unittest
from datetime import datetime, timezone
from pathlib import Path
from pipelines.cross_country_participation_gate import (
    validate_participation,
    ParticipationGateError,
)

H = lambda b: hashlib.sha256(b).hexdigest()


class ParticipationGateTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.roster = self.root / "roster"
        (self.roster / "evidence").mkdir(parents=True)
        self.run = self.root / "run.json"
        self.schedule = self.root / "weekends.csv"
        self.schedule.write_text(
            "Date,Sex,City,Distance,Stage\n12/04/2026,M,Trondheim,10,0\n"
        )
        self.bundle = self.root / "bundle.json"
        self.out = self.root / "output.json"
        self.run.write_text(
            json.dumps(
                {
                    "logical_date": "2026-12-04",
                    "roster_as_of_date": "2026-12-04",
                    "started_at": "2026-12-04T00:00:00Z",
                }
            )
        )
        fixed = {
            "feed_report": self.roster / "feed-report.json",
            "feed_items": self.roster / "evidence/fantasyxc-feed-items.json",
            "candidates": self.roster / "roster-candidates.json",
            "announced_roster": self.roster / "automated-announced-rosters.json",
            "schedule": self.schedule,
            "raw_profile": self.roster / "evidence/fantasyxc-profile.json",
        }
        for key, p in fixed.items():
            if key != "schedule":
                value = (
                    {"resolver_version": "fantasyxc-resolver-v10", "candidates": []}
                    if key == "candidates"
                    else {
                        "source": {
                            "capture_validation": {
                                "unresolved_reply_terminal_status_ids": []
                            }
                        }
                    }
                    if key == "feed_items"
                    else {"entries": []} if key == "announced_roster" else {}
                )
                p.write_text(json.dumps(value))
        from pipelines.cross_country_native_reply import _normalise, _roots
        from datetime import date

        profile = {
            "code": 200,
            "results": [
                {
                    "type": "status",
                    "id": "1",
                    "url": "https://x.com/FantasyXC/status/1",
                    "author": {"screen_name": "FantasyXC"},
                    "created_timestamp": 1796155200,
                    "text": "This weekend racing takes place in Trondheim",
                    "replying_to": None,
                    "replies": 0,
                }
            ],
        }
        raw = json.dumps(profile).encode()
        self.profile_raw = raw
        fixed["raw_profile"].write_bytes(raw)
        graph = _normalise(profile["results"], date(2026, 12, 4), date(2026, 12, 4))
        _roots(graph)
        source = {
            "kind": "profile_v2",
            "url": "https://api.fxtwitter.com/2/profile/FantasyXC/statuses?count=100&with_replies=1&since=1795132800",
            "sha256": H(raw),
            "threads": [],
            "reply_contexts": [],
            "capture_validation": {
                "profile_requested": True,
                "public_reply_context_requested": False,
                "unresolved_reply_terminal_status_ids": [],
                "lookup_count": 0,
                "source_bytes": len(raw),
            },
        }
        fixed["feed_items"].write_text(
            json.dumps(
                {
                    "logical_date": "2026-12-04",
                    "as_of": "2026-12-04",
                    "source": source,
                    "items": list(graph.values()),
                }
            )
        )
        self.handoff = {
            "schema_version": "nordicnumbers.cross-country-participation-dependency/v1",
            "logical_date": "2026-12-04",
            "as_of": "2026-12-04",
            "status": "validated_current_run_evidence",
            "public_fantasy_blocked": False,
            "reasons": [],
            "facts": {
                "captured_at": "2026-12-04T00:01:00Z",
                "countries": {"Norway/M": {"event_specific_entries": 16}},
            },
            "inputs": {k: H(p.read_bytes()) for k, p in fixed.items()},
        }
        self.report = {
            "status": "candidate",
            "logical_date": "2026-12-04",
            "race_count": 2,
            "events": [
                {"sex": "M", "race_id": "1", "source_mode": "official_fis_startlist"},
                {
                    "sex": "M",
                    "race_id": "2",
                    "source_mode": "announced_roster_overlay",
                    "announced_rosters": {"available": True},
                },
            ],
            "input_sha256": {
                "automated-announced-rosters.json": self.handoff["inputs"][
                    "announced_roster"
                ]
            },
        }
        self.save()

    def save(self):
        (self.roster / "participation-handoff.json").write_text(
            json.dumps(self.handoff)
        )
        self.bundle.write_text(json.dumps(self.report))

    def call(self):
        return validate_participation(
            bundle_report=self.bundle,
            roster_root=self.roster,
            source_schedule=self.schedule,
            run_metadata=self.run,
            output=self.out,
            now=datetime(2026, 12, 4, 0, 2, tzinfo=timezone.utc),
        )

    def test_malformed_candidates_replace_old_success_with_blocked_receipt(self):
        self.call()
        self.assertEqual(json.loads(self.out.read_bytes())['status'],'participation_dependency_validated')
        path=self.roster/'roster-candidates.json'
        for rows in [None,{},[None],[[]],[42]]:
            path.write_text(json.dumps({'resolver_version':'fantasyxc-resolver-v10','candidates':rows}))
            self.handoff['inputs']['candidates']=H(path.read_bytes());self.save()
            with self.subTest(rows=rows),self.assertRaises(ParticipationGateError):self.call()
            result=json.loads(self.out.read_bytes())
            self.assertEqual(result['status'],'blocked');self.assertTrue(result['public_fantasy_blocked'])

    def test_missing_or_malformed_announced_rows_block(self):
        path=self.roster/'automated-announced-rosters.json'
        for doc in [{},{'entries':None},{'entries':[None]},{'entries':[{}]}]:
            path.write_text(json.dumps(doc));digest=H(path.read_bytes())
            self.handoff['inputs']['announced_roster']=digest
            self.report['input_sha256']['automated-announced-rosters.json']=digest;self.save()
            with self.subTest(doc=doc),self.assertRaises(ParticipationGateError):self.call()
            self.assertTrue(json.loads(self.out.read_bytes())['public_fantasy_blocked'])

    def test_ready_partial_country_evidence_not_global_completeness(self):
        r = self.call()
        self.assertFalse(r["public_fantasy_blocked"])
        self.assertFalse(r["facts"]["global_roster_completeness"])
        self.assertFalse(r["facts"]["unknown_country_or_person_means_absent"])

    def test_reviewed_resolver_versions_pass_full_gate_unknown_versions_reject(self):
        path = self.roster / 'roster-candidates.json'
        for version in ('fantasyxc-resolver-v10', 'fantasyxc-resolver-v11',
                        'fantasyxc-resolver-v12', None):
            with self.subTest(version=version):
                path.write_text(json.dumps({'resolver_version': version, 'candidates': []}))
                self.handoff['inputs']['candidates'] = H(path.read_bytes())
                self.save()
                if version in ('fantasyxc-resolver-v10', 'fantasyxc-resolver-v11'):
                    self.assertEqual(self.call()['status'], 'participation_dependency_validated')
                else:
                    with self.assertRaisesRegex(ParticipationGateError, 'current Ski resolver'):
                        self.call()
                    self.assertTrue(json.loads(self.out.read_bytes())['public_fantasy_blocked'])

    def test_v11_rehashed_malformed_claims_still_reject(self):
        path = self.roster / 'roster-candidates.json'
        path.write_text(json.dumps({'resolver_version': 'fantasyxc-resolver-v11',
                                    'candidates': [{'candidate_id': 'unaccounted'}]}))
        self.handoff['inputs']['candidates'] = H(path.read_bytes())
        self.save()
        with self.assertRaises(ParticipationGateError):
            self.call()
        self.assertTrue(json.loads(self.out.read_bytes())['public_fantasy_blocked'])

    def test_failed_stale_unknown_receipts_and_cache_empty_block(self):
        for key, value in [
            ("status", "blocked"),
            ("public_fantasy_blocked", True),
            ("as_of", "2026-12-01"),
            ("schema_version", "self-approved"),
            ("logical_date", "2026-11-27"),
            ("reasons", ["unknown roster"]),
        ]:
            with self.subTest(key=key):
                old = copy.deepcopy(self.handoff)
                self.handoff[key] = value
                self.save()
                with self.assertRaises(ParticipationGateError):
                    self.call()
                self.assertTrue(
                    json.loads(self.out.read_text())["public_fantasy_blocked"]
                )
                self.handoff = old
        self.handoff["facts"]["captured_at"] = "2026-12-01T00:00:00Z"
        self.save()
        with self.assertRaises(ParticipationGateError):
            self.call()

    def test_source_changed_unconsumed_roster_and_historical_fallback_block(self):
        (self.roster / "evidence/fantasyxc-profile.json").write_text('{"changed":true}')
        with self.assertRaisesRegex(ParticipationGateError, "bytes changed"):
            self.call()
        original_profile = json.loads(
            (self.roster / "evidence/fantasyxc-feed-items.json").read_text()
        )
        # Restore the exact raw fixture saved by setUp, not a fake valid profile.
        (self.roster / "evidence/fantasyxc-profile.json").write_bytes(self.profile_raw)
        self.report["input_sha256"]["automated-announced-rosters.json"] = "0" * 64
        self.save()
        with self.assertRaisesRegex(ParticipationGateError, "did not consume"):
            self.call()
        self.report["input_sha256"]["automated-announced-rosters.json"] = self.handoff[
            "inputs"
        ]["announced_roster"]
        self.report["events"][1]["source_mode"] = "latest_season_fallback"
        self.save()
        with self.assertRaisesRegex(ParticipationGateError, "unqualified"):
            self.call()

    def test_old_resolver_or_missing_coverage_cannot_reuse_new_gate(self):
        for role, value in [
            ("candidates", {"resolver_version": "fantasyxc-resolver-v8"}),
            ("feed_items", {"source": {"capture_validation": {}}}),
        ]:
            path = (
                self.roster / "roster-candidates.json"
                if role == "candidates"
                else self.roster / "evidence/fantasyxc-feed-items.json"
            )
            old = path.read_bytes()
            oldhash = self.handoff["inputs"][role]
            path.write_text(json.dumps(value))
            self.handoff["inputs"][role] = H(path.read_bytes())
            self.save()
            with self.assertRaises(ParticipationGateError):
                self.call()
            path.write_bytes(old)
            self.handoff["inputs"][role] = oldhash
        self.save()

    def test_fake_public_html_cannot_be_rebound_to_a_successful_helper(self):
        directory = self.roster / "evidence/reply-contexts"
        directory.mkdir()
        path = directory / "fantasyxc-public-1.html"
        path.write_bytes(b"<html>fixture</html>")
        context = {
            "status_id": "1",
            "url": "https://x.com/FantasyXC/status/1",
            "sha256": H(path.read_bytes()),
            "bytes": path.stat().st_size,
            "media_type": "text/html",
        }
        feed_path = self.roster / "evidence/fantasyxc-feed-items.json"
        feed = json.loads(feed_path.read_text())
        feed["source"]["reply_contexts"] = [context]
        feed["source"]["capture_validation"]["public_reply_context_requested"] = True
        feed_path.write_text(json.dumps(feed))
        self.handoff["inputs"]["feed_items"] = H(feed_path.read_bytes())
        self.handoff["inputs"]["reply_context:1"] = H(path.read_bytes())
        self.save()
        with self.assertRaises(ParticipationGateError):
            self.call()
        path.write_bytes(b"x" * (2 * 1024 * 1024 + 1))
        self.handoff["inputs"]["reply_context:1"] = H(path.read_bytes())
        self.save()
        with self.assertRaisesRegex(ParticipationGateError, "cap"):
            self.call()

    def test_public_context_unknown_role_traversal_and_extra_subject_reject(self):
        for role in ["reply_context:../123", "reply_context:/123", "reply_context:123"]:
            self.handoff["inputs"][role] = "0" * 64
            self.save()
            with self.assertRaises(ParticipationGateError):
                self.call()
            del self.handoff["inputs"][role]

    def test_full_official_fields_override_social_failure_but_not_history_claim(self):
        for e in self.report["events"]:
            e["source_mode"] = "official_fis_startlist"
        self.bundle.write_text(json.dumps(self.report))
        (self.roster / "participation-handoff.json").unlink()
        r = self.call()
        self.assertFalse(r["public_fantasy_blocked"])
        self.assertEqual(r["facts"]["basis"], "official_startlists_all_events")

    def test_unknown_roles_traversal_types_incomplete_events_block(self):
        for role in ("arbitrary", "thread:../escape", "thread:/absolute"):
            self.handoff["inputs"][role] = "0" * 64
            self.save()
            with self.assertRaises(ParticipationGateError):
                self.call()
            del self.handoff["inputs"][role]
        self.report["race_count"] = True
        self.save()
        with self.assertRaises(ParticipationGateError):
            self.call()


if __name__ == "__main__":
    unittest.main()
