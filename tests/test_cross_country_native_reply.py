"""Real retained native fixture; fabricated helper success is never authority."""

import copy, json, hashlib, re, unittest
from pathlib import Path
from unittest.mock import patch
from datetime import date
from pipelines import cross_country_native_reply as contract
from pipelines import cross_country_participation_gate as gate
import test_cross_country_participation_gate as gate_fixture

H = lambda b: hashlib.sha256(b).hexdigest()
FIX = Path(__file__).parent / "fixtures/fantasyxc-public-replies"
FOCAL = "2127869045999562852"
OTHER = "2127877055584891200"


def nodes(value):
    if isinstance(value, dict):
        yield value
        for x in value.values():
            yield from nodes(x)
    elif isinstance(value, list):
        for x in value:
            yield from nodes(x)


def post(doc, ident=OTHER):
    return next(
        x
        for x in nodes(doc)
        if x.get("__typename") == "Tweet" and x.get("rest_id") == ident
    )


def alter(raw, change):
    p = contract._Page()
    p.feed(raw.decode())
    script = next(s for s in p.scripts if contract.TIMELINE_ID in s)
    m = re.search(r"\bvalue\s*:\s*", script)
    v, end = json.JSONDecoder().raw_decode(script[m.end() :])
    d = json.loads(v)
    change(d)
    new = (
        script[: m.end()]
        + json.dumps(json.dumps(d, ensure_ascii=False), ensure_ascii=False)
        + script[m.end() + end :]
    )
    return raw.decode().replace(script, new, 1).encode()


class NativeReplayGateTests(unittest.TestCase):
    def fixture(self):
        h = gate_fixture.ParticipationGateTests()
        h.setUp()
        self.addCleanup(h.doCleanups)
        raw = (FIX / "public-status.html").read_bytes()
        thread = (FIX / "fresh-thread.json").read_bytes()
        rows = json.loads(thread)["thread"]
        profile = json.dumps({"code": 200, "results": rows}).encode()
        directory = h.roster / "evidence"
        (directory / "threads").mkdir()
        (directory / "reply-contexts").mkdir()
        (directory / "fantasyxc-profile.json").write_bytes(profile)
        (directory / "threads" / ("fantasyxc-thread-" + FOCAL + ".json")).write_bytes(
            thread
        )
        public = directory / "reply-contexts" / ("fantasyxc-public-" + FOCAL + ".html")
        public.write_bytes(raw)
        graph = contract._normalise(rows, date(2026, 12, 4), date(2026, 12, 4))
        contract._roots(graph)
        proof = contract.parse_reply_context(
            raw,
            focal_status_id=FOCAL,
            items=list(graph.values()),
            logical_date=date(2026, 12, 4),
            as_of=date(2026, 12, 4),
        )
        graph[FOCAL]["source_observed_other_reply_ids"] = proof["other_reply_ids"]
        feed = {
            "logical_date": "2026-12-04",
            "as_of": "2026-12-04",
            "items": list(graph.values()),
            "source": {
                "kind": "profile_v2",
                "url": "https://api.fxtwitter.com/2/profile/FantasyXC/statuses?count=100&with_replies=1&since=1795132800",
                "sha256": H(profile),
                "threads": [
                    {
                        "status_id": FOCAL,
                        "url": "https://api.fxtwitter.com/2/thread/" + FOCAL,
                        "sha256": H(thread),
                    }
                ],
                "reply_contexts": [
                    {
                        "status_id": FOCAL,
                        "url": contract.status_url(FOCAL),
                        "sha256": H(raw),
                        "bytes": len(raw),
                        "media_type": "text/html",
                    }
                ],
                "capture_validation": {
                    "profile_requested": True,
                    "public_reply_context_requested": True,
                    "unresolved_reply_terminal_status_ids": [],
                    "lookup_count": 2,
                    "source_bytes": len(profile) + len(thread) + len(raw),
                },
            },
        }
        h.native_feed = feed
        h.native_raw = raw
        h.public = public
        h.handoff["inputs"].update(
            {
                "raw_profile": H(profile),
                "thread:" + FOCAL: H(thread),
                "reply_context:" + FOCAL: H(raw),
            }
        )
        self.rebind(h)
        return h

    def rebind(self, h):
        raw = h.public.read_bytes()
        context = h.native_feed["source"]["reply_contexts"][0]
        old = context["bytes"]
        context.update(bytes=len(raw), sha256=H(raw))
        h.native_feed["source"]["capture_validation"]["source_bytes"] += len(raw) - old
        p = h.roster / "evidence/fantasyxc-feed-items.json"
        p.write_text(json.dumps(h.native_feed))
        h.handoff["inputs"]["feed_items"] = H(p.read_bytes())
        h.handoff["inputs"]["reply_context:" + FOCAL] = H(raw)
        h.save()

    def test_real_capture_replays_once_without_any_producer_module(self):
        h = self.fixture()
        calls = {}
        original = gate.snapshot

        def once(path, *args):
            key = str(path)
            calls[key] = calls.get(key, 0) + 1
            return original(path, *args)

        with patch.object(gate, "snapshot", side_effect=once):
            result = h.call()
        self.assertFalse(result["public_fantasy_blocked"])
        self.assertTrue(all(n == 1 for n in calls.values()))
        self.assertEqual(
            result["facts"]["native_source_replay"]["status"],
            "independently_replayed_consumed_source",
        )
        self.assertFalse(
            result["facts"]["native_source_replay"]["third_party_roster_claims_adopted"]
        )

    def test_all_rebound_author_pagination_counter_duplicate_and_partial_records_reject(
        self,
    ):
        def partial(d):
            entries = d["data"]["threaded_conversation_with_injections_v2"][
                "instructions"
            ][1]["entries"]
            e = copy.deepcopy(entries[0])
            del next(n for n in nodes(e) if n.get("__typename") == "Tweet")["details"]
            entries.append(e)

        changes = [
            lambda d: post(d)["core"]["user_results"]["result"].update(
                rest_id="999999999999999999"
            ),
            lambda d: post(d)["core"]["user_results"]["result"]["core"].update(
                screen_name="impostor"
            ),
            lambda d: post(d)["reply_to_user_results"].update(
                rest_id="1838262627639668736"
            ),
            lambda d: d["data"]["threaded_conversation_with_injections_v2"].update(
                page_info={"has_next_page": True, "continuation_token": "next"}
            ),
            lambda d: d["data"]["threaded_conversation_with_injections_v2"][
                "instructions"
            ].pop(),
            lambda d: post(d, FOCAL)["counts"].update(reply_count=0),
            partial,
        ]
        h = self.fixture()
        baseline = copy.deepcopy(h.native_feed)
        for change in changes:
            with self.subTest(change=change):
                h.native_feed = copy.deepcopy(baseline)
                h.public.write_bytes(alter(h.native_raw, change))
                self.rebind(h)
                with self.assertRaises(gate.ParticipationGateError):
                    h.call()
                self.assertTrue(json.loads(h.out.read_text())["public_fantasy_blocked"])

    def test_malformed_html_with_all_new_hashes_is_rejected(self):
        h = self.fixture()
        h.public.write_bytes(b"<html>fixture</html>")
        self.rebind(h)
        with self.assertRaisesRegex(gate.ParticipationGateError, "conversation"):
            h.call()

    def test_cross_source_raw_graph_normalized_coverage_optin_and_date_changes_reject(
        self,
    ):
        for kind in ["raw_graph", "normalized_coverage", "optin", "date"]:
            with self.subTest(kind=kind):
                h = self.fixture()
                if kind == "raw_graph":
                    p = (
                        h.roster
                        / "evidence/threads"
                        / ("fantasyxc-thread-" + FOCAL + ".json")
                    )
                    doc = json.loads(p.read_text())
                    doc["thread"][2]["text"] = "FORGED SOURCE GRAPH"
                    p.write_text(json.dumps(doc))
                    digest = H(p.read_bytes())
                    h.handoff["inputs"]["thread:" + FOCAL] = digest
                    h.native_feed["source"]["threads"][0]["sha256"] = digest
                elif kind == "normalized_coverage":
                    next(n for n in h.native_feed["items"] if n["status_id"] == FOCAL)[
                        "source_observed_other_reply_ids"
                    ] = ["999"]
                elif kind == "optin":
                    h.native_feed["source"]["capture_validation"][
                        "public_reply_context_requested"
                    ] = False
                else:
                    h.native_feed["as_of"] = "2026-12-01"
                self.rebind(h)
                with self.assertRaises(gate.ParticipationGateError):
                    h.call()

    def test_fixed_decoder_has_no_runtime_code_or_network_loading(self):
        import ast

        tree = ast.parse(Path(contract.__file__).read_text())
        forbidden = {
            "exec",
            "eval",
            "__import__",
            "urlopen",
            "build_opener",
            "import_module",
            "spec_from_file_location",
        }
        self.assertFalse(
            any(
                isinstance(n, ast.Call)
                and (
                    (isinstance(n.func, ast.Name) and n.func.id in forbidden)
                    or (isinstance(n.func, ast.Attribute) and n.func.attr in forbidden)
                )
                for n in ast.walk(tree)
            )
        )


if __name__ == "__main__":
    unittest.main()
