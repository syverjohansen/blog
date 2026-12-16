import csv
import json
import tempfile
import unittest
import copy
import contextlib
import io
import subprocess
import shutil
import sys
from unittest.mock import patch
from pathlib import Path

from pipelines.cross_country_site_data import (
    CURRENT_RATINGS,
    display_offseason_ratings,
    build_athlete_history_updates,
    write_site_data,
)

ROOT = Path(__file__).resolve().parents[1]
SKIER_TABLE = ROOT / "layouts/partials/cross-country/skier-table.html"

FIELDS = [
    *CURRENT_RATINGS.values(),
    "Date",
    "City",
    "Country",
    "Sex",
    "Distance",
    "Event",
    "MS",
    "Technique",
    "Place",
    "Skier",
    "Nation",
    "ID",
    "Season",
    "Race",
    "Birthday",
    "Age",
    "Exp",
    *CURRENT_RATINGS.keys(),
]


def row(
    *,
    sex: str,
    athlete_id: int,
    skier: str,
    season: int,
    race: int,
    event: str,
    place: int,
    pelo: float,
    elo: float,
    date: str,
) -> dict[str, object]:
    result: dict[str, object] = {
        "Date": date,
        "City": "Ruka",
        "Country": "Finland",
        "Sex": sex,
        "Distance": "10",
        "Event": event,
        "MS": 0,
        "Technique": "C",
        "Place": place,
        "Skier": skier,
        "Nation": "Norway",
        "ID": athlete_id,
        "Season": season,
        "Race": race,
        "Birthday": "2000-01-02T00:00:00",
        "Age": 26,
        "Exp": 3,
    }
    result.update({column: elo for column in CURRENT_RATINGS.values()})
    result.update({column: pelo for column in CURRENT_RATINGS})
    return result


def write_history(path: Path, rows: list[dict[str, object]]) -> None:
    with path.open("w", newline="", encoding="utf-8") as handle:
        writer = csv.DictWriter(handle, fieldnames=FIELDS, lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)


class CrossCountrySiteDataTests(unittest.TestCase):
    def test_summer_display_regresses_once_without_mutating_ratings(self):
        source = {"Event": "Offseason", **{c: "1773.959740030765" for c in [*CURRENT_RATINGS, *CURRENT_RATINGS.values()]}}
        discounted = display_offseason_ratings([source])[0]
        self.assertAlmostEqual(float(discounted["Elo"]), 1702.8657790261502)
        self.assertEqual(source["Elo"], "1773.959740030765")
        self.assertEqual(display_offseason_ratings([discounted]), [discounted])

    def test_athlete_page_merges_generated_history_overlay(self) -> None:
        source = SKIER_TABLE.read_text(encoding="utf-8")
        self.assertIn("function mergeHistoryUpdates", source)
        self.assertIn("_athlete_history_updates.json", source)
        self.assertIn("skierData = mergeHistoryUpdates", source)

    def test_athlete_updates_include_rollover_and_current_season(self) -> None:
        rows = [
            row(
                sex="M",
                athlete_id=1,
                skier="Racer",
                season=2026,
                race=0,
                event="Offseason",
                place=1,
                pelo=1420,
                elo=1420,
                date="2026-05-01 00:00:00",
            ),
            row(
                sex="M",
                athlete_id=1,
                skier="Racer",
                season=2027,
                race=1,
                event="World Cup",
                place=1,
                pelo=1402,
                elo=1412,
                date="2026-11-27",
            ),
        ]

        updates = build_athlete_history_updates(
            [{key: str(value) for key, value in item.items()} for item in rows],
            2027,
        )["1"]

        self.assertEqual(updates["Date"], ["2026-05-01 00:00:00", "2026-11-27"])
        self.assertEqual(updates["Season"], [2026, 2027])
        self.assertEqual(updates["Elo"], [1402.0, 1412.0])
        self.assertEqual(updates["Pelo"], [1420.0, 1402.0])
        self.assertEqual(updates["Elo_Pct"], [100.0, 100.0])

    def test_current_table_contains_only_current_season_racers(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            men = root / "men.csv"
            ladies = root / "ladies.csv"
            men_rows = [
                row(
                    sex="M",
                    athlete_id=1,
                    skier="Racer",
                    season=2026,
                    race=0,
                    event="Offseason",
                    place=1,
                    pelo=1420,
                    elo=1420,
                    date="2026-05-01 00:00:00",
                ),
                row(
                    sex="M",
                    athlete_id=2,
                    skier="Inactive",
                    season=2026,
                    race=0,
                    event="Offseason",
                    place=2,
                    pelo=1500,
                    elo=1500,
                    date="2026-05-01 00:00:00",
                ),
                row(
                    sex="M",
                    athlete_id=1,
                    skier="Racer",
                    season=2027,
                    race=1,
                    event="World Cup",
                    place=1,
                    pelo=1402,
                    elo=1412,
                    date="2026-11-27",
                ),
                row(
                    sex="M",
                    athlete_id=1,
                    skier="Racer",
                    season=2027,
                    race=0,
                    event="Offseason",
                    place=1,
                    pelo=1412,
                    elo=1200,
                    date="2027-05-01",
                ),
            ]
            ladies_rows = [
                row(
                    sex="L",
                    athlete_id=3,
                    skier="Lady",
                    season=2026,
                    race=0,
                    event="Offseason",
                    place=1,
                    pelo=1400,
                    elo=1400,
                    date="2026-05-01 00:00:00",
                ),
                row(
                    sex="L",
                    athlete_id=3,
                    skier="Lady",
                    season=2027,
                    race=1,
                    event="World Cup",
                    place=1,
                    pelo=1385,
                    elo=1395,
                    date="2026-11-27",
                ),
            ]
            write_history(men, men_rows)
            write_history(ladies, ladies_rows)

            output = root / "output"
            write_site_data(
                men_history=men,
                ladies_history=ladies,
                season=2027,
                output_root=output,
            )

            current = json.loads((output / "M_chrono_current.json").read_text())
            all_time = json.loads((output / "M_chrono_all_time.json").read_text())
            self.assertEqual([record["ID"] for record in current], [1])
            self.assertEqual(current[0]["Pelo"], 1412.0)
            self.assertEqual(current[0]["Distance_Pelo"], 1412.0)
            self.assertEqual(current[0]["Birthday"], "2000-01-02")
            self.assertEqual([record["ID"] for record in all_time], [2, 1])
            self.assertEqual(all_time[0]["Overall"], 1500.0)
            self.assertEqual(all_time[0]["Overall_Date"], "2026-05-01 00:00:00")
            self.assertEqual(all_time[1]["Distance"], 1420.0)
            self.assertEqual(
                all_time[1]["Distance_Date"], "2026-05-01 00:00:00"
            )

    def test_writes_undiscounted_race_zero_and_race_archive(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            men = root / "men.csv"
            ladies = root / "ladies.csv"
            for path, sex, athlete_id in ((men, "M", 1), (ladies, "L", 2)):
                write_history(
                    path,
                    [
                        row(
                            sex=sex,
                            athlete_id=athlete_id,
                            skier=f"{sex} Winner",
                            season=2026,
                            race=0,
                            event="Offseason",
                            place=1,
                            pelo=1420,
                            elo=1420,
                            date="2026-05-01 00:00:00",
                        ),
                        row(
                            sex=sex,
                            athlete_id=athlete_id,
                            skier=f"{sex} Winner",
                            season=2027,
                            race=1,
                            event="World Cup",
                            place=1,
                            pelo=1402,
                            elo=1412,
                            date="2026-11-27",
                        ),
                    ],
                )
            output = root / "output"

            write_site_data(
                men_history=men,
                ladies_history=ladies,
                season=2027,
                output_root=output,
            )

            summary = json.loads((output / "L/2027/summary.json").read_text())
            rollover = json.loads((output / "L/2027/race_0.json").read_text())
            results = json.loads((output / "L/2027/race_1.json").read_text())
            seasons = json.loads((output / "L/seasons.json").read_text())
            athlete_ids = json.loads((output / "L_all_ids.json").read_text())
            skier_info = json.loads((output / "L/skier_info.json").read_text())
            skier_lookup = json.loads((output / "L_skiers_lookup.json").read_text())
            skier_group = json.loads(
                (output / "L/skiers_0_to_499_0.json").read_text()
            )
            head_to_head = json.loads(
                (output / "head2head/L_head2head_data.json").read_text()
            )
            race_lookup = json.loads(
                (output / "head2head/L_race_lookup.json").read_text()
            )
            self.assertEqual(summary[0]["race_number"], 0)
            self.assertEqual(summary[0]["date"], "2027-05-01")
            self.assertEqual(summary[0]["technique"], "")
            self.assertEqual(rollover[0]["previous_elo"], 1420.0)
            self.assertEqual(rollover[0]["new_elo"], 1412.0)
            self.assertEqual(rollover[0]["change"], -8.0)
            self.assertEqual(results[0]["previous_elo"], 1402.0)
            self.assertEqual(results[0]["new_elo"], 1412.0)
            self.assertEqual(results[0]["change"], 10.0)
            self.assertEqual(
                seasons[-1], {"season": 2027, "race_count": 1, "winner": None}
            )
            self.assertEqual(athlete_ids, {"2": "L Winner"})
            self.assertEqual(
                skier_info,
                [
                    {
                        "id": 2,
                        "skier": "L Winner",
                        "sex": "L",
                        "nation": "nor",
                        "image": "/img/flags/nor.svg",
                    }
                ],
            )
            self.assertEqual(skier_lookup[0]["group"], "0_to_499_0")
            self.assertEqual(skier_lookup[0]["nation_code"], "nor")
            self.assertEqual(skier_group["2"]["Race"], [0, 1])
            self.assertEqual(skier_group["2"]["Elo"], [1402.0, 1412.0])
            self.assertEqual(skier_group["2"]["Elo_Pct"], [100.0, 100.0])
            self.assertEqual(head_to_head["2"][0]["season"], "2027")
            self.assertEqual(head_to_head["2"][0]["distance"], "10")
            self.assertEqual(head_to_head["2"][0]["technique"], "C")
            self.assertEqual(head_to_head["2"][0]["ms"], "0")
            self.assertNotIn("ms", race_lookup["2027_1"])
            self.assertEqual(race_lookup["2027_1"]["distance"], "10")


class RefreshPlanTests(unittest.TestCase):
    def test_noop_and_changed_paths_preserve_unrelated_fresh_files(self):
        from pipelines.cross_country_site_data import plan_refresh, stage_refresh
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory); generated = root / 'generated'; published = root / 'published'
            generated.mkdir(); published.mkdir()
            (generated / 'same.json').write_text('{"n":1}')
            (published / 'same.json').write_text('{"n": 1}\n')
            (generated / 'changed.json').write_text('[2]')
            (published / 'changed.json').write_text('[1]')
            (generated / 'held.json').write_text('[3]')
            (published / 'held.json').write_text('[1]')
            plan = plan_refresh(generated, published, ['changed.json'], 'a'*40)
            self.assertEqual([r['path'] for r in plan['changed']], ['changed.json'])
            self.assertEqual([r['path'] for r in plan['held']], ['held.json'])
            (published / 'new-forecast.json').write_text('[99]')
            stage = root / 'stage'; stage_refresh(plan, generated, published, stage)
            self.assertEqual([p.name for p in stage.iterdir()], ['changed.json'])
            self.assertEqual((published / 'new-forecast.json').read_text(), '[99]')
            self.assertEqual((published / 'changed.json').read_text(), '[1]')
            self.assertFalse(plan_refresh(generated, generated.parent / 'empty', [], 'a'*40)['changed'])

    def test_changed_target_and_unsafe_scope_rejected_before_staging(self):
        from pipelines.cross_country_site_data import plan_refresh, stage_refresh
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory); generated=root/'generated'; published=root/'published'
            generated.mkdir(); published.mkdir()
            (generated/'x.json').write_text('[2]'); (published/'x.json').write_text('[1]')
            with self.assertRaises(ValueError): plan_refresh(generated,published,['../x.json'],'a'*40)
            plan=plan_refresh(generated,published,['x.json'],'a'*40)
            (published/'x.json').write_text('[3]')
            with self.assertRaisesRegex(ValueError,'preimage'): stage_refresh(plan,generated,published,root/'stage')
            self.assertFalse((root/'stage').exists())

    def test_exact_local_source_ref_and_input_bytes_are_required(self):
        import subprocess
        from pipelines.cross_country_site_data import verify_refresh_inputs
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory); subprocess.run(['git','init','-q',str(root)],check=True)
            source=root/'history.csv'; source.write_text('ID,Name\n1,Fictional\n')
            subprocess.run(['git','-C',str(root),'add','history.csv'],check=True)
            subprocess.run(['git','-C',str(root),'-c','user.name=Fixture','-c','user.email=fixture@example.invalid','commit','-qm','fixture'],check=True)
            ref=subprocess.check_output(['git','-C',str(root),'rev-parse','HEAD']).decode().strip()
            self.assertEqual(verify_refresh_inputs(root,ref,[source])[0]['path'],'history.csv')
            source.write_text('different')
            with self.assertRaisesRegex(ValueError,'differs'): verify_refresh_inputs(root,ref,[source])
            with self.assertRaises(ValueError): verify_refresh_inputs(root,'HEAD',[source])

    def test_stage_cannot_mutate_generated_or_published_roots(self):
        from pipelines.cross_country_site_data import stage_refresh
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            generated, published = root / 'generated', root / 'published'
            generated.mkdir(); published.mkdir()
            for stage in (generated / 'stage', published / 'stage', root):
                with self.assertRaisesRegex(ValueError, 'separate'):
                    stage_refresh({'changed': []}, generated, published, stage)
            self.assertEqual(list(generated.iterdir()), [])
            self.assertEqual(list(published.iterdir()), [])




class SharedDisplayRefreshAuthorityTests(unittest.TestCase):
    def normal_args(self, root):
        return ["site", "--men-history", str(root / "history.csv"), "--ladies-history", str(root / "history.csv"),
                "--season", "2027", "--output-root", str(root.parent / "generated"), "--as-of", "2026-12-13",
                "--men-ranking-history", str(root / "history.csv"), "--ladies-ranking-history", str(root / "history.csv"),
                "--men-relay-history", str(root / "history.csv"), "--ladies-relay-history", str(root / "history.csv"),
                "--team-sprint-history", str(root / "history.csv")]

    def fixture(self, parent):
        root = parent / "accepted"
        root.mkdir()
        (root / "history.csv").write_text("ID,Skier\n42,Fictional\n")
        (root / "names.json").write_text('{"schema_version":"fictional-CLI-authority","overrides":[]}')
        modules = root / "elo/python/ski/polars"
        modules.mkdir(parents=True)
        paths = [modules / name for name in ("athlete_registry_tools.py", "cross_country_athlete_registry.py", "cross_country_prediction_sources.py")]
        for path in paths:
            path.write_text("# fictional accepted policy input; exporter execution stubbed in this unit test\n")
        subprocess.run(["git", "init", "-q", str(root)],check=True)
        subprocess.run(["git", "-C", str(root), "add", "."],check=True)
        subprocess.run(["git", "-C", str(root), "-c", "user.name=Fixture", "-c", "user.email=fixture@example.invalid", "commit", "-qm", "fixture"],check=True)
        ref = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"]).decode().strip()
        args = self.normal_args(root) + ["--display-names", str(root / "names.json"), "--registry-source-root", str(root),
                "--refresh-source-root", str(root), "--refresh-source-ref", ref,
                "--published-root", str(parent / "published"), "--change-plan", str(parent / "plan.json"), "--allow-change", "fixture.json"]
        (parent / "published").mkdir()
        return root, paths, args

    def test_cli_pair_validation_and_default_forwarding(self):
        from pipelines import cross_country_site_data as exporter
        with tempfile.TemporaryDirectory() as d:
            root=Path(d)
            with patch.object(sys,"argv",self.normal_args(root)), patch.object(exporter,"write_site_data") as write:
                self.assertEqual(exporter.main(),0)
                self.assertIsNone(write.call_args.kwargs["display_names"])
                self.assertIsNone(write.call_args.kwargs["registry_source_root"])
            for extra in (["--display-names","names.json"],["--registry-source-root","accepted"]):
                with patch.object(sys,"argv",self.normal_args(root)+extra), contextlib.redirect_stderr(io.StringIO()), self.assertRaises(SystemExit):
                    exporter.parse_args()

    def test_refresh_receipt_pins_actual_resolver_core_and_dependency(self):
        from pipelines import cross_country_site_data as exporter
        with tempfile.TemporaryDirectory() as d:
            parent=Path(d);root, paths, args=self.fixture(parent)
            def write(**kw):
                self.assertEqual(kw["registry_source_root"],root)
                self.assertEqual(kw["display_names"],root/"names.json")
                kw["output_root"].mkdir()
                (kw["output_root"]/"fixture.json").write_text('["fictional output"]')
            with patch.object(sys,"argv",args), patch.object(exporter,"write_site_data",side_effect=write):
                self.assertEqual(exporter.main(),0)
            plan=json.loads((parent/"plan.json").read_text())
            self.assertTrue({p.relative_to(root).as_posix() for p in paths} <= {x["path"] for x in plan["inputs"]})
            self.assertIn("names.json",{x["path"] for x in plan["inputs"]})

    def test_modified_policy_module_rejects_before_export(self):
        from pipelines import cross_country_site_data as exporter
        for name in ("athlete_registry_tools.py", "cross_country_athlete_registry.py", "cross_country_prediction_sources.py"):
            with self.subTest(module=name), tempfile.TemporaryDirectory() as d:
                parent=Path(d);root,paths,args=self.fixture(parent)
                next(p for p in paths if p.name==name).write_text("# changed after accepted source pin\n")
                with patch.object(sys,"argv",args), patch.object(exporter,"write_site_data") as write, self.assertRaisesRegex(ValueError,"differs from pinned source"):
                    exporter.main()
                write.assert_not_called()
                self.assertFalse((parent/"plan.json").exists())

    def test_policy_mutation_during_export_cannot_produce_publish_plan(self):
        from pipelines import cross_country_site_data as exporter
        with tempfile.TemporaryDirectory() as d:
            parent=Path(d);root,paths,args=self.fixture(parent)
            def mutate(**kw):
                kw["output_root"].mkdir()
                paths[0].write_text("# concurrent source change\n")
            with patch.object(sys,"argv",args),patch.object(exporter,"write_site_data",side_effect=mutate),self.assertRaisesRegex(ValueError,"differs from pinned source"):
                exporter.main()
            self.assertFalse((parent/"plan.json").exists())




class NormalPinnedDisplayCallerTests(unittest.TestCase):
    def setup_source(self, parent, with_override=False):
        root=parent/"Ski";root.mkdir()
        shared=root/"elo/python/ski/polars";shared.mkdir(parents=True)
        fixture=ROOT/"tests/fixtures/registry_display_api"
        for name in ("athlete_registry_tools.py","cross_country_athlete_registry.py","cross_country_prediction_sources.py"):
            shutil.copyfile(fixture/name,shared/name)
        for name, sex, aid, skier in (("men.csv","M",42,"Accepted Fixture"),("ladies.csv","L",43,"Lady Fixture")):
            write_history(root/name,[
                row(sex=sex,athlete_id=aid,skier=skier,season=2026,race=0,event="Offseason",place=0,pelo=1400,elo=1400,date="2026-05-01"),
                row(sex=sex,athlete_id=aid,skier=skier,season=2027,race=1,event="World Cup",place=1,pelo=1400,elo=1410,date="2026-12-13"),
            ])
        with (root/"teams.csv").open("w",newline="") as handle:
            writer=csv.DictWriter(handle,fieldnames=["Date","Race","Season","Place","Event","Distance","Sex","Nation","TeamMembers","MemberIDs"])
            writer.writeheader()
            for sex,names,ids in (("M","Accepted Fixture, Other Fixture","42,77"),("L","Lady Fixture, Other Lady","43,78")):
                writer.writerow(dict(Date="2026-12-13",Race=1,Season=2027,Place=1,Event="World Cup",Distance="Ts",Sex=sex,Nation="Norway",TeamMembers=names,MemberIDs=ids))
        resource=shared/"athlete_display_names.json"
        if with_override:
            resource.write_text(json.dumps({"schema_version":"nordicnumbers.athlete-display-names/v1","overrides":[{
                "sector":"CC","sex":"M","local_id":"42","source_role":"canonical_local",
                "display_name":"Preferred Fixture","active":True,"source_names":["Accepted Fixture"],
                "previous_display_names":[],"reason":"fictional normal caller proof"}]}))
        subprocess.run(["git","init","-q",str(root)],check=True)
        subprocess.run(["git","-C",str(root),"add","."],check=True)
        subprocess.run(["git","-C",str(root),"-c","user.name=Fixture","-c","user.email=fixture@example.invalid","commit","-qm","fixture"],check=True)
        ref=subprocess.check_output(["git","-C",str(root),"rev-parse","HEAD"]).decode().strip()
        args=[sys.executable,"-B","-m","pipelines.cross_country_site_data",
              "--men-history",str(root/"men.csv"),"--ladies-history",str(root/"ladies.csv"),
              "--men-ranking-history",str(root/"men.csv"),"--ladies-ranking-history",str(root/"ladies.csv"),
              "--men-relay-history",str(root/"teams.csv"),"--ladies-relay-history",str(root/"teams.csv"),
              "--team-sprint-history",str(root/"teams.csv"),"--season","2027","--as-of","2026-12-13",
              "--output-root",str(parent/"generated"),"--registry-source-root",str(root),
              "--display-names",str(resource),"--refresh-source-root",str(root),"--refresh-source-ref",ref,
              "--input-receipt",str(parent/"input-receipt.json")]
        return root,resource,ref,args

    def run_normal(self,args):
        return subprocess.run(args,cwd=ROOT,capture_output=True,text=True,timeout=20)

    def test_normal_CLI_absent_resource_is_pinned_neutral_without_inventing_names(self):
        with tempfile.TemporaryDirectory() as d:
            parent=Path(d);root,resource,ref,args=self.setup_source(parent)
            before=(root/"men.csv").read_bytes();result=self.run_normal(args)
            self.assertEqual(result.returncode,0,result.stdout+result.stderr)
            receipt=json.loads((parent/"input-receipt.json").read_text())
            self.assertEqual(receipt["source_ref"],ref)
            self.assertTrue(receipt["display_resource_absent_neutral"])
            self.assertFalse(receipt["identity_adoption"])
            absent=[r for r in receipt["inputs"] if r.get("status")=="absent_neutral"]
            self.assertEqual(len(absent),1);self.assertIsNone(absent[0]["blob"])
            self.assertFalse(resource.exists())
            self.assertEqual(json.loads((parent/"generated/M_all_ids.json").read_text()),{"42":"Accepted Fixture"})
            self.assertEqual((root/"men.csv").read_bytes(),before)
            self.assertEqual(subprocess.check_output(["git","-C",str(root),"status","--porcelain"]).decode(),"")

    def test_normal_CLI_existing_shared_override_changes_label_only(self):
        with tempfile.TemporaryDirectory() as d:
            parent=Path(d);root,resource,ref,args=self.setup_source(parent,True)
            before=(root/"men.csv").read_bytes();result=self.run_normal(args)
            self.assertEqual(result.returncode,0,result.stdout+result.stderr)
            self.assertEqual(json.loads((parent/"generated/M_all_ids.json").read_text()),{"42":"Preferred Fixture"})
            info=json.loads((parent/"generated/M/skier_info.json").read_text())[0]
            self.assertEqual((info["id"],info["skier"]),(42,"Preferred Fixture"))
            current=json.loads((parent/"generated/M_chrono_current.json").read_text())[0]
            self.assertEqual(current["Pelo"],1410);self.assertEqual(current["Skier"],"Accepted Fixture")
            receipt=json.loads((parent/"input-receipt.json").read_text());self.assertFalse(receipt["display_resource_absent_neutral"])
            self.assertEqual((root/"men.csv").read_bytes(),before)

    def test_uncommitted_override_is_not_neutral_or_accepted(self):
        with tempfile.TemporaryDirectory() as d:
            parent=Path(d);root,resource,ref,args=self.setup_source(parent)
            resource.write_text('{}');result=self.run_normal(args)
            self.assertNotEqual(result.returncode,0);self.assertIn("outside pinned source",result.stderr)
            self.assertFalse((parent/"generated").exists());self.assertFalse((parent/"input-receipt.json").exists())

    def test_missing_accepted_override_does_not_silently_fall_back(self):
        with tempfile.TemporaryDirectory() as d:
            parent=Path(d);root,resource,ref,args=self.setup_source(parent,True);resource.unlink();result=self.run_normal(args)
            self.assertNotEqual(result.returncode,0);self.assertIn("accepted optional input is missing",result.stderr)
            self.assertFalse((parent/"generated").exists())

    def test_code_tamper_stops_before_normal_export(self):
        with tempfile.TemporaryDirectory() as d:
            parent=Path(d);root,resource,ref,args=self.setup_source(parent)
            (resource.parent/"athlete_registry_tools.py").write_text("raise AssertionError('unaccepted source must not execute')\n")
            result=self.run_normal(args);self.assertNotEqual(result.returncode,0);self.assertIn("differs from pinned source",result.stderr)
            self.assertFalse((parent/"generated").exists())

    def test_receipt_cannot_overwrite_source_or_existing_file(self):
        for mode in ("source","existing"):
            with self.subTest(mode=mode),tempfile.TemporaryDirectory() as d:
                parent=Path(d);root,resource,ref,args=self.setup_source(parent)
                target=root/"new-receipt.json" if mode=="source" else parent/"receipt.json"
                if mode=="existing":target.write_text("old")
                args[-1]=str(target);result=self.run_normal(args)
                self.assertNotEqual(result.returncode,0);self.assertIn("new and outside",result.stderr)
                self.assertFalse((parent/"generated").exists())
                if mode=="existing":self.assertEqual(target.read_text(),"old")

    def test_normal_workflow_uses_current_accepted_sha_and_retains_input_receipt(self):
        workflow=(ROOT/".github/workflows/cross-country-site-data-update.yml").read_text()
        generation=workflow.split("      - name: Generate cross-country site artifacts\n",1)[1].split("\n      - name:",1)[0]
        self.assertIn("SITE_SOURCE_REF: ${{ steps.publish_ski.outputs.sha }}",generation)
        for flag in ("--registry-source-root ../external/ski","--display-names ../external/ski/elo/python/ski/polars/athlete_display_names.json",'--refresh-source-ref "$SITE_SOURCE_REF"','--input-receipt "$SITE_INPUT_RECEIPT"'):
            self.assertIn(flag,generation)
        self.assertIn("${{ runner.temp }}/cross-country-site-inputs.json",workflow.split("      - name: Upload update evidence",1)[1])


if __name__ == "__main__":
    unittest.main()
