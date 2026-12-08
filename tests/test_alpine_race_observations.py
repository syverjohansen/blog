"""Synthetic whole-event display fixture; no accepted history, ratings or native fetch."""
import copy
import hashlib
import json
from pathlib import Path
import subprocess
import tempfile
import unittest
from pipelines import alpine_race_observations as m


def fixture(root, extra_status=None):
    event={'event_id':'FIS:AL:race:999999:final:L','source_namespace':'FIS:AL','source_event_id':'999999','stage':'final','sex':'L','date':'2026-11-29','season':2027,'race':5,'discipline':'Slalom','city':'Fixture','country':'Fixtureland','source_url':'https://www.fis-ski.com/DB/general/results.html?sectorcode=AL&raceid=999999'}
    statuses=['FINISHED']*27+['DNF2']*3+['DNQ']*19+['DNF1']*12+['DNS1']
    if extra_status:statuses[49 if extra_status=='DSQ1' else 27]=extra_status
    rows=[]
    for i,status in enumerate(statuses):
        place=5 if i==5 else i+1
        rows.append({**{k:v for k,v in event.items() if k not in ('city','country','source_url')},'name':f'Fixture athlete {i}','nation':'NOR','fis_competitor_id':str(900000+i),'fis_code':str(800000+i),'canonical_athlete_id':None,'run1_time_source':'official_final' if i<49 else '',
                     'source_sha256':'a'*64,'parser_sha256':'b'*64,
                     'official_place':place if status=='FINISHED' else None,'result_status':status,
                     'run1_status':'COMPLETE' if i<49 else 'DNF' if status!='DNS1' else 'DNS','run2_status':'COMPLETE' if status=='FINISHED' else 'NOT_REACHED',
                     'run1_time':'50.68' if i<49 else None,'run2_time':'50.25' if status=='FINISHED' else None,'total_time':'1:40.93' if status=='FINISHED' else None,
                     'elo_order':place if i<27 else i+1 if i<49 else 50 if i<61 else None,
                     'elo_group':m.GROUPS[status],
                     'elo_eligible':status!='DNS1','placing_points_eligible':status=='FINISHED'})
    raw=b''.join((json.dumps(row)+'\n').encode() for row in rows);file=root/'observations/L-2027-5.jsonl';file.parent.mkdir(parents=True,exist_ok=True);file.write_bytes(raw)
    counts={status:statuses.count(status) for status in set(statuses)}
    manifest={'schema_version':m.SCHEMA,'inputs':{'bundle_manifest_sha256':None,'activation_authority_sha256':None},'events':[{'event':event,'observations':{'file':'observations/L-2027-5.jsonl','bytes':len(raw),'sha256':hashlib.sha256(raw).hexdigest()},'observation_count':62,'public_count':61,'status_counts':counts}]}
    path=root/'manifest.json';path.write_text(json.dumps(manifest));return path,hashlib.sha256(path.read_bytes()).hexdigest(),rows,manifest


class ObservationTests(unittest.TestCase):
    def setUp(self):
        from unittest.mock import patch
        from pipelines import alpine_legacy_snapshot
        fixture_mode=patch.object(alpine_legacy_snapshot,'ACTIVE_SELECTION_SHA256',None)
        fixture_mode.start();self.addCleanup(fixture_mode.stop)

    def test_full_62_observations_show_61_only_dns1_excluded_no_fake_ratings_or_places(self):
        with tempfile.TemporaryDirectory() as d:
            path,sha,rows,manifest=fixture(Path(d));view=m.load_views(path,sha,2027)[('L',5)]
            self.assertEqual(61,len(view['rows']));self.assertEqual(62,view['observation_count']);self.assertEqual(27,sum(r['official_place'] is not None for r in view['rows']))
            self.assertEqual({'FINISHED':27,'DNF2':3,'DNQ':19,'DNF1':12,'DNS1':1},view['status_counts'])
            self.assertEqual(12,len([r for r in view['rows'] if r['elo_order']==50]))
            self.assertTrue(all(r['place'] is None for r in view['rows'] if r['result_status']!='FINISHED'))
            self.assertTrue(all(r['previous_elo'] is None and r['new_elo'] is None and r['change'] is None and r['id'] is None for r in view['rows']))
            self.assertEqual([str(900000+i) for i in range(61)],[r['fis_competitor_id'] for r in view['rows']])
            self.assertEqual(62,len(rows))

    def test_dns2_dsq2_and_dsq1_are_retained(self):
        for status in ('DNS2','DSQ2','DSQ1'):
            with self.subTest(status=status),tempfile.TemporaryDirectory() as d:
                path,sha,_,_=fixture(Path(d),status);rows=m.load_views(path,sha,2027)[('L',5)]['rows']
                self.assertEqual(61,len(rows));self.assertIn(status,[r['result_status'] for r in rows])

    def test_digest_count_native_event_and_place_attacks_reject(self):
        for change in ('digest','bytes','public_count','native_duplicate','source','event','fake_place','dns1_order','unsafe_file','extra_rating','extra_points','extra_resolution','enriched_id','authority'):
            with self.subTest(change=change),tempfile.TemporaryDirectory() as d:
                root=Path(d);path,sha,rows,manifest=fixture(root);descriptor=manifest['events'][0]['observations']
                if change=='digest':sha='f'*64
                elif change=='bytes':descriptor['bytes']+=1
                elif change=='public_count':manifest['events'][0]['public_count']=62
                elif change=='unsafe_file':descriptor['file']='../observations.jsonl'
                elif change=='authority':manifest['inputs']['activation_authority_sha256']='a'*64
                else:
                    if change=='native_duplicate':rows[1]['fis_competitor_id']=rows[0]['fis_competitor_id']
                    elif change=='source':rows[1]['source_sha256']='c'*64
                    elif change=='event':rows[1]['source_event_id']='123456'
                    elif change=='fake_place':rows[27]['official_place']=28
                    elif change=='extra_rating':rows[0]['Elo']=None
                    elif change=='extra_points':rows[0]['Points']=None
                    elif change=='extra_resolution':rows[0]['canonical_resolution']=None
                    elif change=='enriched_id':rows[0]['canonical_athlete_id']='42'
                    else:rows[-1]['elo_order']=62
                    raw=b''.join((json.dumps(row)+'\n').encode() for row in rows);(root/descriptor['file']).write_bytes(raw);descriptor.update(bytes=len(raw),sha256=hashlib.sha256(raw).hexdigest())
                if change!='digest':path.write_text(json.dumps(manifest));sha=hashlib.sha256(path.read_bytes()).hexdigest()
                with self.assertRaises(ValueError):m.load_views(path,sha,2027)

    def test_overlay_and_historical_republish_preserve_unselected_archives_and_race0(self):
        with tempfile.TemporaryDirectory() as d:
            root=Path(d);path,sha,_,_=fixture(root/'input');out=root/'public';season=out/'L/2027';season.mkdir(parents=True)
            summary=[{'race_number':0,'date':'2027-05-01'},{'race_number':5,'date':'2026-11-29','city':'Fixture','country':'Fixtureland','distance':'Slalom','event':'World Cup'}]
            (season/'summary.json').write_text(json.dumps(summary));(season/'race_0.json').write_text('SENTINEL');(season/'race_4.json').write_text('OTHER');(out/'unrelated.txt').write_text('KEEP')
            m.republish_archives(path,sha,out,[2027]);new=json.loads((season/'race_5.json').read_text());summaries=json.loads((season/'summary.json').read_text())
            self.assertEqual(61,len(new));self.assertEqual(27,summaries[1]['status_counts']['FINISHED']);self.assertEqual('SENTINEL',(season/'race_0.json').read_text());self.assertEqual('OTHER',(season/'race_4.json').read_text());self.assertEqual('KEEP',(out/'unrelated.txt').read_text())
            bad=copy.deepcopy(summaries);bad[1]['date']='2026-11-30'
            with self.assertRaises(ValueError):m.overlay_archive(bad,{},m.load_views(path,sha,2027),'L')

    def test_browser_renderer_actual_module_and_legacy_support(self):
        with tempfile.TemporaryDirectory() as d:
            path,sha,_,_=fixture(Path(d));rows=m.load_views(path,sha,2027)[('L',5)]['rows']
            script=Path(__file__).with_name('alpine_race_display_node.cjs')
            result=subprocess.run(['node',str(script)],input=json.dumps(rows),text=True,capture_output=True,check=True)
            self.assertIn('PASS 61',result.stdout)

    def test_actual_page_metadata_callback_renders_source_labels_as_text(self):
        script=Path(__file__).with_name('alpine_race_metadata_node.cjs')
        result=subprocess.run(['node',str(script)],text=True,capture_output=True,check=True)
        self.assertIn('PASS literal metadata',result.stdout)

    def test_workflow_routes_only_accepted_tracked_manifest_and_fails_missing_or_tampered(self):
        import os,re,textwrap
        workflow=(Path(__file__).resolve().parents[1]/'.github/workflows/alpine-site-data-update.yml').read_text()
        block=workflow.split('      - name: Generate all Alpine site artifacts',1)[1].split('      - name:',1)[0]
        code=textwrap.dedent(block.split('        run: |\n',1)[1]);code=re.sub(r'\$\{\{[^}]+\}\}','2027',code)
        for mode in ('absent','tracked','missing','tampered','untracked'):
            with self.subTest(mode=mode),tempfile.TemporaryDirectory() as d:
                root=Path(d);ski=root/'external/ski';ski.mkdir(parents=True)
                def git(*args):return subprocess.check_output(['git','-C',str(ski),*args],stderr=subprocess.DEVNULL).decode().strip()
                git('init','-b','main');git('config','user.name','Fixture');git('config','user.email','fixture@example.invalid')
                prefix=ski/'elo/python/alpine/polars/race_observations'
                if mode not in ('absent','untracked'):path,sha,_,_=fixture(prefix)
                (ski/'sentinel').write_text('keep');git('add','.');git('commit','-m','accepted source');source=git('rev-parse','HEAD')
                if mode=='missing':path.unlink()
                elif mode=='tampered':path.write_text('{}')
                elif mode=='untracked':fixture(prefix)
                bin=root/'bin';bin.mkdir();capture=root/'args.json'
                uv=bin/'uv';uv.write_text('#!/usr/bin/env python3\nimport sys,os,json\nopen(os.environ["CAPTURE"],"w").write(json.dumps(sys.argv[1:]))\n');uv.chmod(0o755)
                checksum=bin/'sha256sum';checksum.write_text('#!/usr/bin/env python3\nimport sys,hashlib\nprint(hashlib.sha256(open(sys.argv[1],"rb").read()).hexdigest()+"  "+sys.argv[1])\n');checksum.chmod(0o755)
                env=dict(os.environ,PATH=str(bin)+os.pathsep+os.environ['PATH'],CAPTURE=str(capture),SKI_SHA=source)
                run=subprocess.run(['bash','-e','-c',code],cwd=root,env=env,capture_output=True,text=True)
                if mode in ('absent','tracked'):
                    self.assertEqual(0,run.returncode,run.stderr);args=json.loads(capture.read_text())
                    self.assertEqual(mode=='tracked','--race-observations-manifest' in args)
                    if mode=='tracked':self.assertEqual(sha,args[args.index('--race-observations-sha256')+1])
                else:self.assertNotEqual(0,run.returncode);self.assertFalse(capture.exists())

    def test_site_export_uses_view_without_changing_legacy_ratings_or_other_sex(self):
        from tests.test_alpine_site_data import row,write_history
        from pipelines.alpine_site_data import write_site_data,SiteDataError
        with tempfile.TemporaryDirectory() as d:
            root=Path(d);path,sha,_,_=fixture(root/'input');men=root/'men.csv';ladies=root/'ladies.csv'
            for file,sex in ((men,'M'),(ladies,'L')):
                source=[row(sex=sex,athlete_id=42,skier='Legacy classified',season=2026,race=0,event='Offseason',place=1,pelo=1400,elo=1380,date='2026-05-01'),
                        row(sex=sex,athlete_id=42,skier='Legacy classified',season=2027,race=5,event='World Cup',place=1,pelo=1380,elo=1390,date='2026-11-29')]
                for item in source:item.update(City='Fixture',Country='Fixtureland')
                write_history(file,source)
            output=root/'site'
            write_site_data(men_history=men,ladies_history=ladies,season=2027,output_root=output,race_observations_manifest=path,race_observations_sha256=sha)
            public=json.loads((output/'L/2027/race_5.json').read_bytes());legacy=json.loads((output/'M/2027/race_5.json').read_bytes())
            self.assertEqual(61,len(public));self.assertTrue(all(r['id'] is None and r['new_elo'] is None for r in public))
            self.assertEqual(1390.0,legacy[0]['new_elo']);self.assertEqual(1390.0,json.loads((output/'L_chrono_current.json').read_bytes())[0]['Pelo'])
            with self.assertRaises(SiteDataError):write_site_data(men_history=men,ladies_history=ladies,season=2027,output_root=root/'bad',race_observations_manifest=path)
