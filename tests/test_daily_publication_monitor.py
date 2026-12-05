"""Synthetic observer boundaries; no external fetch, issue, SMTP or dispatch."""
from datetime import UTC, date, datetime
import importlib.util
import io
import json
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch
from urllib.error import HTTPError

ROOT = Path(__file__).resolve().parents[1]
if (ROOT.parent/'dependencies').is_dir():sys.path.insert(0,str(ROOT.parent/'dependencies'))
sys.path.insert(0,str(ROOT/'.github/scripts'))
import daily_publication_monitor as m

DAY=date(2026,12,5)
NOW=datetime(2026,12,5,7,tzinfo=UTC)
REQUIRED={'alpine':['alpine'],'cross-country':['cross-country-individual'],'skijump':['ski-jumping'],'nordic-combined':['nordic-combined'],'biathlon':['biathlon']}

def snapshot():
    return {'date':str(DAY),'required':dict(REQUIRED),'fragments':[],'post':{'exists':False,'valid':False},'public':{'state':'not_checked'},'runs':[]}

def post():
    return '---\ntitle: "Race Picks for 12/05/2026"\ndraft: false\n---\n'+''.join('## '+m.LABELS[s]+'\n{{< '+s+'/datatable "'+s+'/drafts/race-picks/20261205/fixture" >}}\n' for s in REQUIRED)

class Response(io.BytesIO):
    status=200
    url='https://www.daehl-e.com/post/race-picks/20261205/'

class MonitorTests(unittest.TestCase):
    def test_no_content_no_work_waiting_and_deadline(self):
        s=snapshot();r=m.assess(s,NOW)
        self.assertEqual(r['status'],'waiting');self.assertEqual(len(r['missing_sports']),5);self.assertTrue(r['alert_due']);self.assertFalse(r['published_verified'])
        self.assertFalse(m.assess(s,datetime(2026,12,5,6,9,tzinfo=UTC))['alert_due'])
        s['required']={};r=m.assess(s,NOW);self.assertEqual(r['status'],'no_work');self.assertFalse(r['alert_due'])
    def test_all_five_fragments_combined_success_is_not_publication(self):
        s=snapshot();s['fragments']=[n for v in REQUIRED.values() for n in v]
        s['runs']=[{'status':'completed','conclusion':'success','url':'https://example.invalid/run'}]
        r=m.assess(s,NOW);self.assertEqual(r['status'],'waiting');self.assertEqual(r['missing_sports'],[]);self.assertTrue(r['alert_due'])
        s['runs'][0].update(status='in_progress',conclusion=None);self.assertEqual(m.assess(s,NOW)['status'],'running')
        s['runs'][0].update(status='completed',conclusion='failure');self.assertEqual(m.assess(s,NOW)['status'],'failed')
    def test_actual_post_live_headers_and_403_unknown_boundary(self):
        text=post();s=snapshot();s['post']=m.inspect_post(text,DAY,REQUIRED);self.assertTrue(s['post']['valid'])
        html='<h1>Race Picks for 12/05/2026</h1>'+''.join('<h2>'+m.LABELS[x]+'</h2><table></table>' for x in REQUIRED)
        with patch.object(m,'urlopen',return_value=Response(html.encode())):
            s['public']=m.fetch_public(Response.url,DAY,REQUIRED,5)
        self.assertEqual(m.assess(s,NOW)['status'],'published')
        for code,state in [(403,'unknown'),(404,'not_found')]:
            with patch.object(m,'urlopen',side_effect=HTTPError(Response.url,code,'fixture',{},None)):
                s['public']=m.fetch_public(Response.url,DAY,REQUIRED,5)
            self.assertEqual(s['public']['state'],state)
            self.assertEqual(m.assess(s,NOW)['status'],'deployment_unverified')
        s['post']=m.inspect_post(text.replace('## Alpine','## Wrong'),DAY,REQUIRED)
        self.assertEqual(m.assess(s,NOW)['status'],'failed')
        self.assertFalse(m.inspect_post(text.replace('20261205','20261204'),DAY,REQUIRED)['valid'])
    def test_per_sport_source_and_actual_fetch_assessment_reject_missing_alpine(self):
        text=post()
        for sport in ('cross-country','nordic-combined','biathlon'):
            token='{{< '+sport+'/datatable "'+sport+'/drafts/race-picks/20261205/fixture" >}}'
            text=text.replace(token,token+'\n'+token)
        source=m.inspect_post(text,DAY,REQUIRED)
        self.assertTrue(source['valid']);self.assertEqual(source['tables'],8)
        html='<h1>Race Picks for 12/05/2026</h1>'+''.join('<h2>'+m.LABELS[x]+'</h2><h3>Event</h3>'+'<table></table>'*source['sport_tables'][x] for x in REQUIRED)
        s=snapshot();s['post']=source
        with patch.object(m,'urlopen',return_value=Response(html.encode())):
            s['public']=m.fetch_public(Response.url,DAY,REQUIRED,8,source['sport_tables'])
        self.assertEqual(m.assess(s,NOW)['status'],'published')
        alpine='{{< alpine/datatable "alpine/drafts/race-picks/20261205/fixture" >}}'
        # The original review mutation leaves the heading and seven other tables.
        for mutated in (text.replace(alpine,''),text.replace(alpine,alpine.replace('alpine/datatable','cross-country/datatable'))):
            s['post']=m.inspect_post(mutated,DAY,REQUIRED)
            r=m.assess(s,NOW);self.assertEqual(r['status'],'failed');self.assertTrue(r['alert_due']);self.assertFalse(r['published_verified'])
        s['post']=source
        bad_html='<h1>Race Picks for 12/05/2026</h1>'+''.join('<h2>'+m.LABELS[x]+'</h2><h3>Event</h3>'+'<table></table>'*(0 if x=='alpine' else source['sport_tables'][x]+(1 if x=='cross-country' else 0)) for x in REQUIRED)
        with patch.object(m,'urlopen',return_value=Response(bad_html.encode())):
            s['public']=m.fetch_public(Response.url,DAY,REQUIRED,8,source['sport_tables'])
        r=m.assess(s,NOW);self.assertEqual(r['status'],'deployment_unverified');self.assertTrue(r['alert_due']);self.assertFalse(r['published_verified'])

    def test_existing_schedule_and_collect_bind_expected_sports_not_run_success(self):
        with tempfile.TemporaryDirectory() as temp:
            root=Path(temp);ski=root/'ski';blog=root/'blog';blog.mkdir()
            for sport,(_,_,_,source,_) in __import__('release_supervisor').SPECS.items():
                p=ski/f'elo/python/{source}/polars/excel365/races.csv';p.parent.mkdir(parents=True,exist_ok=True);p.write_text('Date,Sex,Distance\n12/05/2026,M,Sprint\n')
            def api(repo,endpoint,**kwargs):
                if endpoint.endswith('/artifacts?per_page=100'):return {'artifacts':[{'id':1,'name':'retained-combined-report','expired':False}]}
                return {'workflow_runs':[{'id':2,'html_url':'https://example.invalid/2','created_at':'2026-12-05T06:00:00Z','status':'completed','conclusion':'success'}]}
            with patch.object(m,'api',side_effect=api),patch.object(m,'fetch_public') as fetch:
                r=m.collect('fixture/repo',ski,blog,DAY,NOW)
            fetch.assert_not_called();self.assertEqual(r['required'],REQUIRED);self.assertEqual(m.assess(r,NOW)['status'],'waiting');self.assertEqual(r['combined_reports'][0]['artifact_id'],1)
    def test_issue_channel_durable_failure_and_no_dispatch_or_email(self):
        report=m.assess(snapshot(),NOW);calls=[]
        with patch.object(m,'find_issues',return_value=[]),patch.object(m,'api',side_effect=lambda *a,**k:calls.append((a,k))):m.maintain_incident('fixture/repo',report)
        self.assertEqual(calls[0][0][1],'issues');self.assertEqual(calls[0][1]['method'],'POST');self.assertIn('missing_sports',calls[0][1]['payload']['body'])
        class Fixed(datetime):
            @classmethod
            def now(cls,tz=None):return NOW
        with tempfile.TemporaryDirectory() as temp:
            path=Path(temp)/'report.json';argv=['monitor','--date',str(DAY),'--ski-root',temp,'--report',str(path),'--alert']
            with patch.object(sys,'argv',argv),patch.object(m,'datetime',Fixed),patch.object(m,'collect',side_effect=RuntimeError('upstream fixture failure')),patch.object(m,'find_issues',return_value=[]),patch.object(m,'api',side_effect=RuntimeError('issue unavailable')),patch('builtins.print'):
                self.assertEqual(m.main(),2)
            r=json.loads(path.read_text());self.assertEqual(r['status'],'failed');self.assertTrue(r['alert_due']);self.assertIn('notification_error',r)
    def test_workflow_observer_is_always_independent_and_read_only_for_actions(self):
        w=(ROOT/'.github/workflows/daily-release-supervisor.yml').read_text();job=w.split('  observe-publication:',1)[1]
        self.assertIn('needs: supervise\n    if: always()',job);self.assertIn('actions: read',job);self.assertNotIn('actions: write',job)
        self.assertIn('Observe expected page and maintain issue alert without reruns\n        if: always()',job)
        self.assertIn('Retain independent publication observation even after failure\n        if: always()',job)
        self.assertNotIn('SMTP',job);self.assertNotIn('workflow run',job);self.assertIn('--report "$RUNNER_TEMP/daily-publication/report.json"',job)
        source=(ROOT/'.github/scripts/daily_publication_monitor.py').read_text();self.assertNotIn('/dispatches',source);self.assertNotIn('send_digest',source)

if __name__=='__main__':unittest.main()
