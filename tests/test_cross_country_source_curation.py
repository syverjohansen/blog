import copy
from datetime import date
import unittest
from unittest.mock import patch
from pipelines import cross_country_source_identity_curation as module


class SourceCurationConsumerTests(unittest.TestCase):
    def setUp(self):
        self.bindings=module.bindings();self.items={}
        for b in self.bindings:
            c=b['record']['source_claim'];raw=c['raw_and_normalized_pointers'];parent=raw['raw_parent_replying_to']
            self.items[c['status_id']]={'status_id':c['status_id'],'source_url':c['url'],'published_at':c['published_at'],
                'description_html':raw['description_html'],'self_reply_to_status_id':parent['status'] if parent else ''}
            for parent in raw['parent_context']:
                self.items.setdefault(parent['status_id'],{k:parent[k] for k in ['status_id','source_url','published_at','description_html']})
        self.rows=[]
        for b in self.bindings:
            c=b['record']['source_claim'];identity=b['identity']
            matched=module.match_source(self.bindings,item=self.items[c['status_id']],by_status=self.items,
                line=b['record']['raw_literal'],sex=c['sex_context']['value'],logical_date=date(2026,12,4),athletes={})
            self.rows.append({'sex':c['sex_context']['value'],'canonical_athlete_id':identity['canonical_athlete_id'],
                'canonical_name':b['canonical_name'],'identity_match_method':b['method'],'source_url':c['url'],'observed_at':c['published_at'],
                'evidence_text':b['record']['raw_literal'],'source_identity_curation':matched[3]})

    def test_fixed_consumer_seven_claims_and_namespace_limits(self):
        count=module.replay_curations(self.bindings,{'candidates':self.rows},{'items':list(self.items.values())},date(2026,12,4))
        self.assertEqual(count,7)
        row=next(x for x in self.rows if x['canonical_athlete_id']=='3290955')
        self.assertTrue(row['source_identity_curation']['residual_unknowns'])
        self.assertFalse(row['source_identity_curation']['prediction_history_permission'])

    def test_changed_key_same_approved_digest_is_not_authority(self):
        changed=copy.deepcopy(self.rows);changed[0]['canonical_athlete_id']='4506'
        with self.assertRaises(module.SourceCurationError):
            module.replay_curations(self.bindings,{'candidates':changed},{'items':list(self.items.values())},date(2026,12,4))

    def test_generic_method_cannot_hide_a_scoped_source_claim(self):
        changed=copy.deepcopy(self.rows);changed[0]['identity_match_method']='exact_canonical_name_tokens'
        with self.assertRaises(module.SourceCurationError):
            module.replay_curations(self.bindings,{'candidates':changed},{'items':list(self.items.values())},date(2026,12,4))

    def test_rebound_current_source_body_or_parent_rejects(self):
        for field in ['description_html','published_at','self_reply_to_status_id']:
            items=copy.deepcopy(self.items);key=self.bindings[0]['record']['source_claim']['status_id'];items[key][field]+='x'
            with self.subTest(field=field),self.assertRaises(module.SourceCurationError):
                module.replay_curations(self.bindings,{'candidates':self.rows},{'items':list(items.values())},date(2026,12,4))

    def test_strict_candidate_and_feed_shapes_reject_without_attribute_errors(self):
        for candidate in [None,[],{}, {'candidates':None},{'candidates':[None]}]:
            with self.subTest(candidate=candidate),self.assertRaises(module.SourceCurationError):
                module.replay_curations(self.bindings,candidate,{'items':list(self.items.values())},date(2026,12,4))
        for feed in [None,{}, {'items':None},{'items':[None]},{'items':[{}]}]:
            with self.subTest(feed=feed),self.assertRaises(module.SourceCurationError):
                module.replay_curations(self.bindings,{'candidates':self.rows},feed,date(2026,12,4))

    def test_actual_gate_consumed_overlay_rebound_fields_and_reused_output(self):
        import html,json
        from datetime import datetime,timezone
        from test_cross_country_participation_gate import ParticipationGateTests,H
        from pipelines.cross_country_participation_gate import ParticipationGateError
        from pipelines.cross_country_native_reply import _normalise,_roots
        f=ParticipationGateTests();f.setUp()
        try:
            items=copy.deepcopy(self.items)
            for b in self.bindings:
                for parent in b['record']['source_claim']['raw_and_normalized_pointers']['parent_context']:
                    ident=parent['status_id'];root=parent['verified_thread_root_id']
                    if ident!=root:
                        items[ident].setdefault('self_reply_to_status_id',root)
                        items.setdefault(root,{'status_id':root,'source_url':'https://x.com/FantasyXC/status/'+root,
                            'published_at':'2026-12-01T19:00:00Z','description_html':'<p>Trondheim roster</p>'})
            statuses=[]
            for ident,item in items.items():
                body=item['description_html'];parent=item.get('self_reply_to_status_id')
                statuses.append({'type':'status','id':ident,'url':item['source_url'],
                    'author':{'screen_name':'FantasyXC'},
                    'created_timestamp':int(datetime.fromisoformat(item['published_at'].replace('Z','+00:00')).timestamp()),
                    'text':html.unescape(body[3:-4].replace('<br />','\n')),
                    'replying_to':{'screen_name':'FantasyXC','status':parent} if parent else None,
                    'replies':sum(x.get('self_reply_to_status_id')==ident for x in items.values())})
            raw=json.dumps({'code':200,'results':statuses}).encode()
            graph=_normalise(statuses,date(2026,12,4),date(2026,12,4));_roots(graph)
            feedpath=f.roster/'evidence/fantasyxc-feed-items.json';feed=json.loads(feedpath.read_bytes())
            feed['items']=list(graph.values());feed['source']['sha256']=H(raw)
            feed['source']['capture_validation']['source_bytes']=len(raw)
            (f.roster/'evidence/fantasyxc-profile.json').write_bytes(raw);feedpath.write_text(json.dumps(feed))
            f.handoff['inputs']['raw_profile']=H(raw);f.handoff['inputs']['feed_items']=H(feedpath.read_bytes())
            candidates=copy.deepcopy(self.rows)
            for row in candidates:
                row.update(suggested_status='confirmed',race_ids=['*'])
                if row['canonical_athlete_id']=='6795':row['race_ids']=['52098']
                if row['canonical_athlete_id']=='12337':row['race_ids']=['52095','52099']
            path=f.roster/'roster-candidates.json';path.write_text(json.dumps({'resolver_version':'fantasyxc-resolver-v10','candidates':candidates}))
            f.handoff['inputs']['candidates']=H(path.read_bytes())
            entries=[]
            for row in candidates:
                binding=module.check_claim(self.bindings,row);native=binding['identity']
                entries.append({**copy.deepcopy(row),'status':row['suggested_status'],
                    'canonical_nation':binding['canonical_nation'],
                    'fis_competitor_id':native['fis_competitor_id'],'fis_code':native['fis_code'],
                    'prediction_athlete_id':'fis:'+native['fis_competitor_id']})
            def put(rows):
                path=f.roster/'automated-announced-rosters.json';path.write_text(json.dumps({'entries':rows}))
                digest=H(path.read_bytes());f.handoff['inputs']['announced_roster']=digest
                f.report['input_sha256']['automated-announced-rosters.json']=digest;f.save()
            put(entries);result=f.call();self.assertEqual(result['facts']['announced_claims_bound_to_candidates'],7)
            for key,value in [('canonical_athlete_id','4506'),('fis_competitor_id','999999'),
                              ('fis_code','9999999'),('prediction_athlete_id','fis:999999'),
                              ('identity_match_method','exact_canonical_name_tokens'),('race_ids',['99999'])]:
                changed=copy.deepcopy(entries);changed[0][key]=value;put(changed)
                with self.subTest(key=key),self.assertRaises(ParticipationGateError):f.call()
                self.assertTrue(json.loads(f.out.read_bytes())['public_fantasy_blocked'])
            changed=copy.deepcopy(entries);changed[0]['source_identity_curation']['prediction_history_permission']=True;put(changed)
            with self.assertRaises(ParticipationGateError):f.call()
            put(entries[:-1])
            with self.assertRaises(ParticipationGateError):f.call()
            put(entries+[copy.deepcopy(entries[0])])
            with self.assertRaises(ParticipationGateError):f.call()
        finally:f.doCleanups()

    def test_resource_snapshot_digest_rejects_changed_bytes(self):
        original=module.Path.read_bytes
        def changed(path):
            value=original(path)
            return value+b' ' if path.name=='cross_country_source_identity_decisions.json' else value
        with patch.object(module.Path,'read_bytes',changed),self.assertRaises(module.SourceCurationError):module.bindings()


if __name__=='__main__':unittest.main()
