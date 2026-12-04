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

    def test_resource_snapshot_digest_rejects_changed_bytes(self):
        original=module.Path.read_bytes
        def changed(path):
            value=original(path)
            return value+b' ' if path.name=='cross_country_source_identity_decisions.json' else value
        with patch.object(module.Path,'read_bytes',changed),self.assertRaises(module.SourceCurationError):module.bindings()


if __name__=='__main__':unittest.main()
