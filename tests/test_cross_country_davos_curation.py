import copy
from datetime import date
import unittest

from pipelines.cross_country_source_identity_curation import bindings, match_source, validate_overlay, SourceCurationError

class DavosCurationTests(unittest.TestCase):
    def setUp(self):
        self.rows=bindings(date(2026,12,12))
    def source(self,binding):
        c=binding['record']['source_claim'];p=c['raw_and_normalized_pointers']
        item={'status_id':c['status_id'],'source_url':c['url'],'published_at':c['published_at'],
              'description_html':p['description_html'],'self_reply_to_status_id':p['raw_parent_replying_to']['status'] if p['raw_parent_replying_to'] else ''}
        return item,{item['status_id']:item,**{x['status_id']:x for x in p['parent_context']}}
    def candidate(self,b):
        item,allitems=self.source(b);sex,identity,method,proof=match_source(self.rows,item=item,by_status=allitems,line=b['record']['raw_literal'],sex=b['identity']['sex'],logical_date=date(2026,12,12),athletes={})
        return {'candidate_id':b['record']['case_id'],'sex':sex,'canonical_athlete_id':identity['athlete_id'],'canonical_name':identity['name'],'source_url':item['source_url'],'observed_at':item['published_at'],'identity_match_method':method,'suggested_status':'confirmed','race_ids':['*'],'confidence':'high','evidence_text':b['record']['raw_literal'],'source_identity_curation':proof}
    def test_exact_7_native_keys_and_no_new_global_authority(self):
        expected={('M','3290955','265468','3290955'),('M','13188','240750','3484079'),('M','-110925','262949','3484643'),('L','571','167480','3486010'),('L','-205937','266129','3487806'),('L','-205064','261853','3487665'),('L','6555','224783','3487048')}
        self.assertEqual({(b['identity']['sex'],b['identity']['canonical_athlete_id'],b['identity']['fis_competitor_id'],b['identity']['fis_code']) for b in self.rows},expected)
        for b in self.rows:
            c=self.candidate(b);self.assertEqual(c['source_identity_curation']['authority_kind'],'root_source_corrob');self.assertFalse(c['source_identity_curation']['historical_merge']);self.assertFalse(c['source_identity_curation']['prediction_history_permission'])
    def test_source_text_time_and_parent_substitution_reject(self):
        b=self.rows[0];item,by=self.source(b)
        for key,value in [('description_html','changed'),('published_at','2026-12-09T00:00:00Z'),('self_reply_to_status_id','123')]:
            bad={**item,key:value}
            with self.assertRaises(SourceCurationError):match_source(self.rows,item=bad,by_status=by,line=b['record']['raw_literal'],sex=b['identity']['sex'],logical_date=date(2026,12,12),athletes={})
    def test_wrong_sex_and_wrong_date_never_broaden_scope(self):
        b=self.rows[0];item,by=self.source(b)
        self.assertIsNone(match_source(self.rows,item=item,by_status=by,line=b['record']['raw_literal'],sex=None,logical_date=date(2026,12,4),athletes={}))
        with self.assertRaises(SourceCurationError):match_source(self.rows,item=item,by_status=by,line=b['record']['raw_literal'],sex='L',logical_date=date(2026,12,12),athletes={})
    def test_accepted_metadata_is_preserved_and_conflict_rejects(self):
        b=next(x for x in self.rows if x['identity']['canonical_athlete_id']=='571');c=self.candidate(b);self.assertEqual(c['canonical_name'],'Natalia Nepryaeva')
        item,by=self.source(b)
        with self.assertRaises(SourceCurationError):match_source(self.rows,item=item,by_status=by,line=b['record']['raw_literal'],sex='L',logical_date=date(2026,12,12),athletes={('L','571'):{'athlete_id':'571','name':'Natalia Terenteva','nation':'Russia'}})
    def test_three_known_no_history_are_partitioned_only_with_independent_absence(self):
        known=[b for b in self.rows if b['prediction_disposition']=='known_identity_no_accepted_prediction_history'];self.assertEqual(len(known),3)
        for b in known:
            c=self.candidate(b);u={**c,'kind':'candidate_not_automatically_eligible','reason':'resolved source identity lacks supplied prediction chronology or validated ledger route'};cs={'candidates':[c],'review_exceptions':[]};a={'entries':[],'unresolved':[u]}
            self.assertEqual(validate_overlay(self.rows,cs,a,eligible_keys=frozenset()),0)
            with self.assertRaises(SourceCurationError):validate_overlay(self.rows,cs,a,eligible_keys={(c['sex'],c['canonical_athlete_id'])})
            forged=copy.deepcopy(c);forged['source_identity_curation']['identity']['fis_code']='fake'
            with self.assertRaises(SourceCurationError):validate_overlay(self.rows,{'candidates':[forged]},{'entries':[],'unresolved':[{**u,'source_identity_curation':forged['source_identity_curation']}]},eligible_keys=frozenset())
    def test_eligible_curation_cannot_be_omitted_even_with_empty_membership_claim(self):
        b=next(x for x in self.rows if x['identity']['canonical_athlete_id']=='3290955');c=self.candidate(b);u={**c,'kind':'candidate_not_automatically_eligible','reason':'candidate is not present in accepted prediction history'}
        with self.assertRaises(SourceCurationError):validate_overlay(self.rows,{'candidates':[c]},{'entries':[],'unresolved':[u]},eligible_keys=frozenset())
    def test_old_matli_scope_and_id_remain_unchanged(self):
        old=[b for b in bindings() if b['record']['raw_literal']=='Gabriele Matli'];self.assertTrue(old);self.assertEqual([(b['identity']['canonical_athlete_id'],b['method'],b['record']['source_claim']['status_id']) for b in old],[('3290955','bounded_contextual_internal_roster_identity_v1','2128051224603717768')]);self.assertEqual(len(bindings(date(2026,12,13))),0)

if __name__=='__main__':unittest.main()
