"""Exact fictional final producer bundle -> no-fit consumer, including rehashes."""
import copy
import contextlib
import csv
import io
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

from pipelines import alpine_stream_authority as s
from pipelines import alpine_archive_authority as a
from pipelines import alpine_feature_state as f

FIXTURE = Path(__file__).parent / 'fixtures/alpine_stream_state'


class StreamConsumerTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(); self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        shutil.copytree(FIXTURE, self.root/'fixture')
        self.fixture = self.root/'fixture'; self.bundle = self.fixture/'bundle'
        self.manifest = self.bundle/'manifest.json'
        self.config = json.loads((self.fixture/'fixture.json').read_text())
        self.histories = {sex:self.fixture/f'{sex}-history.csv' for sex in ('M','L')}
        for p in (patch.object(s,'POLICY_SHA256',self.config['policy_sha256']),
                  patch.object(s,'SCOPE_SHA256',self.config['scope_sha256']),
                  patch.dict(s.HISTORY_SHA256,self.config['history_sha256'])):
            p.start();self.addCleanup(p.stop)

    def rows(self,name):
        m=json.loads(self.manifest.read_text());p=self.bundle/m['files'][name]['path']
        return [json.loads(x) for x in p.read_text().splitlines()] if p.suffix=='.jsonl' else json.loads(p.read_text())

    def save(self,name,value):
        m=json.loads(self.manifest.read_text());p=self.bundle/m['files'][name]['path']
        if p.suffix=='.jsonl':p.write_bytes(b''.join(f.canonical(r)+b'\n' for r in value))
        else:p.write_bytes(f.canonical(value)+b'\n')
        m['files'][name]['sha256']=f.digest(p)
        if p.suffix=='.jsonl':m['files'][name]['rows']=len(value)
        if name=='checkpoint':m['checkpoint_sha256']=f.digest(p)
        self.manifest.write_bytes(f.canonical(m))

    def prepare(self,cutoff='2026-12-01',output='prepared',histories=None):
        return f.prepare(self.manifest,cutoff,self.root/output,f.digest(self.manifest),stream_histories=self.histories if histories is None else histories)

    def assert_reject(self,regex=None):
        with self.assertRaisesRegex((f.FeatureStateError,a.ArchiveAuthorityError,s.StreamAuthorityError),regex or '.'):
            self.prepare()
        self.assertFalse((self.root/'prepared').exists())

    def test_exact_fictional_producer_bytes_and_valid_interoperability(self):
        pins=json.loads((self.fixture/'hashes.json').read_text())
        for name,h in pins.items():self.assertEqual(h,f.digest(self.fixture/name),name)
        self.assertEqual(self.config['manifest_sha256'],f.digest(self.manifest))
        result=self.prepare()
        self.assertEqual(8,result['state_rows'])
        self.assertEqual({'men':17,'ladies':17},result['training_rows'])
        self.assertEqual({'blank':16,'finite':48},result['stream_checkpoint_authority']['cell_counts'])
        self.assertFalse(result['state_coverage']['full_historical_pool_coverage'])
        self.assertEqual(8,result['state_coverage']['canonical_keys'])
        for sex,gender in [('M','men'),('L','ladies')]:
            rows=list(csv.DictReader(io.StringIO((self.root/'prepared'/f'{gender}_chrono.csv').read_text())))
            self.assertEqual(1,sum(r['ID']=='99' for r in rows))
        state=list(csv.DictReader(io.StringIO((self.root/'prepared/inference-state.csv').read_text())))
        self.assertNotIn('99',[r['ID'] for r in state])
        # Same-day transition unavailable: checkpoint strictly before only.
        for cutoff in ('2026-11-20','2026-11-22'):
            before=self.prepare(cutoff,'before-'+cutoff)
            self.assertEqual(8,before['state_rows'])
            self.assertEqual({'men':14,'ladies':17},before['training_rows'])

    def test_metadata_only_constructor_never_validates_or_initializes_state(self):
        m=json.loads(self.manifest.read_text());paths={k:self.bundle/v['path'] for k,v in m['files'].items()}
        with patch.object(s.StreamAuthority,'validate_checkpoint',side_effect=AssertionError('no vectors')), patch.object(f,'prepare',side_effect=AssertionError('no prepare')):
            authority=s.StreamAuthority(paths,self.rows('observations'),self.histories)
        self.assertEqual(8,authority.receipt['identities'])

    def test_all_rehashed_origin_raw_transform_proof_retags_reject(self):
        original=self.rows('stream_checkpoint_metadata')
        mutations=[('origin_tag',s.OBSERVED),('raw_value','1300'),('transform',s.DIRECT),
                   ('transform_applied_once',True),('derived_value_status','transformed_observed_finite'),
                   ('source_column','Downhill_Elo'),('earlier_finite_either_column_count',1),
                   ('accepted_stream_participation_rows',1),('last_accepted_prefix_stream_update',{'csv_line':9}),
                   ('source_cell_evidence_sha256','0'*64),('source_row_sha256','0'*64)]
        for field,value in mutations:
            with self.subTest(field=field):
                v=copy.deepcopy(original);d=next(x for x in v['records'] if x['transform']==s.ROLLOVER)
                c=next(c for c in d['cells'].values() if c['origin_tag']==s.DECLARED);c[field]=value
                self.save('stream_checkpoint_metadata',v);self.assert_reject('descriptor differs')
        self.save('stream_checkpoint_metadata',original)

    def test_provided_state_not_initialized_or_double_transformed(self):
        original=self.rows('checkpoint')
        for field,value in [('ratings',None),('experience',False),('experience',99),('checkpoint_id','0'*64),('source_row_sha256','0'*64),('last_event',{'date':'2026-05-02'})]:
            with self.subTest(field=field):
                rows=copy.deepcopy(original);r=rows[0]
                if field=='ratings':r['ratings']['Elo']=r['ratings']['Elo']*.85+1300*.15
                else:r[field]=value
                r['state_sha256']=f.row_digest(r,'state_sha256');self.save('checkpoint',rows);self.assert_reject()
        self.save('checkpoint',original)

    def test_rehashed_provided_provenance_changes_reject(self):
        original=self.rows('checkpoint')
        for field,value in [('origin_tag',s.OBSERVED),('raw_value','1300'),('transform_applied_once',False),('derived_value_status','transformed_observed_finite'),('last_accepted_prefix_stream_update',{'csv_line':1})]:
            with self.subTest(field=field):
                rows=copy.deepcopy(original);c=next(x for x in rows[0]['stream_cell_provenance'].values() if x['origin_tag']==s.DECLARED);c[field]=value
                rows[0]['state_sha256']=f.row_digest(rows[0],'state_sha256');self.save('checkpoint',rows);self.assert_reject('provenance changed')
        self.save('checkpoint',original)

    def test_stream_authority_files_hash_not_claims(self):
        for name in ['stream_checkpoint_policy','stream_checkpoint_evidence','stream_checkpoint_proposal','checkpoint_scope_policy']:
            m=json.loads(self.manifest.read_text());p=self.bundle/m['files'][name]['path'];raw=p.read_bytes();p.write_bytes(raw+b' ')
            m['files'][name]['sha256']=f.digest(p);self.manifest.write_bytes(f.canonical(m));self.assert_reject('byte binding')
            p.write_bytes(raw);m['files'][name]['sha256']=f.digest(p);self.manifest.write_bytes(f.canonical(m))

    def test_complete_scope_and_unknown_extra_state_fail_closed(self):
        original=self.rows('checkpoint');extra=copy.deepcopy(original[0]);extra['canonical_athlete_id']='99';extra['state_sha256']=f.row_digest(extra,'state_sha256')
        self.save('checkpoint',original+[extra]);self.assert_reject('unapproved|scope|missing checkpoint|outside approved')
        self.save('checkpoint',original[:-1]);self.assert_reject('scope')

    def test_rehashed_coverage_cannot_claim_full_pool_or_subset(self):
        original=self.rows('state_coverage')
        for field,value in [('full_historical_pool_coverage',True),('eligible_rows',7),('canonical_keys',7),('future_uncovered_identity_policy','BASE'),('eligible_field_sha256','0'*64),('covered_keys',[])]:
            with self.subTest(field=field):
                v=copy.deepcopy(original);v[field]=value;self.save('state_coverage',v)
                m=json.loads(self.manifest.read_text());m['state_coverage']=v;self.manifest.write_bytes(f.canonical(m));self.assert_reject('coverage differs')
        self.save('state_coverage',original)

    def test_scope_not_resolved_survivor_subset(self):
        rows=self.rows('observations');rows=[r for r in rows if r['result_status']!='DNF1'];self.save('observations',rows)
        self.assert_reject('absent from eligible field|own field|scope')

    def test_missing_all_tags_files_cannot_downgrade_bound_history(self):
        m=json.loads(self.manifest.read_text())
        for name in s.FILES:m['files'].pop(name)
        m.pop('state_coverage');self.manifest.write_bytes(f.canonical(m))
        rows=self.rows('checkpoint')
        for r in rows:
            for k in s.IMMUTABLE:r.pop(k)
            r['state_sha256']=f.row_digest(r,'state_sha256')
        self.save('checkpoint',rows);self.assert_reject('missing stream/scope')

    def test_rehashed_poststate_origin_and_lineage_reject(self):
        original=self.rows('rating_transitions')
        for field in ['stream_cell_provenance','stream_checkpoint_metadata','last_stream_update_keys']:
            with self.subTest(field=field):
                rows=copy.deepcopy(original);t=rows[0]
                if field=='last_stream_update_keys':t['post_state'][field]['Elo']=None
                else:t['post_state'][field]={}
                t['post_state']['state_sha256']=f.row_digest(t['post_state'],'state_sha256');t['post_state_sha256']=t['post_state']['state_sha256'];t['transition_sha256']=f.row_digest(t,'transition_sha256')
                self.save('rating_transitions',rows);self.assert_reject('provenance changed|lineage changed')
        self.save('rating_transitions',original)

    def test_external_history_is_single_full_consumed_snapshot(self):
        real=s.history_stream
        with patch.object(s,'history_stream',wraps=real) as opened:self.prepare()
        self.assertEqual(2,opened.call_count)
        @contextlib.contextmanager
        def changed(spec,sex,revision):
            raw=Path(spec).read_bytes()
            with io.BytesIO(raw+b'\n') as h:yield h
        with patch.object(s,'history_stream',side_effect=changed):
            with self.assertRaisesRegex(f.FeatureStateError,'consumed history bytes changed'):self.prepare(output='reject')
        self.assertFalse((self.root/'reject').exists())

    def test_external_git_history_exact_consumed_bytes(self):
        repo=self.root/'git';repo.mkdir()
        for sex in ('M','L'):
            p=repo/s.source_path(sex);p.parent.mkdir(parents=True,exist_ok=True);shutil.copyfile(self.histories[sex],p)
        subprocess.run(['git','init','--quiet'],cwd=repo,check=True);subprocess.run(['git','add','.'],cwd=repo,check=True)
        subprocess.run(['git','-c','user.name=Fixture','-c','user.email=fixture@example.invalid','-c','commit.gpgsign=false','commit','--quiet','-m','fixture'],cwd=repo,check=True)
        rev=subprocess.check_output(['git','rev-parse','HEAD'],cwd=repo,text=True).strip()
        # This test checks just FILE/Git transport identity. The fixture's root
        # source revision remains fictional and is not retagged to a new policy.
        for sex in ('M','L'):
            spec={'git_repository':str(repo),'git_revision':rev,'source_path':s.source_path(sex),'sha256':self.config['history_sha256'][sex]}
            with s.history_stream(spec,sex,rev) as h:self.assertEqual(self.histories[sex].read_bytes(),h.read())
            with self.assertRaises(s.StreamAuthorityError):
                with s.history_stream({**spec,'source_path':s.source_path('L' if sex=='M' else 'M')},sex,rev):pass

    def test_compatibility_prefix_unrelated_identity_not_removed(self):
        m=json.loads(self.manifest.read_text());p=self.bundle/m['files']['men_classified_history']['path']
        lines=p.read_bytes().splitlines(keepends=True);rows=list(csv.DictReader(io.StringIO(p.read_text())))
        # Remove original unrelated ID99 records, keep all scoped participants.
        p.write_bytes(lines[0]+b''.join(line for line,row in zip(lines[1:],rows) if row['ID']!='99'))
        m['files']['men_classified_history']['sha256']=f.digest(p);m['files']['men_classified_history']['rows']-=1;self.manifest.write_bytes(f.canonical(m))
        self.assert_reject('prefix changed')

    def test_missing_external_histories_no_fallback(self):
        with patch.dict('os.environ',{},clear=True):
            with self.assertRaisesRegex(f.FeatureStateError,'external pinned'):self.prepare(histories={})
        self.assertFalse((self.root/'prepared').exists())

    def test_production_CLI_has_no_fixture_trust_override(self):
        out=self.root/'CLI-reject'
        result=subprocess.run([sys.executable,str(Path(f.__file__)), '--bundle',str(self.manifest),'--bundle-sha256',f.digest(self.manifest),'--cutoff','2026-12-01','--output',str(out)],capture_output=True,text=True,timeout=20)
        self.assertNotEqual(0,result.returncode)
        self.assertIn('stream policy external byte binding mismatch',result.stderr)
        self.assertFalse(out.exists())

    def test_recovery_binds_stream_helper_and_external_sources(self):
        from tests.test_weekly_recap_recovery import RecoveryTests
        from pipelines import weekly_recap_inputs as material
        case=RecoveryTests();case.setUp()
        try:
            env={'NORDIC_ALPINE_FEATURE_MODE':'state-v1','NORDIC_ALPINE_BUNDLE':str(self.manifest),
                 'NORDIC_ALPINE_BUNDLE_SHA256':f.digest(self.manifest),
                 'NORDIC_ALPINE_STREAM_HISTORIES':json.dumps({k:str(v) for k,v in self.histories.items()})}
            with patch.dict('os.environ',env):
                value=material.bindings(**case.binding_args())
            self.assertIn('pipelines/alpine_stream_authority.py',value['blog_code'])
            receipt=value['data']['alpine/stream-checkpoint-authority']['bindings']
            self.assertEqual(8,receipt['state_coverage']['canonical_keys'])
            for sex in ('M','L'):
                self.assertEqual(self.config['history_sha256'][sex],value['data']['alpine/bundle/stream_history_source_'+sex]['sha256'])
            # MODEL_FILES enforces changed-code rejection on recovery as well;
            # it is not an unbound copied helper in a bundle receipt.
        finally:case.tearDown();case.doCleanups()

    def test_actual_R_selected_field_coverage_no_models(self):
        if not shutil.which('Rscript'):self.skipTest('Rscript required; dedicated CI requires zero skips')
        self.prepare()
        script=self.root/'boundary.R'
        script.write_text(r'''source("content/post/shared/alpine_feature_state.R")
args <- commandArgs(TRUE)
gam <- function(...) stop("FIT_SENTINEL")
predict <- function(...) stop("PREDICT_SENTINEL")
p <- list(mode="state-v1", cutoff_exclusive="2026-12-01", state=alpine_read_csv(file.path(args[1],"inference-state.csv")),
          preparation=jsonlite::fromJSON(file.path(args[1],"receipt.json"),simplifyVector=FALSE))
h <- alpine_read_csv(file.path(args[1],"men_chrono.csv")); before <- serialize(h,NULL)
f <- data.frame(ID=as.character(1:4),prev_points_weighted=1:4,Points=1:4,Place=1:4)
r <- alpine_state_features(f,data.frame(ID=as.character(1:4)),p,"M","2026-12-02","FIS:AL:race:999:final:M",record=FALSE)
stopifnot(identical(before,serialize(h,NULL)),identical(r$features$prev_points_weighted,1:4),!any(c("Points","Place") %in% names(r$features)))
s <- p$state[p$state$Sex=="M",]; stopifnot(identical(r$features$Pelo,s$Elo[match(f$ID,s$ID)]))
e <- tryCatch({alpine_state_features(f,data.frame(ID=c(as.character(1:4),"99")),p,"M","2026-12-02","new",record=FALSE);NULL},error=identity)
stopifnot(inherits(e,"error"),grepl("Missing usable prior state",conditionMessage(e)))
cat("ACTUAL_R_BOUNDARY_PASS_NO_MODELS\n")
''')
        result=subprocess.run(['Rscript',str(script),str(self.root/'prepared')],cwd=Path(__file__).resolve().parents[1],capture_output=True,text=True,timeout=20)
        self.assertEqual(0,result.returncode,result.stderr)
        self.assertIn('ACTUAL_R_BOUNDARY_PASS_NO_MODELS',result.stdout)

    def test_unknown_future_representation_rejects(self):
        rows=self.rows('checkpoint');rows[0]['checkpoint_representation']='unknown';rows[0]['state_sha256']=f.row_digest(rows[0],'state_sha256');self.save('checkpoint',rows);self.assert_reject('unsupported checkpoint representation')


if __name__=='__main__':unittest.main()
