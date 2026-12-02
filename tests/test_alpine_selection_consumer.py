"""fa19 independent consumer tests. All history/state inputs are fictional."""
import copy,csv,io,json,shutil,subprocess,sys,tempfile,unittest
from pathlib import Path
from unittest.mock import patch
from pipelines import alpine_feature_state as f,alpine_stream_authority as s,alpine_selection_authority as q,alpine_archive_authority as a
FIXTURE=Path(__file__).parent/'fixtures/alpine_selection_state'


class SelectionConsumerTests(unittest.TestCase):
    def setUp(self):
        self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup);self.root=Path(self.tmp.name)
        shutil.copytree(FIXTURE,self.root/'fixture');self.fixture=self.root/'fixture';self.bundle=self.fixture/'bundle'
        for p in self.bundle.rglob('*'):p.chmod(0o700 if p.is_dir() else 0o600)
        self.manifest=self.bundle/'manifest.json';self.cfg=json.loads((self.fixture/'fixture.json').read_text())
        self.histories={sex:self.fixture/f'{sex}-history.csv' for sex in ('M','L')}
        for p in (patch.object(q,'AUTHORITY_SHA256',self.cfg['selection_policy_sha256']),patch.object(s,'POLICY_SHA256',self.cfg['stream_policy_sha256']),patch.object(s,'SELECTION_REQUIRED_POLICIES',frozenset({self.cfg['stream_policy_sha256']})),patch.object(s,'SCOPE_SHA256',self.cfg['scope_policy_sha256']),patch.dict(s.HISTORY_SHA256,self.cfg['history_sha256'])):
            p.start();self.addCleanup(p.stop)

    def paths(self):return {k:self.bundle/v['path'] for k,v in json.loads(self.manifest.read_text())['files'].items()}
    def data(self,name):return json.loads(self.paths()[name].read_text())
    def save(self,name,value):
        p=self.paths()[name];p.write_bytes(f.canonical(value)+b'\n');m=json.loads(self.manifest.read_text());m['files'][name]['sha256']=f.digest(p);self.manifest.write_bytes(f.canonical(m))
    def prepare(self,cutoff='2026-11-23',output='prepared'):
        return f.prepare(self.manifest,cutoff,self.root/output,f.digest(self.manifest),stream_histories=self.histories)
    def reject(self,regex='selection|byte binding'):
        with self.assertRaisesRegex((f.FeatureStateError,q.SelectionAuthorityError,a.ArchiveAuthorityError),regex):self.prepare()
        self.assertFalse((self.root/'prepared').exists())
    def observer(self):
        return q.SelectionAuthority(self.paths(),self.data('stream_checkpoint_policy'),'fictional',s.STREAMS,s.source_record,s.integer,s.source_path,self.cfg['history_sha256'],json.loads(self.manifest.read_text())['files']['checkpoint_selection_proof']['sha256'])
    def input_records(self):
        rows=[]
        for sex in ('M','L'):
            pending=[]
            with self.histories[sex].open('rb') as h:
                def lines():
                    for b in h:pending.append(b);yield b.decode('utf-8-sig')
                reader=csv.DictReader(lines());reader.fieldnames;pending.clear()
                while True:
                    line=reader.line_num+1
                    try:r=next(reader)
                    except StopIteration:break
                    raw=b''.join(pending);pending.clear()
                    if int(r['Season'])<2027:rows.append((sex,r,line,raw))
        return rows
    def feed(self,rows=None):
        observer=self.observer()
        for sex,row,line,raw in (rows if rows is not None else self.input_records()):observer.observe(sex,row,line,raw)
        return observer.finish()

    def test_exact_retained_new171_fixture_bytes_and_full_prepare(self):
        for n,h in json.loads((self.fixture/'hashes.json').read_text()).items():self.assertEqual(h,f.digest(self.fixture/n),n)
        self.assertEqual(self.cfg['manifest_sha256'],f.digest(self.manifest))
        result=self.prepare();guard=result['stream_checkpoint_authority']['selection_authority']
        self.assertTrue(guard['semantic_validation']);self.assertEqual((27,1,8,64,3),tuple(guard[k] for k in ('scoped_prefix_rows','tie_groups','selected_keys','stream_references','first_last_mismatches')))
        self.assertEqual({'men':17,'ladies':18},result['training_rows'])
        self.assertEqual(8,result['state_rows'])

    def test_proof_snapshot_hashes_exact_bytes_it_parses(self):
        path=self.paths()['checkpoint_selection_proof'];original=Path.read_bytes
        def replacing(p):
            data=original(p)
            return data+b' ' if p==path else data
        with patch.object(Path,'read_bytes',replacing):
            with self.assertRaisesRegex(q.SelectionAuthorityError,'proof consumed-byte binding'):self.observer()

    def test_external_manifest_pin_binds_the_single_parsed_snapshot(self):
        pin=f.digest(self.manifest);original=Path.read_bytes;reads=[]
        def reading(p):
            if p==self.manifest:reads.append(1)
            return original(p)
        with patch.object(Path,'read_bytes',reading):
            f.prepare(self.manifest,'2026-11-23',self.root/'once',pin,stream_histories=self.histories)
        self.assertEqual(1,len(reads))
        def changing(p):return original(p)+b' ' if p==self.manifest else original(p)
        with patch.object(Path,'read_bytes',changing):
            with self.assertRaisesRegex(f.FeatureStateError,'unbound/reused bundle manifest'):
                f.prepare(self.manifest,'2026-11-23',self.root/'changed',pin,stream_histories=self.histories)
        self.assertFalse((self.root/'changed').exists())

    def test_literal_physical_last_and_encounter_order_independence(self):
        rows=self.input_records();control=self.feed(rows)
        for order in (list(reversed(rows)),rows[::2]+rows[1::2]):
            self.assertEqual(control['proof_sha256'],self.feed(order)['proof_sha256'])
        proof=self.data('checkpoint_selection_proof');one=next(r for r in proof['records'] if (r['sex'],r['canonical_athlete_id'])==('L','1'))
        self.assertEqual(12,one['stream_references']['Slalom_Elo']['csv_line'])
        self.assertEqual('Invented B',one['stream_references']['Slalom_Elo']['event'])
        self.assertEqual(16,one['selected_source']['csv_line'])

    def test_rehashed_saved_proof_values_rows_types_and_order_reject(self):
        original=self.data('checkpoint_selection_proof')
        variants=[]
        for k,v in [('authority_sha256','0'*64),('scoped_prefix_rows',26),('tie_groups',0),('tie_groups',True),('schema_id','unknown')]:
            x=copy.deepcopy(original);x[k]=v;variants.append(x)
        x=copy.deepcopy(original);x['records'][0]['selected_source']['csv_line']+=1;variants.append(x)
        x=copy.deepcopy(original);x['records'][0]['selected_raw_record_sha256']='0'*64;variants.append(x)
        x=copy.deepcopy(original);x['records'][0]['stream_references']['Elo']=None;variants.append(x)
        x=copy.deepcopy(original);x['records']=x['records'][1:];variants.append(x)
        x=copy.deepcopy(original);x['records']=x['records']+x['records'][:1];variants.append(x)
        x=copy.deepcopy(original);x['records'].reverse();variants.append(x)
        for i,x in enumerate(variants):
            with self.subTest(i=i):self.save('checkpoint_selection_proof',x);self.reject('saved selection proof differs')
        self.save('checkpoint_selection_proof',original)

    def test_all_authority_and_dependency_rehashes_fail_external_pins(self):
        for key in ['checkpoint_selection_policy',*('checkpoint_selection_'+n for n in q.DEPENDENCIES)]:
            with self.subTest(key=key):
                path=self.paths()[key];raw=path.read_bytes();path.write_bytes(raw+b' ');m=json.loads(self.manifest.read_text());m['files'][key]['sha256']=f.digest(path);self.manifest.write_bytes(f.canonical(m));self.reject('byte binding')
                path.write_bytes(raw);m['files'][key]['sha256']=f.digest(path);self.manifest.write_bytes(f.canonical(m))

    def test_missing_selection_member_fails_before_output(self):
        original=json.loads(self.manifest.read_text())
        for key in q.FILES:
            with self.subTest(key=key):
                m=copy.deepcopy(original);m['files'].pop(key);self.manifest.write_bytes(f.canonical(m));self.reject('missing fa19')
        self.manifest.write_bytes(f.canonical(original))

    def test_stripping_all_selector_files_cannot_downgrade_required_scope(self):
        m=json.loads(self.manifest.read_text())
        for key in q.FILES:m['files'].pop(key)
        self.manifest.write_bytes(f.canonical(m));self.reject('requires fa19')

    def test_unknown_earlier_duplicate_even_if_superseded_rejects(self):
        rows=self.input_records();source=next(r for r in rows if r[0]=='M' and r[1]['ID']=='1' and r[1]['Race']=='1')
        extra=copy.deepcopy(source);extra=(extra[0],extra[1],999,extra[3])
        # Keep the registered row count by replacing another earlier row; this
        # isolates unknown-group enforcement from EOF/count mismatch.
        rows=[r for r in rows if not(r[0]=='M' and r[1]['ID']=='1' and r[1]['Race']=='2')]+[extra]
        with self.assertRaisesRegex(q.SelectionAuthorityError,'unlisted earlier tie'):self.feed(rows)

    def test_final_duplicate_identical_or_conflicting_rejects(self):
        base=self.input_records();source=next(r for r in base if r[0]=='M' and r[1]['ID']=='1' and r[1]['Event']=='Offseason')
        for conflict in (False,True):
            rows=[r for r in base if not(r[0]=='M' and r[1]['ID']=='1' and r[1]['Race']=='1')];r=copy.deepcopy(source[1])
            if conflict:r['Pelo']='1200'
            rows.append(('M',r,998,source[3]))
            with self.assertRaisesRegex(q.SelectionAuthorityError,'final multiplicity'):self.feed(rows)

    def test_substantive_approved_pair_changes_reject(self):
        for column,value in [('Place','2'),('Nation','OTHER'),('Pelo','1500'),('Skier','Changed')]:
            with self.subTest(column=column):
                rows=copy.deepcopy(self.input_records());item=next(r for r in rows if r[0]=='L' and r[2]==11);item[1][column]=value
                with self.assertRaisesRegex(q.SelectionAuthorityError,'substantive non-Event'):self.feed(rows)

    def test_source_line_raw_hash_event_label_or_member_omission_reject(self):
        for mutation in ('line','raw','event','omit'):
            with self.subTest(mutation=mutation):
                rows=copy.deepcopy(self.input_records());index=next(i for i,r in enumerate(rows) if r[0]=='L' and r[2]==11);sex,row,line,raw=rows[index]
                if mutation=='line':line=990
                elif mutation=='raw':raw=raw+b' '
                elif mutation=='event':row['Event']='Different spelling'
                elif mutation=='omit':rows.pop(index)
                if mutation!='omit':rows[index]=(sex,row,line,raw)
                with self.assertRaises(q.SelectionAuthorityError):self.feed(rows)

    def test_duplicate_physical_line_and_wrong_sex_cutoff_reject(self):
        rows=self.input_records();sample=next(r for r in rows if r[0]=='L' and r[1]['ID']=='1')
        observer=self.observer();observer.observe(*sample)
        with self.assertRaisesRegex(q.SelectionAuthorityError,'line invalid/duplicate'):observer.observe(*sample)
        for field,value in [('Sex','M'),('Season','2027'),('Date','2026-1-03')]:
            r=copy.deepcopy(sample[1]);r[field]=value
            with self.assertRaises((q.SelectionAuthorityError,ValueError)):self.observer().observe('L',r,sample[2],sample[3])

    def test_authorized_group_missing_fails_even_with_same_total_rows(self):
        rows=self.input_records();rows=[r for r in rows if not(r[0]=='L' and r[2]==11)];source=next(r for r in rows if r[0]=='M' and r[1]['ID']=='1' and r[1]['Race']=='1');r=copy.deepcopy(source[1]);r['Date']='2025-12-30';rows.append(('M',r,997,source[3]))
        with self.assertRaisesRegex(q.SelectionAuthorityError,'missing authorized earlier'):self.feed(rows)

    def test_same_day_and_adjacent_cutoffs_preserve_labels(self):
        for cutoff,counts in [('2026-11-14',{'men':14,'ladies':15}),('2026-11-15',{'men':14,'ladies':18}),('2026-11-22',{'men':14,'ladies':18})]:
            r=self.prepare(cutoff,cutoff);self.assertEqual(counts,r['training_rows'])
            with Path(r['files']['inference-state.csv']['path']).open() as h:states=list(csv.DictReader(h))
            self.assertTrue(all(s['state_date']<cutoff for s in states))

    def test_recovery_binds_semantic_receipt_and_new_helper(self):
        from tests.test_weekly_recap_recovery import RecoveryTests
        from pipelines import weekly_recap_inputs as material
        case=RecoveryTests();case.setUp()
        try:
            env={'NORDIC_ALPINE_FEATURE_MODE':'state-v1','NORDIC_ALPINE_BUNDLE':str(self.manifest),'NORDIC_ALPINE_BUNDLE_SHA256':f.digest(self.manifest),'NORDIC_ALPINE_STREAM_HISTORIES':json.dumps({k:str(v) for k,v in self.histories.items()})}
            with patch.dict('os.environ',env):result=material.bindings(**case.binding_args())
            self.assertIn('pipelines/alpine_selection_authority.py',result['blog_code'])
            receipt=result['data']['alpine/stream-checkpoint-authority']['bindings']['selection_authority'];self.assertTrue(receipt['semantic_validation'])
            self.assertIn('alpine/bundle/checkpoint_selection_proof',result['data'])
        finally:case.tearDown();case.doCleanups()

    def test_actual_R_selected_field_boundary_from_new_selection_fixture(self):
        from tests.test_alpine_stream_consumer import StreamConsumerTests
        case=StreamConsumerTests();case.setUp()
        try:
            shutil.rmtree(case.bundle);shutil.copytree(self.bundle,case.bundle)
            case.histories=self.histories
            with patch.object(s,'POLICY_SHA256',self.cfg['stream_policy_sha256']),patch.object(s,'SCOPE_SHA256',self.cfg['scope_policy_sha256']),patch.dict(s.HISTORY_SHA256,self.cfg['history_sha256']):
                case.test_actual_R_selected_field_coverage_no_models()
        finally:case.tearDown();case.doCleanups()

    def test_production_CLI_has_no_fictional_authority_override(self):
        out=self.root/'cli-reject';r=subprocess.run([sys.executable,str(Path(f.__file__)),'--bundle',str(self.manifest),'--bundle-sha256',f.digest(self.manifest),'--cutoff','2026-11-23','--output',str(out)],capture_output=True,text=True,timeout=20)
        self.assertNotEqual(0,r.returncode);self.assertFalse(out.exists());self.assertIn('external byte binding mismatch',r.stderr)


if __name__=='__main__':unittest.main()
