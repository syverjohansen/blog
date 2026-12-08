"""Opt-in tiny fictional actual-engine pairing; never takes real data inputs.

Invoke with a source-only staged Ski899410 runtime/test corpus, not an actual
candidate. All CSVs/policies/roles/bundles below are generated temporary fixtures.
No production source registration or accepted selection is issued.
"""
import argparse,ast,copy,hashlib,json,sys,tempfile
from contextlib import nullcontext
from pathlib import Path
from unittest.mock import patch

RUNTIME='1c5aecd984a8f5f12c3fe593d99ae8c5c9eb15830be95af61924330c3c53c1c5'
FIXTURES={
 'test_alpine_persisted_repair.py':'21da2c4b6832ee06c009a326146f748d1fb6e037730b163d27257abaaad15d40',
 'test_alpine_two_run_results.py':'aa974c6f879b39d819416b8036e288ee7bca289647b4d49163fe188c98f3f560',
 'test_alpine_archive_init.py':'f522751efb55fa3409d7ff52ac8d47911b9ebddebebce5a62584f55d00483c78',
 'test_alpine_stream_checkpoint.py':'b1c86c22b5acd5bc89adb7c6cd5092c69042350e2f74e6be293a24d30116752e',
 'test_alpine_reconciliation_fixture.py':'a272e531c7c3fddf0d219c85ae1d6060fb53187e043dca2c664e2c324698e130',
 'tests/fixtures/131579-participation.html':'ea1068cc1f677ec794035b626fcc05a0afc21f6eef2bdea2e68b519e598b3f0c',
 'tests/fixtures/131582-participation.html':'33c299e18e5dc1657b5cddf3078f8b0e0486b6e795ae8c09f5e5d09ec25ad499',
}

def sha(raw):return hashlib.sha256(raw).hexdigest()
def canonical(value):return json.dumps(value,sort_keys=True,separators=(',',':'),ensure_ascii=False,allow_nan=False).encode()

def authenticate(source):
    engine=source/'alpine_persisted_repair.py'
    assert sha(engine.read_bytes())=='c5592ce94a246af3879630ad88af27f2469add4cba69d62b66d3a3878ca8f79a'
    fn=next(n for n in ast.parse(engine.read_text()).body if isinstance(n,ast.FunctionDef) and n.name=='source_code_sha256')
    names=ast.literal_eval(next(n.value for n in fn.body if isinstance(n,ast.Assign)))
    assert len(names)==16
    assert sha(canonical({name:sha((source/name).read_bytes()) for name in names}))==RUNTIME
    for name,expected in FIXTURES.items():assert sha((source/name).read_bytes())==expected,name


def scope_for(engine,plan,prepared):
    keys=[{'sex':s,'canonical_athlete_id':c} for s,c in sorted(prepared['states'])]
    eligible=sorted(({'event_id':r['event_id'],'sex':r['sex'],'canonical_athlete_id':r['canonical_athlete_id']} for r in prepared['observations'] if r['elo_eligible']),key=lambda r:(r['event_id'],r['sex'],r['canonical_athlete_id']))
    return {'expected':plan['expected'],'registry_sha256':sha(engine.jsonl_bytes(prepared['registry'])),'identity_map_sha256':prepared['identity_map_sha256'],'canonical_keys_sha256':engine.object_hash(keys),'eligible_field_sha256':engine.object_hash(eligible)}


def main():
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--engine-source',required=True,type=Path);p.add_argument('--report',required=True,type=Path);a=p.parse_args()
    authenticate(a.engine_source)
    sys.dont_write_bytecode=True;sys.path[:0]=[str(a.engine_source),str(Path(__file__).resolve().parents[1])]
    import alpine_persisted_repair as engine
    from alpine_repair_common import RepairError
    from test_alpine_persisted_repair import dump,pin
    from test_alpine_stream_checkpoint import stream_fixture
    from test_alpine_archive_init import attached_archive_fixture
    from test_alpine_reconciliation_fixture import fixture,trusted_fixture
    from pipelines import alpine_nine_qualified as nine,alpine_qualified_display as display
    assert engine.source_code_sha256()==RUNTIME and display.REGISTERED_ENGINES=={}
    report={'kind':'tiny_fictional_actual_engine_only','source_runtime':RUNTIME,'actual_nine_inputs_consumed':False,'production_registration':False,'selection_issued':False,'cases':[]}
    for kind in ('mixed_blank_stream','R_S_C_T_reconciliation','archive_R1_prior'):
        with tempfile.TemporaryDirectory(prefix='alpine-nine-source-test-') as directory:
            temp=Path(directory)
            if kind=='mixed_blank_stream':plan,path,out,*_=stream_fixture(temp);trust=nullcontext()
            elif kind=='archive_R1_prior':plan,path,out=attached_archive_fixture(temp);trust=nullcontext()
            else:
                f=fixture(temp/'fictional-corpus');plan,path,out=f['plan'],f['path'],f['out'];trust=trusted_fixture(f)
            if kind=='archive_R1_prior':
                # The inherited tiny biography fixture has UTF-8 names without
                # an encoding declaration. Make ONLY generated fixture bytes
                # unambiguous and re-pin its whole fictional evidence chain.
                # No production parser/authority guard is patched or relaxed.
                import gzip
                spec=plan['archive_initialization'];profiles=engine.parse_json(Path(spec['profiles']['path']).read_bytes())
                evidence=engine.parse_json(Path(spec['evidence']['path']).read_bytes())
                for profile in profiles:
                    body_path=Path(spec['profiles']['path']).parent/profile['body_file']
                    body=b'<meta charset="utf-8">'+gzip.decompress(body_path.read_bytes())
                    packed=gzip.compress(body,mtime=0);body_path.write_bytes(packed);profile.update(sha256=sha(body),compressed_sha256=sha(packed))
                    record=next(r for r in evidence['records'] if r['source_identity_key'].endswith(':'+profile['fis_competitor_id']))
                    record['official_biography']['sha256']=sha(body)
                spec['profiles']=dump(Path(spec['profiles']['path']),profiles)
                spec['evidence']=dump(Path(spec['evidence']['path']),evidence)
                proposals=engine.parse_json(Path(spec['proposals']['path']).read_bytes());proposals['evidence_sha256']=spec['evidence']['sha256'];spec['proposals']=dump(Path(spec['proposals']['path']),proposals)
                policy=engine.parse_json(Path(spec['policy']['path']).read_bytes());policy['proposal_sha256']=spec['proposals']['sha256'];spec['policy']=dump(Path(spec['policy']['path']),policy)
                manifest=engine.parse_json(Path(spec['evidence_manifest']['path']).read_bytes())
                for key in ('proposals','evidence'):manifest[Path(spec[key]['path']).name]=spec[key]['sha256']
                spec['evidence_manifest']=dump(Path(spec['evidence_manifest']['path']),manifest)
                dump(path,plan)
            with trust:
                # Original, independent fictional plan source is retained before
                # output generation, not reconstructed from saved bundle bytes.
                reference=pin(path)
                original=engine.prepare_inputs(plan,path.parent,initialize_archive_states=True,initialize_stream_states=True)
                scope=scope_for(engine,plan,original)
                release=dump(temp/'fictional-release.json',{'phase':'isolated_rating_candidate','plan_sha256':reference['sha256'],'source_code_sha256':RUNTIME,'execution_released':True})
                response=engine.write_candidate(path,reference['sha256'],out,release_receipt=Path(release['path']),expected_release_sha256=release['sha256'])
                root=Path(response['bundle']);manifest_sha=response['manifest_sha256']
                selection=temp/'fictional-selection';selection.write_bytes(b'FICTIONAL SCOPED SELECTION '+manifest_sha.encode());selection_sha=sha(selection.read_bytes())
                def selection_gate(bundle,manifest,ref,raw,expected):
                    return ref==reference and raw==selection.read_bytes() and expected==selection_sha and sha((bundle/'manifest.json').read_bytes())==manifest_sha
                # Scope substitution and trusted role constants are scoped test
                # mocks for tiny fictional fields only; real-nine limits remain
                # unchanged in source, and no real receipt is registered.
                with patch.object(nine,'SUPPORTED',scope):boundary=nine.supported_boundary(engine,original_plan=reference,validate_selection=selection_gate)
                with patch.dict(display.REGISTERED_ENGINES,{'FICTIONAL_ONLY':boundary},clear=True):
                    result=nine.load_supported_nine(root,manifest_sha,engine_id='FICTIONAL_ONLY',activation_receipt=selection,expected_activation_sha256=selection_sha)
                assert display.REGISTERED_ENGINES=={} and result['cohort_authority_sha256'] is None
                assert result['source_bundle_schema']==nine.LEGACY_SCHEMA and result['original_input_plan_sha256']==reference['sha256']
                assert sum(len(e['rows']) for e in result['events'])==plan['expected']['rating_eligible']
                assert sum(len(r['official_results']) for r in result['athletes'])==plan['expected']['classified_performance']
                manifest=engine.parse_json((root/'manifest.json').read_bytes())
                saved={str(p.relative_to(root)):p.read_bytes() for p in root.iterdir() if p.is_file()}
                def restore():
                    for name,raw in saved.items():(root/name).write_bytes(raw)
                def seal(changed):
                    # Preserve actual consumed-file/attempt consistency so an
                    # independently rehashed corruption cannot hide at an outer
                    # digest mismatch. No candidate math is rerun.
                    for name,ref in changed['files'].items():
                        if name=='attempt':continue
                        ref['sha256']=sha((root/ref['path']).read_bytes())
                    ar=changed['files']['attempt'];attempt=engine.parse_json((root/ar['path']).read_bytes());attempt['outputs_sha256']={name:r['sha256'] for name,r in changed['files'].items() if name!='attempt'}
                    body=engine.canonical_bytes(attempt)+b'\n';(root/ar['path']).write_bytes(body);ar['sha256']=sha(body)
                    body=engine.canonical_bytes(changed)+b'\n';(root/'manifest.json').write_bytes(body);return sha(body)
                negatives={}
                for field in ('Points','Birthday'):
                    restore();changed=copy.deepcopy(manifest);ref=changed['files']['classified_performance'];file=root/ref['path'];rows=[engine.parse_json(line) for line in file.read_bytes().splitlines()]
                    target=rows[0];target['legacy_row'][field]='999' if field=='Points' else '1999-09-09'
                    file.write_bytes(engine.jsonl_bytes(rows))
                    sex=target['sex'];csvref=changed['files']['men_classified_history' if sex=='M' else 'ladies_classified_history'];csvfile=root/csvref['path']
                    import csv,io
                    parsed=list(csv.DictReader(io.StringIO(csvfile.read_bytes().decode())))
                    columns=list(parsed[0]);match=[r for r in parsed if r['ID']==target['canonical_athlete_id'] and r['Date']==target['date']]
                    assert len(match)==1;match[0][field]=target['legacy_row'][field]
                    output=io.StringIO(newline='');writer=csv.DictWriter(output,fieldnames=columns,lineterminator='\r\n');writer.writeheader();writer.writerows(parsed);csvfile.write_bytes(output.getvalue().encode())
                    changed_sha=seal(changed)
                    try:boundary.validate_bundle(root,changed_sha,cohort_inputs=reference)
                    except (ValueError,RepairError) as error:negatives[field]=str(error)
                    else:raise AssertionError('Rehashed original '+field+' accepted')
                restore()
                # Coherently rehashed compatibility prefix with unchanged original
                # external input: the new original-prefix binding must reject.
                changed=copy.deepcopy(manifest);ref=changed['files']['men_classified_history'];file=root/ref['path']
                import csv,io
                parsed=list(csv.DictReader(io.StringIO(file.read_bytes().decode())));columns=list(parsed[0]);prefix=next(r for r in parsed if int(r['Season'])<2027);prefix['Birthday']='1999-09-09'
                output=io.StringIO(newline='');writer=csv.DictWriter(output,fieldnames=columns,lineterminator='\r\n');writer.writeheader();writer.writerows(parsed);file.write_bytes(output.getvalue().encode());ref['sha256']=sha(file.read_bytes())
                forged=engine.history_input({'path':ref['path'],'sha256':ref['sha256']},root,'M',retain_prefix=False,season=2027);changed['prefix_bytes_sha256']['M']=forged['prefix_sha256'];changed_sha=seal(changed)
                try:boundary.validate_bundle(root,changed_sha,cohort_inputs=reference)
                except (ValueError,RepairError) as error:negatives['original_prefix']=str(error)
                else:raise AssertionError('Rehashed original prefix accepted')
                restore()
                # Rehash K, all transition K references/stamps and classified
                # transition links, leaving source prefix/suffix unchanged.
                changed=copy.deepcopy(manifest);ref=changed['files']['K_receipt'];file=root/ref['path'];k=engine.parse_json(file.read_bytes());factor=k['by_sex']['L']['factors']['Elo'];k['by_sex']['L']['factors']['Elo']=factor+.1 if factor<4.9 else factor-.1
                file.write_bytes(engine.canonical_bytes(k)+b'\n');new_k_sha=sha(file.read_bytes());changed['K_receipt_sha256']=new_k_sha
                tr=changed['files']['rating_transitions'];tfile=root/tr['path'];transitions=[engine.parse_json(line) for line in tfile.read_bytes().splitlines()];links={}
                for i,t in enumerate(transitions):
                    before=t['transition_sha256'];t['K_receipt_sha256']=new_k_sha
                    if t['sex']=='L':t['K_by_active_stream']['Elo']=k['by_sex']['L']['factors']['Elo']
                    transitions[i]=engine.stamped({key:value for key,value in t.items() if key!='transition_sha256'},'transition_sha256');links[before]=transitions[i]['transition_sha256']
                tfile.write_bytes(engine.jsonl_bytes(transitions));pr=changed['files']['classified_performance'];pfile=root/pr['path'];performances=[engine.parse_json(line) for line in pfile.read_bytes().splitlines()]
                for performance in performances:performance['rating_transition_sha256']=links[performance['rating_transition_sha256']]
                pfile.write_bytes(engine.jsonl_bytes(performances));changed_sha=seal(changed)
                try:boundary.validate_bundle(root,changed_sha,cohort_inputs=reference)
                except (ValueError,RepairError) as error:negatives['independent_K']=str(error)
                else:raise AssertionError('Rehashed K accepted')
                restore()
                changed=copy.deepcopy(manifest);ref=changed['files']['checkpoint'];file=root/ref['path'];cp=[engine.parse_json(line) for line in file.read_bytes().splitlines()];cp[0]['ratings']['Elo']+=1;cp[0]=engine.stamped({k:v for k,v in cp[0].items() if k!='state_sha256'},'state_sha256');file.write_bytes(engine.jsonl_bytes(cp));changed['checkpoint_sha256']=sha(file.read_bytes());changed_sha=seal(changed)
                try:boundary.validate_bundle(root,changed_sha,cohort_inputs=reference)
                except (ValueError,RepairError) as error:negatives['checkpoint']=str(error)
                else:raise AssertionError('Rehashed checkpoint accepted')
                restore()
                raw_path=Path(plan['events'][0]['official_body']['path']);original_raw=raw_path.read_bytes();raw_path.write_bytes(original_raw+b' ')
                try:boundary.validate_bundle(root,manifest_sha,cohort_inputs=reference)
                except (ValueError,RepairError) as error:negatives['whole_original_source']=type(error).__name__
                else:raise AssertionError('Changed original source accepted')
                finally:raw_path.write_bytes(original_raw)
                # Change a saved final state and rehash all envelopes. The
                # existing saved-validator endpoint chain must still reject.
                changed=copy.deepcopy(manifest);ref=changed['files']['latest_rating_state'];file=root/ref['path'];rows=[engine.parse_json(line) for line in file.read_bytes().splitlines()];rows[0]['ratings']['Elo']+=1;rows[0]=engine.stamped({k:v for k,v in rows[0].items() if k!='state_sha256'},'state_sha256');file.write_bytes(engine.jsonl_bytes(rows));changed_sha=seal(changed)
                try:boundary.validate_bundle(root,changed_sha,cohort_inputs=reference)
                except (ValueError,RepairError) as error:negatives['current_state']=str(error)
                else:raise AssertionError('Rehashed endpoint accepted')
                restore()
                report['cases'].append({'profile':kind,'counts':plan['expected'],'positive':'actual_original_prepare_saved_validate_selection_seam_projection_PASS','negatives':negatives,'actual_production_scope_substitution':False,'fixture_scope_mocked':True})
    assert display.REGISTERED_ENGINES=={}
    a.report.write_text(json.dumps(report,indent=2)+'\n');print(json.dumps(report,indent=2))

if __name__=='__main__':main()
