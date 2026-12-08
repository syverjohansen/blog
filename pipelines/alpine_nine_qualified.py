"""Exact-nine legacy-v1 qualified display bridge. No registration or publication.

Source compatibility is not authority: the existing engine registry stays empty.
The independent original plan is captured by a reviewed source registration, not
selected from bundle members or a caller-supplied self-approval document.
"""
from copy import deepcopy
from dataclasses import dataclass
import hashlib
from pathlib import Path

from pipelines import alpine_qualified_display as display

ENGINE_RUNTIME = '1c5aecd984a8f5f12c3fe593d99ae8c5c9eb15830be95af61924330c3c53c1c5'
DISPLAY_FILE = 'ec475179c08b26053f02a0e41bcc877f37245ebdd856e2ee4c256dd160974bcd'
ENGINE_FILE = 'c5592ce94a246af3879630ad88af27f2469add4cba69d62b66d3a3878ca8f79a'
LEGACY_SCHEMA = 'nordicnumbers.alpine-repair-bundle/v1'
# Compatibility limits only, never an approval or issued plan/selection receipt.
SUPPORTED = {
    'expected': {'events':9,'observations':629,'rating_eligible':626,'classified_performance':237},
    'registry_sha256':'7a454858e0924923f8bc8e9fc42071cf992e2dd9936c6d6a635432eec2ed83e6',
    'identity_map_sha256':'ad7b419430d740a44a2f7e606f223cdd9e9bce44c289125c8309df19e0868ab5',
    'canonical_keys_sha256':'6a9039bdd8f33f35cc435d2dc7671440c21ab99c02f621742dbca213eb53cc87',
    'eligible_field_sha256':'63859791f18d07fd5e3ddcbbf9ff43fca937d83648a1e87c4c7c48e768facd20',
}


def require(ok,message):
    display.require(ok,message)


def bytes_hash(raw):
    return hashlib.sha256(raw).hexdigest()


def original_ref(ref):
    require(isinstance(ref,dict) and set(ref)=={'path','sha256'},'Independent original plan reference required')
    require(Path(ref['path']).is_absolute(),'Original plan must have an explicit absolute source path')
    display.sha(ref['sha256'])
    return {'path':str(ref['path']),'sha256':ref['sha256']}


def member(root,manifest,name):
    ref=manifest['files'][name];relative=Path(ref['path'])
    require(not relative.is_absolute() and relative.parts and all(p not in ('.','..') for p in relative.parts),'Unsafe saved member')
    path=Path(root)/relative
    require(not path.is_symlink() and path.resolve().is_relative_to(Path(root).resolve()),'Saved member escapes bundle')
    raw=path.read_bytes();require(bytes_hash(raw)==ref['sha256'],'Saved member bytes changed')
    return raw


def rows(root,manifest,name):
    return display.file_rows(Path(root),manifest['files'][name])


def validate_original_bundle(engine, root, expected_manifest_sha256, *, original_plan, scope):
    """Reconsume independent originals, never calculate forward race ratings.

    Uses the exact engine's supported R/S/C/T/archive preparation, including its
    source checks and initial-state materializers. Actual input use therefore
    still requires a separately reviewed/released runtime/resource operation.
    """
    root=Path(root);reference=original_ref(original_plan);path=Path(reference['path'])
    plan_raw=path.read_bytes();require(bytes_hash(plan_raw)==reference['sha256'],'Independent original plan pin changed')
    plan=engine.read_plan(path,reference['sha256'])
    require(plan['schema_version']==engine.PLAN_SCHEMA and plan['season']==2027,'Supported legacy-v1 plan only')
    require(plan['source_code_sha256']==ENGINE_RUNTIME and plan['expected']==scope['expected'],'Original plan source/scope differs')
    # Deliberately reuse supported old mixed/archive machinery, not the generic
    # declared profile and not a BASE/default/name fallback of this adapter.
    prepared=engine.prepare_inputs(plan,path.parent,initialize_archive_states=True,initialize_stream_states=True)
    registry=prepared['registry'];observations=prepared['observations']
    require(bytes_hash(engine.jsonl_bytes(registry))==scope['registry_sha256'],'Original native event scope differs')
    require(all(e['season']==2027 and e['date']<='2026-11-29' for e in registry),'Later event outside supported nine')
    require(prepared['identity_map_sha256']==scope['identity_map_sha256'],'Original identity scope differs')
    keys=[{'sex':s,'canonical_athlete_id':c} for s,c in sorted(prepared['states'])]
    eligible=sorted(({'event_id':r['event_id'],'sex':r['sex'],'canonical_athlete_id':r['canonical_athlete_id']} for r in observations if r['elo_eligible']),key=lambda r:(r['event_id'],r['sex'],r['canonical_athlete_id']))
    require(engine.object_hash(keys)==scope['canonical_keys_sha256'] and engine.object_hash(eligible)==scope['eligible_field_sha256'],'Original full field/prior scope differs')
    manifest=engine.validate_bundle(root,expected_manifest_sha256,reconciliation_inputs=plan.get('identity_reconciliation'),cohort_inputs=None)
    require(manifest['schema_version']==LEGACY_SCHEMA and manifest['plan_sha256']==reference['sha256'],'Saved legacy/original plan binding differs')
    require(manifest['source_code_sha256']==ENGINE_RUNTIME and manifest['expected']==plan['expected'] and manifest['predecessor_bundle_sha256']==plan['predecessor_bundle_sha256'],'Saved plan scope/source/lineage differs')
    require(manifest['input_vintage']==plan['input_vintage'],'Saved input vintage differs')
    require(manifest['source_history_sha256']=={sex:h['sha256'] for sex,h in prepared['histories'].items()},'Saved histories differ from independent originals')
    require(manifest['prefix_bytes_sha256']=={sex:h['prefix_sha256'] for sex,h in prepared['histories'].items()},'Saved original prefix attribution differs')
    require(rows(root,manifest,'event_registry')==registry,'Saved registry differs from independent complete source cohort')
    require(rows(root,manifest,'observations')==observations,'Saved observations differ from independently parsed original source')
    require(rows(root,manifest,'identity_map')==prepared['identity_map'],'Saved native identity binding differs')
    checkpoint=[prepared['states'][key] for key in sorted(prepared['states'])]
    require(rows(root,manifest,'checkpoint')==checkpoint and manifest['checkpoint_sha256']==bytes_hash(engine.jsonl_bytes(checkpoint)),'Saved checkpoint differs from original mixed/archive priors')
    for name,raw in prepared.get('archive_authority_files',{}).items():
        require(member(root,manifest,name)==raw,'Saved prior/control authority differs from independent original: '+name)
    k={'policy':'existing_formula_corrected_full_suffix','causal_prefix_certified':False,'by_sex':{}}
    for sex,h in prepared['histories'].items():
        suffix=[{'season':2027,'distance':r['discipline']} for r in observations if r['sex']==sex and r['elo_eligible']]
        k['by_sex'][sex]={'factors':engine.calculate_k_factors(h['k_history'],suffix,2027),'eligible_suffix_rows':len(suffix),'history_sha256':h['sha256'],'prefix_rowset_sha256':h['prefix_sha256'],'suffix_rowset_sha256':engine.object_hash(suffix)}
        ref=manifest['files']['men_classified_history' if sex=='M' else 'ladies_classified_history']
        saved=engine.history_input({'path':ref['path'],'sha256':ref['sha256']},root,sex,retain_prefix=False,season=2027)
        require(all(saved[key]==h[key] for key in ('prefix_sha256','prefix_size','prefix_count','fields')),'Saved compatibility prefix/schema differs from independent original')
    require(display.parse(member(root,manifest,'K_receipt'))==k and manifest['K_receipt_sha256']==bytes_hash(engine.canonical_bytes(k)+b'\n'),'Saved K differs from independent original full prefix/suffix formula')
    performances=rows(root,manifest,'classified_performance');seen=set()
    for p in performances:
        key=p['event_id'],p['sex'],p['canonical_athlete_id'];require(key not in seen and key in prepared['legacy'],'Unexpected native classified member');seen.add(key)
        require(p['legacy_row']==prepared['legacy'][key],'Saved full native row differs from independently pinned original (including Points/Birthday)')
    require(seen==set(prepared['legacy']),'Saved original classified cohort incomplete')
    require(path.read_bytes()==plan_raw,'Independent original plan changed during validation')
    # Existing saved validator checks all transition/state chains and final state.
    # This is not an independent forward-Elo arithmetic review or activation.
    return manifest


@dataclass(frozen=True)
class SupportedNineBoundary(display.EngineBoundary):
    original_plan_path: str
    original_plan_sha256: str


def supported_boundary(engine, *, original_plan, validate_selection):
    """Compose only; does not register or approve a plan/selection receipt.

    original_plan and validate_selection must be supplied by independently
    reviewed source configuration, not deserialized from bundle/caller input.
    No actual such registration/selection has been issued in this source unit.
    """
    require(bytes_hash(Path(engine.__file__).read_bytes())==ENGINE_FILE and engine.source_code_sha256()==ENGINE_RUNTIME,'Corrected engine source pins differ')
    require(bytes_hash(Path(display.__file__).read_bytes())==DISPLAY_FILE,'Qualified projection source pin differs')
    require(callable(validate_selection),'Existing independently accepted selection validator required')
    reference=original_ref(original_plan);scope=deepcopy(SUPPORTED)
    def validate(root,expected_manifest_sha256,*,cohort_inputs):
        require(cohort_inputs==reference,'Caller cannot replace independently bound original inputs')
        return validate_original_bundle(engine,root,expected_manifest_sha256,original_plan=reference,scope=scope)
    return SupportedNineBoundary(ENGINE_RUNTIME,validate,validate_selection,reference['path'],reference['sha256'])


def load_supported_nine(root, expected_manifest_sha256, *, engine_id,
                        activation_receipt, expected_activation_sha256):
    """Read-only compatible entry point using the EXISTING empty engine registry."""
    boundary=display.REGISTERED_ENGINES.get(engine_id)
    require(isinstance(boundary,SupportedNineBoundary),'Supported-nine runtime disabled: no reviewed registration')
    root=Path(root);raw=(root/'manifest.json').read_bytes()
    require(bytes_hash(raw)==display.sha(expected_manifest_sha256),'Bundle manifest pin differs')
    selected=display.parse(raw);require(selected['schema_version']==LEGACY_SCHEMA,'Not the supported legacy bundle schema')
    receipt=Path(activation_receipt).read_bytes();require(bytes_hash(receipt)==display.sha(expected_activation_sha256),'Selection receipt pin differs')
    ref={'path':boundary.original_plan_path,'sha256':boundary.original_plan_sha256}
    validated=boundary.validate_bundle(root,expected_manifest_sha256,cohort_inputs=ref)
    require(validated==selected,'Saved validator consumed different bundle bytes')
    require(boundary.validate_activation(root,validated,ref,receipt,expected_activation_sha256) is True,'Actual accepted selection for this exact legacy cohort is missing')
    docs={name:rows(root,selected,name) for name in ('event_registry','observations','rating_transitions','classified_performance','latest_rating_state')}
    require((root/'manifest.json').read_bytes()==raw and Path(activation_receipt).read_bytes()==receipt,'Consumed bundle/selection changed')
    # Explicit display metadata only. Do NOT relabel serialized legacy bytes as a
    # declared bundle, fabricate cohort authority, or overwrite any saved member.
    context={**selected,'cohort_season':2027,'cohort_authority_sha256':None}
    result=display._project(context,docs,expected_manifest_sha256,expected_activation_sha256)
    result.update(source_bundle_schema=LEGACY_SCHEMA,original_input_plan_sha256=ref['sha256'],scope='exact_nine_through_2026-11-29_conditional',causal_prefix_certified=False,historical_parent_corrected=False)
    return result
