"""PROPOSED qualified display selection contract, not an issued authority.

No receipt generator, signature surrogate, installer or registration side effect.
A receipt is accepted only when its exact SHA is independently admitted in reviewed
source. EMPTY registry means no actual selection is currently possible.
"""
import hashlib
from pathlib import Path

from pipelines.alpine_qualified_display import (
    BUNDLE_SCHEMA, EngineBoundary, file_rows, parse, require, sha,
)

SCHEMA = 'nordicnumbers.alpine-qualified-display-selection/v1'
ENGINE_REVISION = '899410214446f38fb8649c20b808a4d9549d072b'
ENGINE_FILE_SHA256 = 'c5592ce94a246af3879630ad88af27f2469add4cba69d62b66d3a3878ca8f79a'
ENGINE_RUNTIME_SHA256 = '1c5aecd984a8f5f12c3fe593d99ae8c5c9eb15830be95af61924330c3c53c1c5'
CONSUMER_REVISION = '28c5b4f56afd0541f69d4c9a6a5a86673065bcd3'
CONSUMER_FILE_SHA256 = 'ec475179c08b26053f02a0e41bcc877f37245ebdd856e2ee4c256dd160974bcd'
# No actual receipt has been issued or independently reviewed. Never load this
# set from the bundle, a receipt, environment, caller argument or adjacent file.
APPROVED_SELECTION_SHA256: frozenset[str] = frozenset({'490c4a0f9483a0c42a7ed26ac061efdc9b6a1bb4f1f855115b7b8d1db35b56e0'})

BINDINGS = ('cohort_authority_sha256','identity_map_sha256','checkpoint_sha256',
            'K_receipt_sha256','event_registry_sha256','plan_sha256')
SCOPE_FIELDS = ('event_id','source_namespace','source_event_id','stage','sex',
                'date','season','race','discipline','source_sha256','parser_sha256')
COMPONENTS = ('race_archives','athlete_rating_history','athlete_official_results','athlete_current_state')
FIELDS = {'schema_version','issuer','phase','engine_revision','engine_runtime_sha256',
          'consumer_revision','consumer_file_sha256','bundle_manifest_sha256',
          'cohort_season','predecessor_bundle_sha256','event_scope','projection_components',
          'arithmetic_review_sha256','consumer_review_sha256','site_projection_authorized',
          'rating_replay_authorized','model_execution_authorized','data_install_authorized',
          'publication_authorized',*BINDINGS}


def validate_selection(root, validated_manifest, cohort_inputs, raw, expected_sha256):
    """EngineBoundary activation callback: exact proposal pins + complete scope.

    MUST follow the corrected saved validator with independently supplied
    cohort_inputs. This is projection selection only, never publishing authority.
    """
    expected_sha256=sha(expected_sha256)
    require(expected_sha256 in APPROVED_SELECTION_SHA256,
            'No independently approved qualified display selection receipt')
    require(hashlib.sha256(raw).hexdigest()==expected_sha256,'Selection bytes mismatch')
    receipt=parse(raw)
    require(isinstance(receipt,dict) and set(receipt)==FIELDS,'Unsupported selection contract')
    require(receipt['schema_version']==SCHEMA and receipt['issuer']=='root' and
            receipt['phase']=='qualified_display_selection','Wrong authority role')
    require(receipt['site_projection_authorized'] is True and all(receipt[k] is False for k in
            ('rating_replay_authorized','model_execution_authorized','data_install_authorized','publication_authorized')),
            'Selection cannot authorize replay/models/install/publication')
    require(receipt['engine_revision']==ENGINE_REVISION and receipt['engine_runtime_sha256']==ENGINE_RUNTIME_SHA256,
            'Wrong reviewed engine')
    require(receipt['consumer_revision']==CONSUMER_REVISION and receipt['consumer_file_sha256']==CONSUMER_FILE_SHA256,
            'Wrong reviewed consumer')
    raw_manifest=(Path(root)/'manifest.json').read_bytes()
    require(hashlib.sha256(raw_manifest).hexdigest()==sha(receipt['bundle_manifest_sha256']) and
            parse(raw_manifest)==validated_manifest,'Selection bundle differs from validated bytes')
    m=validated_manifest
    require(m['schema_version']==BUNDLE_SCHEMA and m['source_code_sha256']==ENGINE_RUNTIME_SHA256,
            'Legacy/unreviewed bundle schema or runtime')
    require(type(receipt['cohort_season']) is int and receipt['cohort_season']==m['cohort_season'],
            'Selection season differs')
    require(set(cohort_inputs)=={'path','sha256'} and sha(cohort_inputs['sha256'])==receipt['cohort_authority_sha256'],
            'Independent external cohort pin differs')
    # Re-read only the independently supplied authority bytes; the corrected
    # saved validator establishes their full semantic/source validity.
    require(hashlib.sha256(Path(cohort_inputs['path']).read_bytes()).hexdigest()==cohort_inputs['sha256'],
            'External cohort authority bytes changed')
    for field in BINDINGS:
        require(sha(receipt[field])==m[field],'Selection binding mismatch: '+field)
    previous=receipt['predecessor_bundle_sha256']
    require(previous is None or sha(previous),'Invalid predecessor pin')
    require(previous==m['predecessor_bundle_sha256'],'Selection predecessor differs')
    for field in ('arithmetic_review_sha256','consumer_review_sha256'):
        sha(receipt[field])
    require(receipt['projection_components']==list(COMPONENTS),'Partial/mixed display projection forbidden')
    events=file_rows(Path(root),m['files']['event_registry'])
    require(m['event_registry_sha256']==m['files']['event_registry']['sha256'],
            'Registry digest attribution differs')
    actual=[{key:event[key] for key in SCOPE_FIELDS} for event in events]
    require(receipt['event_scope']==actual and len(actual)==m['expected']['events'] and
            len({event['event_id'] for event in actual})==len(actual),
            'Selection must cover the complete validated native event scope')
    return True


def proposed_boundary(engine):
    """Compose reviewed source only; does NOT register it or approve any receipt.

    The caller must already have imported its approved engine source environment.
    No dynamic module path from inputs is imported. Production installation must
    review the import environment and exact registration separately.
    """
    require(hashlib.sha256(Path(engine.__file__).read_bytes()).hexdigest()==ENGINE_FILE_SHA256 and
            engine.source_code_sha256()==ENGINE_RUNTIME_SHA256,'Corrected saved engine source pins differ')
    require(hashlib.sha256(Path(__file__).with_name('alpine_qualified_display.py').read_bytes()).hexdigest()==CONSUMER_FILE_SHA256,
            'Qualified consumer source pin differs')
    return EngineBoundary(ENGINE_RUNTIME_SHA256,engine.validate_bundle,validate_selection)
