"""Post-admission priced-pool/display readmodel, not a model or UI dataset.

Called only after the normal price/game contract validated raw price rows and
resolved prediction identities. No matching by this module, no projection
inference, no resource writes and no provider/account calls.
"""
from __future__ import annotations
from copy import deepcopy
from pathlib import Path
from pipelines.cross_country_fantasy_contract import FantasyContractError, _price, _sex

SCHEMA='nordicnumbers.fantasy-builder-eligible-pool/v1'
DISPLAY_SCHEMA='nordicnumbers.athlete-display-names/v1'


def require(ok, message):
    if not ok: raise FantasyContractError(message)


def game_id(value):
    # A named literal catalogue key, never a FIS/local ID inferred by equality.
    if type(value) is int:
        require(value > 0, 'game ID must be positive')
        return str(value)
    require(type(value) is str and value and value.strip()==value, 'explicit stable game ID required')
    require(not any(ord(c)<32 for c in value), 'unsafe game ID')
    return value


def build_after_admission(*, prices, admitted_predictions, game_id_field,
                          price_source, prediction_source, registry_api):
    require(game_id_field in {'id','game_id','athlete_id'},
            'explicit native game key required; provider/local keys cannot substitute')
    require(getattr(registry_api,'SCHEMA',None)==DISPLAY_SCHEMA, 'shared registry display API version required')
    resource=Path(registry_api.__file__).with_name('athlete_display_names.json')
    names=registry_api.DisplayNames(registry_api.load_store(resource))
    by_code={}; seen_local=set()
    for row in admitted_predictions:
        code=row['fis_code']; key=(row['sex'],row['canonical_athlete_id'])
        require(code not in by_code and key not in seen_local, 'ambiguous admitted prediction bridge')
        require(row.get('identity_match_method') in {'exact_fis_code','exact_active_name_tokens','root_curated_official_profile_price_bridge'},
                'normal game/local admission method required')
        by_code[code]=row;seen_local.add(key)
    result=[];ids=set();used=set();excluded=0
    for source in prices:
        require(type(source.get('active')) is bool and type(source.get('is_team')) is bool,'strict catalogue eligibility required')
        if not source['active'] or source['is_team']:
            excluded+=1;continue
        ident=game_id(source.get(game_id_field));require(ident not in ids,'duplicate game catalogue key');ids.add(ident)
        if game_id_field=='athlete_id':
            require(source.get('links',{}).get('self')=='https://www.fantasyxc.se/api/athletes/'+ident, 'literal game resource self-link required for athlete_id namespace')
        require(type(source.get('name')) is str and source['name'],'game source name required')
        sex=_sex(source['gender'],label='game sex');amount=_price(source['price'],label='game price')
        # build_fantasy_plan already certified this provider-key relation. This
        # module only consumes that exact result; absent model != unknown person.
        row=by_code.get(str(source['athlete_id']).strip())
        if row is not None:
            require(row['sex']==sex,'admitted game/local sex differs')
            local=row['canonical_athlete_id'];require(type(local) is str and local,'accepted local string required')
            label=row['canonical_name'];used.add(row['fis_code'])
            bridge={'state':'verified','version':row['identity_match_method']}
        else:
            local=None;label=source['name'];bridge={'state':'game_only','version':'normal-catalogue-no-local-bridge'}
        actor={'game_id':ident,'label':label,'source_label':label,'game_label':source['name'],
               'sex':sex,'price_units':amount,'local_id':local,
               'fis_code':(row['fis_code'] if row and (game_id_field!='athlete_id' or row['identity_match_method'] in {'exact_fis_code','root_curated_official_profile_price_bridge'}) else None),'identity_bridge':bridge,
               'model_status':'admitted_prediction' if row else 'not_in_admitted_prediction_join'}
        before=deepcopy(actor)
        output=registry_api.overlay_actor(actor,names,sector='CC',sex=sex,local_id=local,
            source_role='canonical_local',name_field='label',id_field='local_id',sex_field='sex')
        require({k:v for k,v in output.items() if k!='label'}=={k:v for k,v in before.items() if k!='label'},
                'display overlay modified identity/state/source fields')
        require(actor==before,'display overlay mutated source row')
        if local is not None:
            output['display_provenance']=registry_api.name_metadata(names,sector='CC',sex=sex,
                local_id=local,source_role='canonical_local',default_name=label)
            # Preserve model fields as source-only aggregate context. They are
            # never turned into conditional per-event means by division or q.
            output['legacy_weekend_summary']={k:row[k] for k in ['total_points','total_safe','total_upside','sprint_points','distance_points']}
        else:
            output['display_provenance']={'name_source':'game_catalogue','source_name':label,
                'display_resource_sha256':names.version_sha256}
            output['legacy_weekend_summary']=None
        output['legacy_weekend_summary_units']='legacy_surrogate'
        result.append(output)
    require(used==set(by_code),'admitted prediction missing from eligible catalogue')
    return {'schema_version':SCHEMA,'ui_dataset_ready':False,
        'reason':'pool/display boundary only; physical-event applicability and versioned projections required',
        'pool':{'completeness':'complete_eligible_priced','eligible_priced_ids':[r['game_id'] for r in result],
                'game_id_source_field':game_id_field,'excluded_inactive_or_team_rows':excluded},
        'price_source':deepcopy(price_source),'prediction_source':deepcopy(prediction_source),
        'display_api_schema':DISPLAY_SCHEMA,'display_resource_sha256':names.version_sha256,
        'athletes':result,'new_actor_or_rating_admission':False,
        'native_game_id_namespace':'FantasyXC API resource, never a LocalID/FIS inference',
        'field_assumption':'price eligibility is not race participation; missing projections are not DNS/zero'}
