/* Presentation labels keyed ONLY by the already accepted canonical ID + sex. */
(function(root){
'use strict';
function key(value){const text=String(value??'');return /^[0-9]+$/.test(text)&&BigInt(text)>0n?BigInt(text).toString():null;}
function lookup(profiles,sex){
    const names=new Map(),conflicts=new Set();
    if(!Array.isArray(profiles))return names;
    for(const profile of profiles){
        if(!profile||typeof profile!=='object')continue;
        const id=key(profile.id);
        if(!id||profile.sex!==sex||typeof profile.skier!=='string'||!profile.skier.trim())continue;
        const name=profile.skier.trim();
        if(names.has(id)&&names.get(id)!==name)conflicts.add(id);else names.set(id,name);
    }
    conflicts.forEach(id=>names.delete(id));return names;
}
function label(row,names,sex){
    const id=key(row.id??row.canonical_athlete_id);
    const namespaceMatches=(!row.sex||row.sex===sex)&&(row.id==null||row.canonical_athlete_id==null||key(row.id)===key(row.canonical_athlete_id));
    // One root-reviewed DISPLAY-only exception, not identity resolution or a
    // general FIS surname transformation. Keep every raw provider field intact.
    // https://www.usskiandsnowboard.org/athletes/logan-grosdidier
    // https://www.fis-ski.com/DB/general/athlete-biography.html?competitorid=284610&sectorcode=al&type=result
    const matches=(field,expected)=>row[field]===undefined||row[field]===null||row[field]===''||String(row[field])===expected;
    if(namespaceMatches&&sex==='L'&&id==='6162'&&matches('fis_competitor_id','284610')&&matches('fis_code','6538147'))
        return {display_name:'Logan Grosdidier',display_name_source:'reviewed_display_label'};
    if(namespaceMatches&&id&&names.has(id))return {display_name:names.get(id),display_name_source:'canonical_profile'};
    const raw=typeof row.skier==='string'&&row.skier?row.skier:typeof row.name==='string'&&row.name?row.name:null;
    return {display_name:raw||'Name not recorded',display_name_source:raw?'provider_literal':'not_recorded'};
}
function decorate(rows,profiles,sex){const names=lookup(profiles,sex);return rows.map(row=>({...row,...label(row,names,sex)}));}
function place(row){
    if(row.result_status&&row.result_status!=='FINISHED')return row.result_status==='DNS2'?'DNS2':row.result_status==='DNQ'?'DNQ':row.result_status.startsWith('DNF')?'DNF':row.result_status.startsWith('DSQ')?'DSQ':'—';
    return row.official_place===undefined?row.place:row.official_place;
}
function name(row){return row.display_name||row.skier||row.name||'Name not recorded';}
async function loadProfiles(fetcher,sex){
    if(!['L','M'].includes(sex))return [];
    try{const response=await fetcher('/python/alpine/excel365/'+sex+'/skier_info.json');if(!response.ok)return [];const profiles=await response.json();return Array.isArray(profiles)?profiles:[];}catch{return [];}
}
const api={key,lookup,label,decorate,name,place,loadProfiles};if(typeof module!=='undefined'&&module.exports)module.exports=api;root.AlpineDisplayNames=api;
})(typeof window!=='undefined'?window:globalThis);
