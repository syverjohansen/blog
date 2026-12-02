"""Independent, closed existing-primary identity authority. No producer imports/math.

Raw evidence is snapshotted once, bounded/hash-checked through EOF, then parsed
from owned bytes. No authority provenance path is ever used as an input path.
"""
from __future__ import annotations

from contextlib import contextmanager
import csv
from datetime import datetime
import hashlib
import io
import json
import os
from pathlib import Path, PurePosixPath
import re
import selectors
import stat
import subprocess
import tempfile
import time
from urllib.parse import parse_qs, urlparse
import zlib

if __package__:
    from . import alpine_archive_authority as a
else:
    import alpine_archive_authority as a

R_SHA = '25d3e8b4cb7b9e88be18e4b37f5f09e3765efc99fc31a95c79a113a6eb84fcea'
S_SHA = '193a43ce7dbc29d06aa0d9b13da7633fac752e813f2d885e01f6385fe95277c9'
C_SHA = '9c6da247d367fcc249d5e103dd6f8b30dc9b8c1f76812439fb9cb10b424d4258'
T_SHA = 'ffb7acad7784120621a7a15259f8164f411a96f037ced9fc6d8851e5681cc845'
M_SHA = 'f2dc295e9b863440ab126d8288ad6eff72178301ec59dd2e09a26b35f3ec0060'
W_SHA = '66689b15680695d15bba5f00e3d9fcb4ef4b91639be2787cfec40669dda5fa2c'
D_SHA = 'd1c7e6f05db33a0d29140d19dd79380a00a81d26198713b750ec850bbea4e3ed'
# This finite closure is part of reviewed source, not a caller-trusted hash.
RESOURCE_SHA = {'authority-control-inventory.json':'5457082be021af6ee1d16d30191b85f26bc61a2eaa60d956f68fa5fa504a34b5'}
RESOURCES = Path(__file__).parent / 'resources/alpine_reconciliation'
IDENTITY = ('L', '4180')
SOURCE = {'source_namespace':'FIS:AL','sex':'L','fis_competitor_id':'245736','fis_code':'715185'}
FILES = frozenset('identity_reconciliation_' + n for n in (
    'policy','root_decision','evidence_manifest','personal_decisions','personal_review','root_personal_review','metadata'))
MEMBER_CONTROL = {'expanded_stream_policy':'stream_checkpoint_policy',
                  'complete_scope_policy':'checkpoint_scope_policy',
                  'checkpoint_selection_policy':'checkpoint_selection_policy'}
MEMBER_CONTROL.update({x:x for x in FILES})


def requires_context(rows):
    # Derive the repair route from the native field, not just optional tags.
    # Historical cold-token snapshots remain separately auditable; an accepted
    # or forged replacement ID for this exact own event cannot downgrade.
    return any(x.get('sex') == SOURCE['sex'] and x.get('fis_competitor_id') == SOURCE['fis_competitor_id']
               and x.get('source_event_id') == '131579'
               and x.get('canonical_athlete_id') != 'fis-l-245736' for x in rows)


class ReconciliationError(ValueError):
    pass


def require(ok, message):
    if not ok:
        raise ReconciliationError(message)


def digest(data):
    return hashlib.sha256(data).hexdigest()


def resource(name, expected):
    data = (RESOURCES/name).read_bytes()
    require(digest(data) == expected, 'embedded reconciliation control changed: '+name)
    return data


def environment(name):
    value = a.parse(os.environ.get(name, '{}'))
    require(type(value) is dict, 'invalid reconciliation source map')
    return value


def deadline_check(deadline):
    require(time.monotonic() < deadline, 'reconciliation validation wall budget exceeded')


@contextmanager
def source_stream(spec, deadline):
    """Only operator FILE/Git locators; never follow paths/URLs in authority."""
    require(type(spec) is dict, 'invalid reconciliation source descriptor')
    if spec.get('kind') == 'FILE':
        require(set(spec) == {'kind','path'} and type(spec['path']) is str
                and Path(spec['path']).is_absolute() and '..' not in Path(spec['path']).parts,
                'invalid reconciliation FILE descriptor')
        path=Path(spec['path'])
        require(not any(x.is_symlink() for x in (path,*path.parents)), 'symlink reconciliation source ancestor')
        fd = os.open(spec['path'], os.O_RDONLY | os.O_NONBLOCK | getattr(os,'O_NOFOLLOW',0))
        try:
            require(stat.S_ISREG(os.fstat(fd).st_mode), 'nonregular reconciliation source')
            with os.fdopen(fd, 'rb', closefd=False) as h:
                yield iter(lambda:h.read(65536), b'')
        finally:
            os.close(fd)
        return
    require(set(spec) == {'kind','repository','revision','path'} and spec.get('kind') == 'Git',
            'invalid reconciliation Git descriptor')
    require(all(type(spec[k]) is str for k in ('repository','revision','path'))
            and re.fullmatch('[0-9a-f]{40}',spec['revision'])
            and Path(spec['repository']).is_absolute(), 'unpinned reconciliation Git revision')
    path = PurePosixPath(spec['path'])
    require(not path.is_absolute() and path.parts and all(x not in {'..','.'} for x in path.parts)
            and str(path) == spec['path'] and not spec['path'].startswith('-') and '\\' not in spec['path'],
            'unsafe reconciliation Git path')
    # A local promisor repository can otherwise fetch a missing object while
    # merely reading it. Never start transports, replacement resolution or a
    # credential/prompt helper, including on Git versions predating NO_LAZY_FETCH.
    git_command = ['git','--no-replace-objects','--no-pager','-c','protocol.allow=never',
                   '-C',spec['repository']]
    git_env = {**os.environ, 'GIT_NO_LAZY_FETCH':'1', 'GIT_NO_REPLACE_OBJECTS':'1',
               'GIT_TERMINAL_PROMPT':'0', 'GIT_ASKPASS':'', 'SSH_ASKPASS':'',
               'GIT_ALLOW_PROTOCOL':'', 'GIT_PROTOCOL_FROM_USER':'0'}
    for name in ('GIT_DIR','GIT_COMMON_DIR','GIT_WORK_TREE','GIT_INDEX_FILE',
                 'GIT_OBJECT_DIRECTORY','GIT_ALTERNATE_OBJECT_DIRECTORIES','GIT_NAMESPACE'):
        git_env.pop(name, None)
    for obj, expected_type in ((spec['revision'], b'commit'),
                               (spec['revision']+':'+spec['path'], b'blob')):
        deadline_check(deadline)
        try:
            check = subprocess.run([*git_command,'cat-file','-t',obj], env=git_env,
                                   stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
                                   timeout=max(0.001,deadline-time.monotonic()))
        except subprocess.TimeoutExpired as exc:
            raise ReconciliationError('reconciliation Git object check wall budget exceeded') from exc
        require(check.returncode == 0 and check.stdout.strip() == expected_type,
                'reconciliation local Git object missing/wrong type')
    deadline_check(deadline)
    proc = subprocess.Popen([*git_command,'cat-file','blob',spec['revision']+':'+spec['path']], env=git_env,
                            stdout=subprocess.PIPE, stderr=subprocess.DEVNULL)
    try:
        with selectors.DefaultSelector() as sel:
            sel.register(proc.stdout, selectors.EVENT_READ)
            def chunks():
                while True:
                    deadline_check(deadline)
                    if not sel.select(min(0.1,max(0.001,deadline-time.monotonic()))):
                        continue
                    block = os.read(proc.stdout.fileno(),65536)
                    if not block:break
                    yield block
                require(proc.wait(timeout=max(0.001,deadline-time.monotonic())) == 0,
                        'reconciliation Git source failed')
            yield chunks()
    finally:
        proc.stdout.close()
        if proc.poll() is None:
            proc.kill()
        proc.wait()


@contextmanager
def snapshot(spec, expected, deadline):
    """Hash the exact stored bytes later parsed, bounded memory and disk."""
    n = expected['bytes']
    require(type(n) is int and 0 < n <= expected.get('compressed_limit',expected.get('max_bytes',n)),
            'invalid reconciliation byte budget')
    with tempfile.SpooledTemporaryFile(max_size=1048576,mode='w+b') as owned:
        h=hashlib.sha256();size=0
        with source_stream(spec,deadline) as chunks:
            for b in chunks:
                deadline_check(deadline);size+=len(b)
                require(size<=n,'reconciliation source exceeds exact length')
                h.update(b);owned.write(b)
        require(size==n and h.hexdigest()==expected['sha256'],'reconciliation consumed EOF/hash mismatch')
        owned.seek(0)
        yield owned


def decoded(data, item):
    require(type(item.get('media_type')) is str and item.get('media_type_applies_to')=='decoded_bytes',
            'missing reconciliation media declaration')
    if item['codec']=='gzip':
        dec=zlib.decompressobj(16+zlib.MAX_WBITS)
        result=dec.decompress(data,item['decoded_limit']+1)
        require(len(result)<=item['decoded_limit'] and dec.eof and not dec.unused_data and not dec.unconsumed_tail,
                'gzip budget/EOF/trailing/concatenated member mismatch')
    else:
        require(item['codec']=='identity','unknown reconciliation codec');result=data
    require(len(result)==item['decoded_bytes'] and len(result)<=item['decoded_limit']
            and digest(result)==item['decoded_sha256'],'decoded reconciliation byte binding mismatch')
    require(item['encoding'] in {'utf-8','utf-8-sig'},'unknown reconciliation encoding')
    result.decode(item['encoding'],errors='strict')
    return result


class ReconciliationAuthority:
    def __init__(self, paths, observations, witnesses=None, controls=None):
        require(FILES <= paths.keys(),'missing exact seven reconciliation members')
        self.deadline=time.monotonic()+120
        self.index=a.parse(resource('witness-transport.json',W_SHA))
        self.obligations=a.parse(resource('semantic-obligations.json',D_SHA))
        self.control_index=a.parse(resource('authority-control-inventory.json',RESOURCE_SHA['authority-control-inventory.json']))
        require(self.index['semantic_obligations_sha256']==D_SHA,'embedded semantic/index mismatch')
        self.control_bytes={}
        controls=environment('NORDIC_ALPINE_RECONCILIATION_CONTROLS') if controls is None else controls
        require(type(controls) is dict and set(controls)<=set(self.control_index['exact_roles']),
                'unknown reconciliation control role')
        count=0
        for role,item in self.control_index['controls'].items():
            deadline_check(self.deadline);count+=item['bytes']
            require(count<=33554432,'control aggregate byte budget')
            if role=='embedded_semantic_control':
                require(role not in controls,'embedded control cannot be overridden')
                raw=resource('semantic-obligations.json',D_SHA)
            else:
                member=MEMBER_CONTROL.get(role)
                spec=controls.get(role)
                if member in paths:
                    require(not paths[member].is_symlink(), 'symlink reconciliation member')
                    member_spec={'kind':'FILE','path':str(paths[member].absolute())}
                    if spec is not None and spec != member_spec:
                        # Some producer plans carry the complete closed map.
                        # Redundant descriptors must independently match, never
                        # override or silently contradict the bundled role.
                        count += item['bytes']
                        require(count<=33554432, 'control aggregate byte budget')
                        with snapshot(spec,item,self.deadline) as duplicate:
                            duplicate.read()
                    spec=member_spec
                require(spec is not None,'missing reconciliation control role: '+role)
                with snapshot(spec,item,self.deadline) as owned:raw=owned.read()
            require(len(raw)==item['bytes'] and digest(raw)==item['sha256'],'control byte binding mismatch: '+role)
            raw.decode(item['encoding'],errors='strict')
            self.control_bytes[role]=raw
        require(set(self.control_bytes)==set(self.control_index['exact_roles']) and len(self.control_bytes)==41,
                'incomplete reconciliation control closure')
        self.policy=self.control_json('identity_reconciliation_policy')
        self.metadata=self.control_json('identity_reconciliation_metadata')
        p=self.policy
        require(digest(self.control_bytes['identity_reconciliation_policy'])==R_SHA
                and p['schema_id']=='nordicnumbers.alpine-existing-identity-reconciliation-authority/v1'
                and p['issuer']=='root' and p['role']=='reviewed_existing_primary_identity_reconciliation'
                and p['status']=='approved_for_reviewed_implementation_only'
                and p['prior_state_authority_separate'] is True
                and p['mandatory_selector_with_new_stream_authority'] is True
                and all(p[k] is False for k in ('state_or_replay_execution_authorized',
                   'production_registration_or_publication_authorized','N1_P1_reuse_authorized','global_alias_or_catalog_write_authorized')),
                'wrong reconciliation authority/role')
        require(p['witness_transport_sha256']==W_SHA and p['witness_semantic_obligations_sha256']==D_SHA
                and a.same(p['source_identity'],SOURCE) and p['canonical_athlete_id']==IDENTITY[1]
                and digest(self.control_bytes['identity_reconciliation_evidence_manifest'])==W_SHA
                and digest(self.control_bytes['identity_reconciliation_metadata'])==M_SHA,
                'reconciliation source/embedded/member binding mismatch')
        self.validate_observations(observations)
        self.verify_witnesses(environment('NORDIC_ALPINE_RECONCILIATION_WITNESSES') if witnesses is None else witnesses)
        deadline_check(self.deadline)
        self.receipt={'schema_id':'nordicnumbers.alpine-reconciliation-consumer/v1','policy_sha256':R_SHA,
                      'metadata_sha256':M_SHA,'control_inventory_sha256':RESOURCE_SHA['authority-control-inventory.json'],
                      'witness_transport_sha256':W_SHA,'semantic_obligations_sha256':D_SHA,
                      'controls':{k:digest(v) for k,v in self.control_bytes.items()},'witnesses':self.witness_hashes,
                      'source_identity':SOURCE,'canonical_athlete_id':IDENTITY[1],'raw_semantics_verified':True,
                      'consumer_sha256':a.file_hash(Path(__file__)),'state_or_rating_math':False,
                      'timing_certified':False}

    def control_json(self, role):
        return a.parse(self.control_bytes[role])

    def validate_observations(self, rows):
        matches=[]
        for row in rows:
            require((row.get('sex'),row.get('canonical_athlete_id'))!=('L','fis-l-245736'),
                    'stale cold token in replacement field')
            if row.get('sex')==SOURCE['sex'] and row.get('fis_competitor_id')==SOURCE['fis_competitor_id']:
                require(row.get('fis_code')==SOURCE['fis_code'] and row.get('source_namespace')==SOURCE['source_namespace']
                        and (row.get('sex'),row.get('canonical_athlete_id'))==IDENTITY,
                        'reconciliation native/canonical identity mismatch')
                require(all(a.same(row.get(k),v) for k,v in self.policy['own_first_eligible_event'].items()),
                        'reconciliation effective event mismatch')
                matches.append(row)
            elif (row.get('sex'),row.get('canonical_athlete_id'))==IDENTITY:
                raise ReconciliationError('unlisted reconciliation source identity')
        require(len(matches)==1 and matches[0].get('elo_eligible') is True,'missing/duplicate eligible reconciliation source')
        eligible=[{'sex':r['sex'],'canonical_athlete_id':r['canonical_athlete_id']} for r in rows if r['elo_eligible']]
        unique=sorted({(r['sex'],r['canonical_athlete_id']) for r in eligible})
        # Full field hash recipe is checked independently by the stream scope;
        # the reconciliation requires exact native row, never a subset mapping.
        scope = self.control_json('complete_scope_policy')
        require(type(scope['expected_eligible_rows']) is int and type(scope['expected_unique_keys']) is int
                and len(eligible)==scope['expected_eligible_rows'] and len(unique)==scope['expected_unique_keys'],
                'reconciliation complete field cardinality')
        keys=[{'sex':sex,'canonical_athlete_id':ident} for sex,ident in unique]
        members=sorted([{k:r[k] for k in ('event_id','sex','canonical_athlete_id')} for r in rows if r['elo_eligible']],
                       key=lambda r:(r['event_id'],r['sex'],r['canonical_athlete_id']))
        require(a.hash_value(keys)==self.policy['complete_canonical_keys_sha256']
                and a.hash_value(members)==self.policy['complete_eligible_field_sha256'],
                'reconciliation complete field hash mismatch')

    def verify_witnesses(self,specs):
        require(type(specs) is dict and set(specs)==set(self.index['exact_roles']) and len(specs)==24,
                'missing/unknown reconciliation witness role')
        self.witness_hashes={};small={};catalogs={};total=decoded_total=0
        # Catalogs are snapshotted and scanned one at a time after all small
        # raw/control evidence is verified; no all-history rowset retained.
        items=self.index['witnesses']
        for item in items:
            total+=item['bytes'];decoded_total+=item['decoded_bytes']
        require(total<=67108864 and decoded_total<=75497472,'witness aggregate byte budget')
        for item in items:
            role=item['role']
            if role.startswith('existing_ladies_'):catalogs[role]=item;continue
            with snapshot(specs[role],item,self.deadline) as owned:data=decoded(owned.read(),item)
            small[role]=data;self.witness_hashes[role]=item['sha256']
        manifest=a.parse(small['priority_evidence_manifest'])
        require(set(manifest)=={r.removeprefix('priority_payload:') for r in small if r.startswith('priority_payload:')},
                'priority evidence manifest completeness')
        for name,h in manifest.items():require(digest(small['priority_payload:'+name])==h,'priority payload byte mismatch')
        require(digest(small['priority_evidence_manifest'])==self.policy['evidence_manifest_sha256'],
                'original priority manifest differs from witness index')
        require(catalogs['existing_ladies_primary']['sha256']==self.policy['source_primary_sha256'],
                'reconciliation primary source policy/witness mismatch')
        parsed=self.verify_official(small)
        self.verify_catalogs(specs,catalogs,small,parsed)

    def verify_official(self,small):
        # DOM extraction is independently implemented here, never imported from
        # producer identity/selector or B's evidence scripts.
        from bs4 import BeautifulSoup
        identity=self.obligations['source_identity']
        require(identity['sex']==SOURCE['sex'] and identity['competitor_id']==SOURCE['fis_competitor_id']
                and identity['fis_code']==SOURCE['fis_code'] and identity['canonical_id']==IDENTITY[1], 'semantic control identity mismatch')
        expected=self.obligations['required_profile_bridges']
        events={};decoded_hash={};recovery=a.parse(small['priority_payload:receipt-recovery.json'])
        for name in ('245736.html.gz','245736-2021-results.html.gz','245736-2025-results.html.gz'):
            body=small['raw_official_body:'+name];soup=BeautifulSoup(body,'html.parser')
            for field,want in [('FIS Code',identity['fis_code']),('Gender','Female'),('Birthdate','14-05-2003')]:
                li=soup.find('li',id=field)
                vals=[x.get_text(' ',strip=True) for x in li.select('.profile-info__value')] if li else []
                require(bool(vals) and vals[0]==want and (field=='Birthdate' or len(vals)==1), 'raw biography code/sex/DOB mismatch')
            decoded_hash[name]=digest(body)
            if name=='245736.html.gz':continue
            year=2021 if '-2021-' in name else 2025
            recovered=[r for r in recovery if r['requested_season']==year]
            require(len(recovered)==1,'missing/duplicate recovered profile binding');r=recovered[0]
            original=small['original_acquisition_receipt:'+Path(r['original_attempt_receipt']).name]
            orig=a.parse(original);query=parse_qs(urlparse(r['url']).query)
            require(digest(original)==r['original_attempt_receipt_sha256'] and orig['status']==200
                    and orig['error_type']=='ValueError' and r['no_network_retry'] is True
                    and r['sha256']==digest(body)
                    and r['compressed_sha256']==next(x['sha256'] for x in self.index['witnesses'] if x['filename']==name)
                    and r['bytes']==len(body) and query.get('competitorid')==[identity['competitor_id']]
                    and query.get('sectorcode')==['AL'] and query.get('seasoncode')==[str(year)] and query.get('limit')==['50'],
                    'profile source/failed-envelope recovery mismatch')
            seen={}
            for row in soup.select('a.table-row[href]'):
                q=parse_qs(urlparse(row['href']).query)
                if q.get('competitorid')!=[identity['competitor_id']] or len(q.get('raceid',[]))!=1:continue
                def field(cls):
                    div=row.find('div',class_=cls);return div.get_text(' ',strip=True) if div else None
                rawdate=field('g-xs-4 g-sm-4 g-md-4 g-lg-4 justify-left')
                try:day=datetime.strptime(rawdate,'%d-%m-%Y').date().isoformat()
                except (ValueError,TypeError):continue
                key=q['raceid'][0]
                require(key not in seen,'duplicate profile source event')
                seen[key]=(day,field('g-md g-lg justify-left hidden-sm-down'),field('g-md-3 g-lg-3 justify-left hidden-sm-down'),field('g-xs-24 g-sm g-md g-lg justify-right'))
            events[year]=seen
        for bridge in expected:
            e=bridge['official_profile_event'];year=e['requested_season']
            require(e['positive_profile_place'] is True and e['Place_display'].isdigit() and int(e['Place_display'])>0
                    and events[year].get(e['source_event_id'])==(e['Date'],e['City'],e['Distance'],e['Place_display'])
                    and decoded_hash[Path(e['body_file']).name]==e['body_sha256'], 'raw dated positive profile/place mismatch')
        direct=self.obligations['required_native_final'];body=small['raw_official_body:FIS-122898.html']
        require(digest(body)==direct['source_html_sha256'],'raw native final digest')
        soup=BeautifulSoup(body,'html.parser')
        selected=soup.select('select#raceid option[selected]')
        dates=soup.select('.event-header__date [data-date], .event-header__date[data-date]')
        kinds=[n.get_text(' ',strip=True).casefold() for n in soup.select('.event-header__kind')]
        headers=[n.get_text(' ',strip=True) for n in soup.select('.table__head')]
        require(len(selected)==1 and selected[0].get('value')==direct['source_event_id']
                and any(n.get('data-date','')[:10]==direct['registered_event_date'] for n in dates)
                and any('women' in text and direct['registered_discipline'].casefold() in text for text in kinds)
                and direct['literal_header'] in headers, 'raw native final event/date/sex/header mismatch')
        matches=[r for r in soup.select('a.table-row[href]') if parse_qs(urlparse(r['href']).query).get('competitorid')==[identity['competitor_id']]]
        require(len(matches)==1,'native final identity not unique')
        container=matches[0].select_one('.g-row.justify-sb')
        require(container is not None,'missing native final row')
        cells=[x.get_text(' ',strip=True) for x in container.find_all('div',recursive=False)]
        require(cells==direct['literal_cells'] and cells[0]=='32' and cells[2]==identity['fis_code'],
                'raw native final place/code/cells mismatch')
        return expected,direct

    def verify_catalogs(self,specs,catalogs,small,parsed):
        expected,direct=parsed
        presence=a.parse(small['priority_payload:accepted-presence.json'])
        targets={(e['official_profile_event']['Date'],e['official_profile_event']['City'],e['official_profile_event']['Distance'],e['official_profile_event']['Place_display']) for e in expected}
        hits={k:set() for k in targets};found={};counts={}
        for role,item in catalogs.items():
            wanted_path=('elo/python/alpine/polars/excel365/ladies_chrono.csv' if role=='existing_ladies_primary' else 'elo/python/alpine/polars/excel365/all_ladies_scrape.csv')
            records=[]
            with snapshot(specs[role],item,self.deadline) as owned:
                text=io.TextIOWrapper(owned,encoding='utf-8-sig',newline='')
                try:
                    reader=csv.DictReader(text)
                    require(reader.fieldnames and len(set(reader.fieldnames))==len(reader.fieldnames),'invalid catalog columns')
                    # Evidence locators use the accepted logical CSV-record
                    # enumeration; source stream cells use separate physical lines.
                    for line,row in enumerate(reader,2):
                        deadline_check(self.deadline)
                        require(None not in row and all(v is not None for v in row.values()) and row.get('Sex') == IDENTITY[0],
                                'malformed catalog row/sex')
                        key=tuple(row.get(k) for k in ('Date','City','Distance','Place'))
                        if key in hits:hits[key].add(row.get('ID'))
                        if row.get('ID')!=IDENTITY[1]:continue
                        require(row.get('Sex')==IDENTITY[0],'catalog identity sex mismatch')
                        obj={'csv_line':line,'full_row_sha256':a.hash_value(row),**{k:row.get(k) for k in ['ID','Sex','Skier','Nation','Birthday','Date','Season','Race','Distance','Place','Event','City','Country']}}
                        found[wanted_path,line]=obj;records.append(obj)
                finally:text.detach()
            self.witness_hashes[role]=item['sha256'];counts[wanted_path]=len(records)
            declared=[r for r in presence['catalog_identity_records'] if r['source_path']==wanted_path]
            require(len(declared)==1 and a.same(records,declared[0]['rows']),'complete catalog identity metadata differs')
        require(all(v=={IDENTITY[1]} for v in hits.values()),'catalog event/place identity not unique')
        for b in expected:
            row=found.get((b['accepted_source_path'],b['accepted_csv_line']))
            e=b['official_profile_event']
            require(row is not None and row['full_row_sha256']==b['accepted_full_row_sha256'] and row['ID']==IDENTITY[1]
                    and tuple(row[k] for k in ('Date','City','Distance','Place'))==tuple(e[k] for k in ('Date','City','Distance','Place_display')),
                    'profile/catalog source row binding mismatch')
        selected=self.policy['selected_source_row']
        prior=found.get(('elo/python/alpine/polars/excel365/ladies_chrono.csv',selected['csv_line']))
        require(prior is not None and prior['full_row_sha256']==selected['full_row_sha256']
                and prior['Date']==selected['date'] and int(prior['Season'])==selected['season']
                and int(prior['Race'])==selected['race'] and prior['Event']==selected['event']
                and prior['Distance']==selected['discipline']
                and selected['source_path']=='elo/python/alpine/polars/excel365/ladies_chrono.csv',
                'reconciliation selected primary metadata/source mismatch')
        native=direct['accepted_stored_row'];row=found.get(('elo/python/alpine/polars/excel365/ladies_chrono.csv',native['accepted_source_row']))
        require(row is not None and row['full_row_sha256']==direct['accepted_row_full_sha256']
                and all(row.get(k)==native[k] for k in ('ID','Skier','Nation','Place','Date','Race','Season','City','Country','Sex','Distance','Event')),
                'native final/catalog positive-place binding mismatch')
