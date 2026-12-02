"""Independent consumer enforcement of fa19 source selection; no rating math.

The observer sees the existing externally pinned, consumed prefix stream. It
retains bounded source signatures, never rating vectors or whole history rows.
"""
from collections import defaultdict
from datetime import date
from pathlib import Path

if __package__:
    from . import alpine_archive_authority as a
else:
    import alpine_archive_authority as a

AUTHORITY_SHA256 = 'fa19f481548b2e77eabe375791391e96c1ea80fa93bf3b39846a1f4f13e4b8e7'
DEPENDENCIES = ('complete_scope_policy', 'complete_stream_diagnostic', 'evidence_manifest',
                'personal_evidence_review', 'root_stream_policy', 'tie_evidence')
FILES = {'checkpoint_selection_policy', 'checkpoint_selection_proof',
         *('checkpoint_selection_' + n for n in DEPENDENCIES)}


class SelectionAuthorityError(ValueError):
    pass


def require(ok, message):
    if not ok:
        raise SelectionAuthorityError(message)


def exact_count(value, minimum=0):
    require(type(value) is int and value >= minimum, 'invalid selection authority count')
    return value


def unique(rows, key, label):
    require(isinstance(rows, list) and all(isinstance(x, dict) for x in rows), 'invalid selection ' + label)
    result = {key(r): r for r in rows}
    require(len(result) == len(rows), 'duplicate selection ' + label)
    return result


class SelectionAuthority:
    def __init__(self, paths, stream_policy, revision, streams, source_record, integer, source_path, histories, proof_file_sha256, reconciliation=None):
        require(FILES <= paths.keys(), 'missing fa19 selection authority/proof members')
        self.authority_sha256 = AUTHORITY_SHA256
        if reconciliation is not None:
            if __package__:
                from . import alpine_reconciliation_authority as recon
            else:
                import alpine_reconciliation_authority as recon
            require(isinstance(reconciliation, recon.ReconciliationAuthority)
                    and reconciliation.receipt['policy_sha256'] == recon.R_SHA,
                    'selection requires independently verified reconciliation')
            self.authority_sha256 = recon.T_SHA
        self.policy = a.pinned_json(paths['checkpoint_selection_policy'], self.authority_sha256, 'selection policy')
        p = self.policy
        require(p.get('schema_id') == ('nordicnumbers.alpine-scoped-checkpoint-selection-authority/v2' if reconciliation else 'nordicnumbers.alpine-scoped-checkpoint-selection-authority/v1')
                and p.get('issuer') == 'root' and p.get('status') == 'ADOPTED_FOR_REVIEWED_IMPLEMENTATION_ONLY'
                and all(p.get(k) is False for k in ('execution_released','state_vectors_or_rating_math_authorized','real_retry_or_cap_change_authorized')),
                'wrong fa19 selection authority role')
        self.dependency_hashes = {}; loaded = {}
        for name in DEPENDENCIES:
            data = paths['checkpoint_selection_' + name].read_bytes()
            h = a.hashlib.sha256(data).hexdigest()
            require(h == p[name]['sha256'], 'selection dependency byte binding mismatch: ' + name)
            self.dependency_hashes[name] = h
            if name != 'personal_evidence_review': loaded[name] = a.parse(data)
        require(a.same(loaded['root_stream_policy'], stream_policy), 'selection root17f authority mismatch')
        require(a.same(loaded['tie_evidence']['all_repeated_order_groups'], p['exact_authorized_superseded_tie_groups']), 'selection tie evidence mismatch')
        diag = loaded['complete_stream_diagnostic']['records']
        expected_diag = [{'sex':r['sex'],'canonical_athlete_id':r['canonical_athlete_id'],'stream':r['stream'],
                          'source_reference':r['root17f_bound_reference'],'root_identity_record_sha256':r['root17f_bound_identity_record_sha256'],
                          'root_cell_sha256':r['root17f_bound_cell_sha256']} for r in diag]
        if reconciliation is not None:
            r = reconciliation
            require(p['identity_reconciliation_policy']['sha256'] == r.receipt['policy_sha256']
                    and p['identity_reconciliation_metadata']['sha256'] == r.receipt['metadata_sha256'],
                    'selection reconciliation tuple mismatch')
            base = r.control_json('base_selector_policy')
            require(a.same(base['exact_authorized_superseded_tie_groups'], p['exact_authorized_superseded_tie_groups'])
                    and a.same(expected_diag, base['stream_reference_authority']), 'selection changed base1976/ties')
            from_metadata = r.metadata['stream_evidence_extension']
            record = next(x for x in stream_policy['records'] if a.key(x) == a.key(from_metadata))
            cells = {c['stream']:c for c in record['cells']}
            expected_diag += [{'sex':from_metadata['sex'], 'canonical_athlete_id':from_metadata['canonical_athlete_id'],
                               'stream':c['stream'], 'source_reference':c['latest_accepted_stream_participation'],
                               'root_identity_record_sha256':record['identity_evidence_record_sha256'],
                               'root_cell_sha256':cells[c['stream']]['source_cell_evidence_sha256']}
                              for c in from_metadata['cells']]
            expected_diag.sort(key=lambda x:(x['sex'],x['canonical_athlete_id'],x['stream']))
        require(a.same(expected_diag,p['stream_reference_authority']), 'selection stream diagnostic mismatch')
        self.approved = unique(stream_policy['records'], a.key, 'root17f keys')
        require(len(self.approved) == exact_count(p['selected_primary_identities'],1), 'selection scoped key count mismatch')
        self.ties = unique(p['exact_authorized_superseded_tie_groups'],lambda g:(*a.key(g),tuple(g['order'])),'tie groups')
        require(len(self.ties) == exact_count(p['expected_group_count']), 'selection tie group count mismatch')
        self.refs = unique(p['stream_reference_authority'],lambda r:(*a.key(r),r['stream']),'stream references')
        require(set(self.refs) == {(*k,s) for k in self.approved for s in streams}
                and len(self.refs) == exact_count(p['expected_stream_reference_count']), 'selection stream membership mismatch')
        inputs = unique(p['primary_inputs'],lambda r:r['sex'],'primary inputs')
        require(set(inputs) == {'M','L'} and all(inputs[s]['path'] == source_path(s) and inputs[s]['sha256'] == histories[s] for s in inputs), 'selection primary binding mismatch')
        proof_bytes = paths['checkpoint_selection_proof'].read_bytes()
        require(isinstance(proof_file_sha256,str) and len(proof_file_sha256)==64 and a.hashlib.sha256(proof_bytes).hexdigest()==proof_file_sha256, 'selection proof consumed-byte binding mismatch')
        self.proof_file_sha256 = proof_file_sha256
        self.saved_proof = a.parse(proof_bytes)
        self.revision,self.streams,self.source_record,self.integer,self.source_path = revision,streams,source_record,integer,source_path
        self.groups = defaultdict(lambda:defaultdict(list)); self.updates = {}; self.lines=set();self.count=0
        self.limit = exact_count(p['expected_complete_scoped_prefix_rows'],1)
        self.receipt = None

    def observe(self, sex, row, line, raw):
        key = sex,row.get('ID')
        if key not in self.approved:return
        require(type(line) is int and line>1 and (sex,line) not in self.lines, 'selection physical line invalid/duplicate')
        self.lines.add((sex,line));self.count+=1
        require(self.count<=self.limit,'selection scoped prefix row bound exceeded')
        try:
            valid_date = isinstance(row.get('Date'),str) and date.fromisoformat(row['Date']).isoformat()==row['Date']
        except ValueError:
            valid_date = False
        require(row.get('Sex') == sex and valid_date, 'selection source sex/date mismatch')
        order = row['Date'],self.integer(row['Season']),self.integer(row['Race'])
        require(0<order[1]<2027,'selection prefix season mismatch')
        ref = self.source_record(row,line,self.revision,self.source_path(sex))
        member = {'reference':ref,'raw_sha256':a.hashlib.sha256(raw).hexdigest(),
                  'without_Event_sha256':a.hash_value({k:v for k,v in row.items() if k!='Event'}),
                  'name':row.get('Skier'),'nation':row.get('Nation'),'place_raw':row.get('Place')}
        self.groups[key][order].append(member)
        if row['Event']!='Offseason':
            for stream,disciplines in self.streams.items():
                if disciplines is None or row['Distance'] in disciplines:
                    k=(*key,stream)
                    candidate=(*order,line)
                    if k not in self.updates or candidate>self.updates[k][0]:self.updates[k]=(candidate,ref)

    @staticmethod
    def row_metadata(key, member):
        ref=member['reference']
        return {'sex':key[0],'canonical_athlete_id':key[1], 'csv_line':ref['csv_line'],'source_path':ref['source_path'],
                'full_row_object_sha256':ref['full_row_sha256'],'raw_csv_record_sha256':member['raw_sha256'],
                **{k:ref[k] for k in ('date','season','race','event','discipline')},
                **{k:member[k] for k in ('name','nation','place_raw')}}

    def finish(self):
        require(self.count==self.limit and set(self.groups)==set(self.approved), 'selection complete scoped prefix membership mismatch')
        seen=set();records=[];mismatches=0
        for key,p in sorted(self.approved.items()):
            groups=self.groups[key];maximum=max(groups);finals=groups[maximum]
            require(len(finals)==1,'selection final multiplicity (including identical rows)')
            chosen=finals[0]
            require(a.same(chosen['reference'],p['selected_row']),'selection unique final root17f binding mismatch')
            for order,members in groups.items():
                if len(members)<2:continue
                tk=(*key,order)
                require(tk in self.ties,'selection unlisted earlier tie')
                expected=self.ties[tk];actual=sorted(members,key=lambda m:m['reference']['csv_line'])
                require(order<maximum and len(actual)==len(expected['rows'])==2,'selection authorized tie must be two-row and superseded')
                require(len({m['without_Event_sha256'] for m in actual})==1,'selection substantive non-Event tie difference')
                values=[{'csv_line':m['reference']['csv_line'],'raw_value':m['reference']['event']} for m in actual]
                require(len({v['raw_value'] for v in values})==2 and a.same(expected['differing_fields'],{'Event':values}), 'selection Event labels/lines mismatch')
                for got,want in zip(actual,sorted(expected['rows'],key=lambda r:r['csv_line'])):
                    meta=self.row_metadata(key,got)
                    require(all(k in meta and a.same(meta[k],v) for k,v in want.items()),'selection tie raw/full row/line authority mismatch')
                meta=self.row_metadata(key,chosen)
                require(all(k in meta and a.same(meta[k],v) for k,v in expected['ultimate_selected_metadata'].items()),'selection superseding ultimate source mismatch')
                seen.add(tk)
            stream_refs={}
            pc={c['stream']:c for c in p['cells']}
            for stream in self.streams:
                k=(*key,stream);ref=self.updates[k][1] if k in self.updates else None;authority=self.refs[k]
                require(a.same(authority['source_reference'],ref) and authority['root_identity_record_sha256']==p['identity_evidence_record_sha256']
                        and authority['root_cell_sha256']==pc[stream]['source_cell_evidence_sha256'], 'selection LAST/null stream reference/root17f proof mismatch')
                if k in self.updates:
                    maxorder=self.updates[k][0][:3]
                    qualifying=[m for m in groups[maxorder] if m['reference']['event']!='Offseason'
                                and (self.streams[stream] is None or m['reference']['discipline'] in self.streams[stream])]
                    if len(qualifying)>1:mismatches+=1
                stream_refs[stream]=ref
            records.append({'sex':key[0],'canonical_athlete_id':key[1],'selected_source':chosen['reference'],
                            'selected_raw_record_sha256':chosen['raw_sha256'],'stream_references':stream_refs})
        require(seen==set(self.ties),'selection missing authorized earlier groups')
        if 'expected_first_last_mismatch_count' in self.policy:
            require(mismatches==exact_count(self.policy['expected_first_last_mismatch_count']), 'selection FIRST/LAST diagnostic count mismatch')
        proof={'schema_id':'nordicnumbers.alpine-checkpoint-selection-proof/v1','authority_sha256':self.authority_sha256,
               'scoped_prefix_rows':self.count,'tie_groups':len(seen),'records':records}
        require(a.same(self.saved_proof,proof),'saved selection proof differs from independently consumed prefix')
        self.receipt={'schema_version':'nordicnumbers.alpine-selection-consumer-authority/v1','authority_sha256':self.authority_sha256,
                      'dependency_sha256':self.dependency_hashes,'proof_file_sha256':self.proof_file_sha256,'proof_sha256':a.hash_value(proof),'scoped_prefix_rows':self.count,
                      'tie_groups':len(seen),'selected_keys':len(records),'stream_references':len(self.refs),'first_last_mismatches':mismatches,
                      'semantic_validation':True,'consumer_sha256':a.file_hash(Path(__file__)),'state_or_rating_math':False}
        self.groups.clear();self.lines.clear();self.updates.clear()
        return self.receipt
