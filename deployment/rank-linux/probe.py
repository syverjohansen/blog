"""Manual synthetic capability probe. Import and ordinary CI never provision/run it."""
from __future__ import annotations
import argparse
import errno
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import pwd
import re
import shutil
import stat
import subprocess
import sys
import time

BACKEND_SHA = '53528ddf8929deae19f6889ebe13c1c20824ed45004880d78be21473f69ca725'
PROVISION_SHA = '57fc697386d27b6d6aef4f746dc64e4c4beb8049fdb9b0a9c3c2abe72f3205e2'
CASES = ('basic','process_refusal','thread_refusal','memory','output','deadline','early_exit','r_startup')
R_VERSION = 'R version 4.5.1 (2025-06-13)'


def source_root(): return Path(__file__).resolve().parents[2]
def digest(raw): return hashlib.sha256(raw).hexdigest()
def load(path,name):
    spec=importlib.util.spec_from_file_location(name,path);module=importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module);return module


def release_gate(source_revision, claimed_revision, approved_revision, ref, workflow_ref, repository):
    """External environment variable is an approval input; caller claim alone never suffices."""
    if not re.fullmatch(r'[0-9a-f]{40}',source_revision or ''):raise ValueError('source revision missing')
    if repository!='syverjohansen/blog':raise ValueError('approved repository required')
    expected=repository+'/.github/workflows/rank-linux-capability-probe.yml@refs/heads/main'
    if ref!='refs/heads/main' or workflow_ref!=expected:raise ValueError('actual main workflow/ref required')
    if source_revision!=claimed_revision or source_revision!=approved_revision:
        raise ValueError('externally approved exact revision missing or mismatched')


def protected_directory(path):
    """Validate BEFORE any mkdir/write/import; no symlink or sticky-parent exception."""
    path=Path(path)
    if not path.is_absolute():raise ValueError('absolute protected directory required')
    for item in reversed([path,*path.parents]):
        st=item.lstat()
        if not stat.S_ISDIR(st.st_mode) or st.st_uid!=0 or st.st_mode&0o022:
            raise ValueError('untrusted directory ancestry')
    if path!=path.resolve():raise ValueError('noncanonical protected directory')
    return identity(path,0)


def identity(path, uid):
    flags=os.O_RDONLY|os.O_DIRECTORY|os.O_NOFOLLOW|os.O_CLOEXEC
    fd=os.open(path,flags)
    try:
        st=os.fstat(fd)
        if not stat.S_ISDIR(st.st_mode) or st.st_uid!=uid:raise ValueError('directory identity mismatch')
        return {'device':st.st_dev,'inode':st.st_ino,'uid':st.st_uid,'mode':stat.S_IMODE(st.st_mode)}
    finally:os.close(fd)


def new_directory(parent,name,mode=0o755):
    protected_directory(parent)
    fd=os.open(parent,os.O_RDONLY|os.O_DIRECTORY|os.O_NOFOLLOW|os.O_CLOEXEC)
    try:os.mkdir(name,mode,dir_fd=fd)
    finally:os.close(fd)
    path=parent/name
    result=protected_directory(path)
    if result['mode']!=mode:raise ValueError('exclusive directory mode mismatch')
    return path,result


def stage_sources(original,label):
    parent=Path('/srv');protected_directory(parent)
    root,root_id=new_directory(parent,'daehl-rank-probe-'+label)
    stage,_=new_directory(root,'source')
    for directory in ['pipelines','deployment'] :new_directory(stage,directory)
    new_directory(stage/'deployment','rank-linux')
    acquired={}
    for name in ['pipelines/rank_linux_envelope.py','deployment/rank-linux/provision-envelope.py','deployment/rank-linux/probe.py']:
        raw=(original/name).read_bytes();target=stage/name
        protected_directory(target.parent)
        fd=os.open(target,os.O_WRONLY|os.O_CREAT|os.O_EXCL|os.O_NOFOLLOW,0o644)
        with os.fdopen(fd,'wb') as stream:
            stream.write(raw);stream.flush();os.fsync(stream.fileno());st=os.fstat(stream.fileno())
        acquired[name]={'device':st.st_dev,'inode':st.st_ino,'sha256':digest(raw)}
    raw=R_TOY.encode();target=stage/'toy.R'
    fd=os.open(target,os.O_WRONLY|os.O_CREAT|os.O_EXCL|os.O_NOFOLLOW,0o644)
    with os.fdopen(fd,'wb') as stream:
        stream.write(raw);stream.flush();os.fsync(stream.fileno());st=os.fstat(stream.fileno())
    acquired['toy.R']={'device':st.st_dev,'inode':st.st_ino,'sha256':digest(raw)}
    authenticate(stage)
    if identity(root,0)!=root_id:raise ValueError('staging root identity changed')
    for name,pin in acquired.items():verify_staged(stage/name,pin)
    return root,stage,acquired


def verify_staged(path,pin):
    protected_directory(path.parent)
    fd=os.open(path,os.O_RDONLY|os.O_NOFOLLOW)
    with os.fdopen(fd,'rb') as stream:
        before=os.fstat(stream.fileno());raw=stream.read(131073);after=os.fstat(stream.fileno())
    if not stat.S_ISREG(before.st_mode) or before.st_uid!=0 or before.st_nlink!=1 or before.st_mode&0o022:
        raise ValueError('untrusted staged source')
    if (before.st_dev,before.st_ino)!=(pin['device'],pin['inode']) or len(raw)>131072 or digest(raw)!=pin['sha256']:
        raise ValueError('staged source binding mismatch')
    if (before.st_size,before.st_mtime_ns)!=(after.st_size,after.st_mtime_ns):raise ValueError('staged source changed')


def load_staged(stage,name,module,pins):
    verify_staged(stage/name,pins[name])
    return load(stage/name,module)


def authenticate(root):
    for name,expected in [('pipelines/rank_linux_envelope.py',BACKEND_SHA),
                          ('deployment/rank-linux/provision-envelope.py',PROVISION_SHA)]:
        if digest((root/name).read_bytes())!=expected:raise ValueError('reviewed source pin mismatch')


def verify_child(output):
    """Internal child CLI also fails closed; no unbounded standalone memory/output probe."""
    import resource
    if sys.platform!='linux' or os.getuid()==0:raise RuntimeError('confined Linux worker required')
    if resource.getrlimit(resource.RLIMIT_FSIZE)!=(8*1024**2-4096,)*2:raise RuntimeError('hard file limit missing')
    unified=[line[3:] for line in Path('/proc/self/cgroup').read_text().splitlines() if line.startswith('0::')]
    if len(unified)!=1 or not unified[0].split('/')[-1].startswith('daehl-rank-probe-'):raise RuntimeError('probe cgroup membership missing')
    group=Path('/sys/fs/cgroup')/unified[0].lstrip('/')
    if (group/'pids.max').read_text().strip()!='1' or (group/'memory.max').read_text().strip()!=str(1024**3):raise RuntimeError('kernel limits missing')
    if (group/'cgroup.procs').read_text().split()!=[str(os.getpid())]:raise RuntimeError('not sole kernel task')
    status=dict(line.split(':',1) for line in Path('/proc/self/status').read_text().splitlines() if ':' in line)
    if status.get('NoNewPrivs','').strip()!='1' or status.get('Seccomp','').strip()!='2' or len(os.sched_getaffinity(0))!=1:raise RuntimeError('worker sandbox missing')
    v=os.statvfs(output)
    if not 0<v.f_files<=16 or v.f_blocks*v.f_frsize>128*1024**2:raise RuntimeError('output quota missing')


def child(case, output):
    """Only synthetic files/processes; executed solely by the kernel-confined worker."""
    output=Path(output);answer={'fixture':case,'ok':False}
    if case in {'basic','early_exit'}:answer['ok']=True
    elif case=='process_refusal':
        try:
            pid=os.fork()
            if pid==0:
                os.setsid();time.sleep(30);os._exit(0)
            answer['unexpected_child_pid']=pid
        except OSError as error:answer['ok']=error.errno==errno.EAGAIN
    elif case=='thread_refusal':
        import threading
        thread=threading.Thread(target=lambda:time.sleep(.1))
        try:thread.start();thread.join()
        except RuntimeError:answer['ok']=True
    elif case=='memory':
        blocks=[]
        while True:blocks.append(bytearray(16*1024**2)) # Kernel OOM is expected before >1GiB.
    elif case=='output':
        limit=8*1024**2-4096;refused=False;sparse=False;alias=False
        try:
            with (output/'burst').open('wb') as stream:stream.write(b'x'*(limit+4096))
        except OSError as error:refused=error.errno==errno.EFBIG
        try:
            with (output/'sparse').open('wb') as stream:stream.truncate(limit+1)
        except OSError as error:sparse=error.errno==errno.EFBIG
        try:os.link(output/'burst',output/'alias')
        except OSError as error:alias=error.errno in {errno.EPERM,errno.EACCES}
        # Test inode exhaustion without allocating more memory than one bounded chunk.
        no_space=False
        for i in range(17):
            try:
                with (output/('payload-'+str(i))).open('wb') as stream:stream.write(b'x'*limit)
            except OSError as error:
                no_space=error.errno==errno.ENOSPC;break
        answer.update(ok=refused and sparse and alias and no_space,filesize_refused=refused,
                      sparse_refused=sparse,hardlink_refused=alias,inode_refused=no_space)
    elif case=='deadline':time.sleep(30)
    else:raise ValueError('unknown synthetic child')
    print(json.dumps(answer),flush=True)


def evaluate(case, result, payload, before, before_pids=0):
    """Pure verdict; cleanup/return-code evidence is never substituted with a success label."""
    if result.get('cleanup_verified_empty') is not True:return False
    if case=='memory':
        events=dict(line.split() for line in result['kernel_stats']['memory_events'].splitlines())
        return result['returncode']!=0 and int(events.get('oom_kill','0'))>before
    if case=='deadline':return result['termination_reason']=='shared_wall_deadline' and result['returncode']!=0
    if result['returncode']!=0 or result['termination_reason'] is not None:return False
    if case in {'process_refusal','thread_refusal'}:
        events=dict(line.split() for line in result['kernel_stats']['pids_events'].splitlines())
        if int(events.get('max','0'))<=before_pids:return False
    if case=='r_startup':return 'R_PROBE_OK' in payload and R_VERSION in payload
    try:value=json.loads(payload.strip().splitlines()[-1])
    except (ValueError,IndexError):return False
    return value.get('fixture')==case and value.get('ok') is True


def r_layout(output, uid, gid):
    for name in ['runtime','scoring','tmp']:(output/name).mkdir(mode=0o700);os.chown(output/name,uid,gid)
    for name in ['runtime/history.csv','runtime/elevation.csv','scoring/labels.json',
                 'runtime/production.R','runtime/parameters.R','runtime/request.json','prepared.json','ledger.jsonl']:
        (output/name).write_bytes(b'synthetic only\n');(output/name).chmod(0o400)


R_TOY = '''stopifnot(dir.exists(tempdir()))
root <- Sys.getenv("PROBE_OUTPUT")
writeBin(as.raw(1),file.path(root,"runtime","fit-placeholder"))
x <- gzfile(file.path(root,"runtime","result-placeholder.gz"),"wb")
writeLines("synthetic only",x);close(x)
cat("R_PROBE_OK\\n");cat(R.version.string,"\\n")
'''


def output_mount_id(output):
    matches=[int(line.split()[0]) for line in Path('/proc/self/mountinfo').read_text().splitlines()
             if line.split()[4]==str(output)]
    if len(matches)!=1:raise ValueError('exact acquired mount required')
    return matches[0]


def acquire_resources(group,output,state,config,uid):
    """Only a SUCCESSFUL reviewed provision call can supply this acquisition receipt."""
    protected_directory(group.parent);protected_directory(output.parent);protected_directory(config.parent)
    fd=os.open(config,os.O_RDONLY|os.O_NOFOLLOW)
    with os.fdopen(fd,'rb') as stream:
        st=os.fstat(stream.fileno());raw=stream.read(65537)
    if st.st_uid!=0 or st.st_mode&0o022 or st.st_nlink!=1 or not stat.S_ISREG(st.st_mode) or len(raw)>65536:
        raise ValueError('untrusted provision receipt')
    value=json.loads(raw)
    if value['cgroup']!=str(group) or value['output']!=str(output) or value['state_directory']!=str(state) or value['worker_uid']!=uid:
        raise ValueError('provision scope mismatch')
    cg=identity(group,0);out=identity(output,uid);control=protected_directory(state);mount=output_mount_id(output)
    if cg['mode']!=0o755 or out['mode']!=0o700 or control['mode']!=0o700:raise ValueError('provision modes mismatch')
    if (cg['device'],cg['inode'])!=(value['cgroup_dev'],value['cgroup_ino']) or (out['device'],out['inode'])!=(value['output_dev'],value['output_ino']) or mount!=value['output_mount_id']:
        raise ValueError('provision object receipt mismatch')
    return {'cgroup':cg,'output':out,'state':control,'mount_id':mount,'config_sha256':digest(raw)}


def cleanup(group,output,acquired,backend):
    """No exists/ismount ownership inference; unknown partial setup is retained as HOLD."""
    if acquired is None:raise RuntimeError('unowned partial setup HOLD; no kill/unmount')
    protected_directory(group.parent);protected_directory(output.parent)
    if identity(group,0)!=acquired['cgroup'] or identity(output,acquired['output']['uid'])!=acquired['output'] or output_mount_id(output)!=acquired['mount_id']:
        raise RuntimeError('acquired resource identity changed; cleanup HOLD')
    if backend is not None:backend.cleanup();backend.close()
    else:
        (group/'cgroup.kill').write_text('1')
        deadline=time.monotonic()+2
        while time.monotonic()<deadline:
            if not (group/'cgroup.procs').read_text().strip() and dict(line.split() for line in (group/'cgroup.events').read_text().splitlines()).get('populated')=='0':break
            time.sleep(.01)
        if (group/'cgroup.procs').read_text().strip() or dict(line.split() for line in (group/'cgroup.events').read_text().splitlines()).get('populated')!='0':raise RuntimeError('unverified cgroup cleanup')
    # No worker remains. Recheck immediately before normal exact-mount unmount.
    if identity(output,acquired['output']['uid'])!=acquired['output'] or output_mount_id(output)!=acquired['mount_id']:
        raise RuntimeError('acquired mount changed; no unmount')
    subprocess.run(['/usr/bin/umount',str(output)],check=True,timeout=5)
    if identity(group,0)!=acquired['cgroup']:raise RuntimeError('acquired cgroup changed; no removal')
    group.rmdir()
    # Underlying mountpoint inode was not acquired before mount: deliberately retain it.


def run_case(case, root, stage, api, provision, uid, cpu, deadline):
    group=Path('/sys/fs/cgroup')/('daehl-rank-probe-'+root.name+'-'+case)
    output=root/(case+'-output');state=root/(case+'-state');config=root/(case+'.json')
    backend=None;acquired=None;provision_invoked=False;record={'case':case,'status':'failed','cleanup_verified':False}
    try:
        if time.monotonic()>=deadline:raise TimeoutError('shared probe deadline')
        if any(path.exists() for path in [group,output,state,config]):raise ValueError('preexisting probe paths; untouched')
        available=set((Path('/sys/fs/cgroup')/'cgroup.subtree_control').read_text().split())
        record['required_controllers']=['cpu','cpuset','memory','pids']
        record['missing_controllers']=sorted(set(record['required_controllers'])-available)
        if record['missing_controllers']:raise api.UnsupportedEnvelope('pre-enabled controller missing')
        record['stage']='provision'
        provision_invoked=True
        provision(Path('/sys/fs/cgroup'),group,output,state,uid,cpu,config)
        acquired=acquire_resources(group,output,state,config,uid)
        record['acquired_resource_identities']=acquired
        record['stage']='backend_validation'
        backend=api.LinuxEnvelope.from_file(config,acquired['config_sha256'])
        record['landlock_abi']=backend.abi
        before=int(dict(line.split() for line in backend.read('memory.events').splitlines()).get('oom_kill','0'))
        before_pids=int(dict(line.split() for line in backend.read('pids.events').splitlines()).get('max','0'))
        if case=='r_startup':r_layout(output,uid,pwd.getpwuid(uid).pw_gid)
        else:
            (output/'tmp').mkdir(mode=0o700);os.chown(output/'tmp',uid,pwd.getpwuid(uid).pw_gid)
        # The controller's log cannot exceed the same inherited per-file hard limit.
        import resource
        resource.setrlimit(resource.RLIMIT_FSIZE,(api.FILE_SIZE,api.FILE_SIZE))
        log_path=output/'probe.log'
        with log_path.open('xb') as log:
            command=[sys.executable,'-B',str(stage/'deployment/rank-linux/probe.py'),'--child',case,str(output)]
            if case=='r_startup':
                exe=shutil.which('Rscript',path='/usr/bin:/bin')
                if exe is None:raise api.UnsupportedEnvelope('Rscript unavailable')
                command=[str(Path(exe).resolve()),'--vanilla',str(stage/'toy.R')]
            env={'PATH':'/usr/bin:/bin','LANG':'C','TMPDIR':str(output/'tmp'),'PROBE_OUTPUT':str(output),
                 'PYTHONDONTWRITEBYTECODE':'1',**{k:'1' for k in ['OMP_NUM_THREADS','OPENBLAS_NUM_THREADS','MKL_NUM_THREADS','VECLIB_MAXIMUM_THREADS','NUMEXPR_NUM_THREADS']}}
            record['stage']='synthetic_workload'
            result=api.run_phase(command,log,backend,env,deadline=min(deadline,time.monotonic()+(1 if case=='deadline' else 20)),cwd=stage)
        with log_path.open('rb') as stream:raw=stream.read(65537)
        if len(raw)>65536:raise ValueError('synthetic log bound exceeded')
        record.update(status='passed' if evaluate(case,result,raw.decode(errors='replace'),before,before_pids) else 'incompatible',
                      resource=result,log_sha256=digest(raw),log_bytes=len(raw))
        if case=='output':
            stats=[path.lstat() for path in output.rglob('*') if path.is_file()]
            record['retained_logical_file_bytes']=sum(st.st_size for st in stats)
            record['all_files_within_hard_limit']=all(st.st_size<=api.FILE_SIZE for st in stats)
            if not record['all_files_within_hard_limit'] or record['retained_logical_file_bytes']>api.OUTPUT-65536:record['status']='incompatible'
        if case=='r_startup':
            record['requires_exact_R_version']=R_VERSION
            record['observed_R_version']=next((line[:160] for line in raw.decode(errors='replace').splitlines() if line.startswith('R version ')),None)
    except (Exception,SystemExit) as error:
        record.update(status='incompatible',error_type=type(error).__name__)
        if isinstance(error,(RuntimeError,SystemExit)):record['reason']=str(error)[:240]
    finally:
        if acquired is not None:
            try:
                cleanup(group,output,acquired,backend)
                record.update(cleanup_verified=True,cleanup_status='acquired_mount_unmounted_cgroup_removed',underlying_mountpoint_retained=True)
            except Exception as error:record.update(status='failed',cleanup_error_type=type(error).__name__,cleanup_verified=False)
        elif provision_invoked:
            record.update(cleanup_verified=False,cleanup_status='unowned_partial_setup_HOLD_no_cleanup')
        else:record.update(cleanup_verified=None,cleanup_status='not_acquired_no_cleanup')

    return record


def write_report(root, report):
    raw=(json.dumps(report,indent=2)+'\n').encode()
    if len(raw)>65536:raise ValueError('synthetic metadata report bound')
    temporary=root/'report.new';temporary.write_bytes(raw);temporary.replace(root/'report.json')


def main(args=None):
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--execute-synthetic',action='store_true');parser.add_argument('--run-label')
    parser.add_argument('--source-revision');parser.add_argument('--child',nargs=2)
    parser.add_argument('--check-release',action='store_true')
    for name in ['claimed-revision','approved-revision','ref','workflow-ref','repository']:parser.add_argument('--'+name)
    a=parser.parse_args(args)
    if a.child:verify_child(a.child[1]);child(*a.child);return 0
    if a.check_release:
        release_gate(a.source_revision,a.claimed_revision,a.approved_revision,a.ref,a.workflow_ref,a.repository)
        return 0
    if not a.execute_synthetic:parser.error('manual synthetic execution release required')
    if sys.platform!='linux' or os.geteuid()!=0:raise SystemExit('explicit Linux root controller required')
    if not re.fullmatch(r'[0-9]+-[0-9]+',a.run_label or '') or not re.fullmatch('[0-9a-f]{40}',a.source_revision or ''):
        raise SystemExit('exact run/revision metadata required')
    release_gate(a.source_revision,a.claimed_revision,a.approved_revision,a.ref,a.workflow_ref,a.repository)
    original=source_root();authenticate(original)
    os.umask(0o022)
    protected_directory(Path('/srv'))
    root,stage,staged=stage_sources(original,a.run_label)
    api=load_staged(stage,'pipelines/rank_linux_envelope.py','rank_probe_backend',staged)
    helper=load_staged(stage,'deployment/rank-linux/provision-envelope.py','rank_probe_provision',staged)
    records=[];started=time.monotonic();deadline=started+300
    report={'schema_id':'nordicnumbers.rank-linux-capability-probe/v1','synthetic_only':True,
            'source_revision':a.source_revision,'externally_approved_revision':a.approved_revision,
            'required_protected_environment':'rank-linux-probe','environment_policy_verified_by_driver':False,
            'staged_source_files':staged,'backend_sha256':BACKEND_SHA,'provision_sha256':PROVISION_SHA,
            'fits':0,'model_data_inputs':0,'provider_calls':0,'cases':records,'kernel_compatible':False,
            'production_runtime_verified':False,'input_or_compute_authority':False}
    write_report(root,report)
    try:
        worker=pwd.getpwnam('nobody');cpu=min(os.sched_getaffinity(0))
        if worker.pw_uid<=0 or worker.pw_gid<=0:raise ValueError('existing nonroot worker required')
        report.update(worker_uid=worker.pw_uid,worker_gid=worker.pw_gid,cpu=cpu)
        for case in CASES:
            records.append({'case':case,'status':'starting','cleanup_verified':None});write_report(root,report)
            record=run_case(case,root,stage,api,helper.provision,worker.pw_uid,cpu,deadline);records[-1]=record
            write_report(root,report)
            if record['status']!='passed':break # No retries/alternate host/configuration.
        report['kernel_compatible']=len(records)==len(CASES) and all(r['status']=='passed' for r in records)
    except (Exception,SystemExit) as error:report['error_type']=type(error).__name__
    report['wall_seconds']=time.monotonic()-started
    write_report(root,report)
    print('Synthetic capability report retained; no model/data/compute authority created.')
    return 0 if report['kernel_compatible'] else 2

if __name__=='__main__':sys.exit(main())
