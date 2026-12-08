"""Explicit Linux kernel envelope. No provisioning, privilege escalation or probes on import."""
from __future__ import annotations
import ctypes
import errno
import hashlib
import json
import os
from pathlib import Path
import platform
import resource
import stat
import subprocess
import sys
import time
import threading

MEMORY = 1024**3
OUTPUT = 128*1024**2
FILE_SIZE = 8*1024**2 - 4096 # Leave64KiB total for the root-only reservation/control output.
INODES = 16
SCHEMA = 'nordicnumbers.rank-linux-envelope/v1'


class UnsupportedEnvelope(RuntimeError): pass
class CleanupFailure(RuntimeError): pass


def require(test, message):
    if not test: raise UnsupportedEnvelope(message)


def trusted_root_path(path, *, include_leaf=False):
    """No writable ancestor can relocate a pinned source/control/mount path."""
    path=Path(path)
    require(path.is_absolute() and path==path.resolve(),'canonical root-controlled path required')
    chain=[path,*path.parents] if include_leaf else list(path.parents)
    for item in chain:
        st=item.lstat()
        require(stat.S_ISDIR(st.st_mode) and st.st_uid==0 and not st.st_mode&0o022,
                'root-owned non-writable ancestors required (sticky parents unsupported)')


def bounded_text(path, limit=8192):
    with open(path,'rb') as stream: raw=stream.read(limit+1)
    require(len(raw)<=limit,'kernel metadata bound')
    return raw.decode().strip()


def mounts(text):
    result=[]
    for line in text.splitlines():
        before,after=line.split(' - ',1);left=before.split();right=after.split()
        # Provisioning forbids whitespace/backslash paths; do not decode/guess mounts.
        result.append({'id':int(left[0]),'path':left[4],'fstype':right[0],'options':set(right[2].split(','))|set(left[5].split(','))})
    return result


def landlock_abi():
    require(platform.machine() in {'x86_64','aarch64'},'unreviewed Linux architecture')
    libc=ctypes.CDLL(None,use_errno=True)
    value=libc.syscall(444,0,0,1) # LANDLOCK_CREATE_RULESET_VERSION, read-only capability query.
    require(value>=3,'Landlock ABI>=3 with truncate handling is required')
    return value


def _checked(result, message):
    if result<0: raise OSError(ctypes.get_errno(),message)
    return result


def restrict_files(output, abi):
    """Deny filesystem mutation everywhere except the quota mount; no symlink creation."""
    libc=ctypes.CDLL(None,use_errno=True)
    # Landlock uapi: write/remove/create/refer/truncate; all reads remain unhandled.
    handled=sum(1<<n for n in [1,4,5,6,7,8,9,10,11,12,13,14])
    if abi>=5: handled|=1<<15 # Device ioctls handled/denied as well.
    allowed=sum(1<<n for n in [1,4,5,7,8,13,14])
    class Ruleset(ctypes.Structure): _fields_=[('handled_access_fs',ctypes.c_uint64)]
    class Beneath(ctypes.Structure):
        _pack_=1
        _fields_=[('allowed_access',ctypes.c_uint64),('parent_fd',ctypes.c_int32)]
    rule=Ruleset(handled)
    fd=_checked(libc.syscall(444,ctypes.byref(rule),ctypes.sizeof(rule),0),'landlock_create_ruleset')
    directory=os.open(output,os.O_PATH|os.O_DIRECTORY|os.O_CLOEXEC)
    try:
        beneath=Beneath(allowed,directory)
        _checked(libc.syscall(445,fd,1,ctypes.byref(beneath),0),'landlock_add_rule')
        _checked(libc.syscall(446,fd,0),'landlock_restrict_self')
    finally: os.close(directory);os.close(fd)


def restrict_syscalls():
    """No hardlink aliasing or namespace/mount/control escape after exec."""
    machine=platform.machine()
    table={
      'x86_64':(0xc000003e,[86,265,88,266,165,166,272,308,155,304,16,101,311,321,428,429,430,431,432,433,442]),
      'aarch64':(0xc00000b7,[37,36,40,39,97,268,41,265,29,117,271,280,428,429,430,431,432,433,442])}
    require(machine in table,'unsupported seccomp architecture')
    arch,denied=table[machine]
    # Classic BPF: verify audit arch; reject x32; deny listed syscalls with EPERM.
    code=[(0x20,0,0,4),(0x15,1,0,arch),(0x06,0,0,0x80000000),(0x20,0,0,0)]
    if machine=='x86_64':code.extend([(0x45,0,1,0x40000000),(0x06,0,0,0x80000000)])
    for number in denied:code.extend([(0x15,0,1,number),(0x06,0,0,0x00050000|errno.EPERM)])
    code.append((0x06,0,0,0x7fff0000))
    class Filter(ctypes.Structure): _fields_=[('code',ctypes.c_ushort),('jt',ctypes.c_ubyte),('jf',ctypes.c_ubyte),('k',ctypes.c_uint32)]
    class Program(ctypes.Structure): _fields_=[('len',ctypes.c_ushort),('filter',ctypes.POINTER(Filter))]
    array=(Filter*len(code))(*(Filter(*x) for x in code));program=Program(len(code),array)
    libc=ctypes.CDLL(None,use_errno=True)
    _checked(libc.prctl(22,2,ctypes.byref(program),0,0),'seccomp filter')


class LinuxEnvelope:
    @classmethod
    def from_file(cls, path, expected_sha):
        require(sys.platform=='linux','Linux kernel envelope required before any input authority/data read')
        require(os.geteuid()==0,'root-provisioned controller required; no automatic privilege request')
        trusted_root_path(path)
        fd=os.open(path,os.O_RDONLY|os.O_NOFOLLOW)
        with os.fdopen(fd,'rb') as stream:
            st=os.fstat(stream.fileno());raw=stream.read(65537)
        require(st.st_uid==0 and not st.st_mode&0o022 and len(raw)<=65536,'untrusted backend metadata')
        require(hashlib.sha256(raw).hexdigest()==expected_sha,'backend metadata hash mismatch')
        return cls(json.loads(raw))

    def __init__(self, config, *, initial=True):
        # Fail before any model/cache/authority body on unsupported machines.
        require(sys.platform=='linux','Linux cgroup2/tmpfs/Landlock backend required; no fallback')
        require(os.geteuid()==0,'explicit root controller launch required; no automatic sudo')
        fields={'schema_id','worker_uid','worker_gid','cpu','cgroup','cgroup_dev','cgroup_ino',
                'output','output_dev','output_ino','output_mount_id','state_directory'}
        require(type(config) is dict and set(config)==fields and config['schema_id']==SCHEMA,'backend fieldset mismatch')
        require(all(type(config[k]) is int and config[k]>0 for k in ['worker_uid','worker_gid','cgroup_dev','cgroup_ino','output_dev','output_ino','output_mount_id']),'backend identities required')
        require(type(config['cpu']) is int and config['cpu']>=0,'one CPU required')
        self.config=config;self.output=Path(config['output']);self.cgroup=Path(config['cgroup'])
        for path in [self.output,self.cgroup,Path(config['state_directory'])]:
            require(path.is_absolute() and path==path.resolve() and not any(c.isspace() for c in str(path)),'canonical provisioned paths required')
        for path in [self.output,self.cgroup,Path(config['state_directory'])]:trusted_root_path(path)
        self.fd=os.open(self.cgroup,os.O_RDONLY|os.O_DIRECTORY|os.O_NOFOLLOW|os.O_CLOEXEC)
        try:
            self.abi=landlock_abi();self.check(initial=initial)
        except BaseException:self.close();raise

    def close(self):
        if self.fd is not None:os.close(self.fd);self.fd=None

    def read(self, name):
        fd=os.open(name,os.O_RDONLY|os.O_NOFOLLOW,dir_fd=self.fd)
        with os.fdopen(fd,'rb') as stream:raw=stream.read(8193)
        require(len(raw)<=8192,'cgroup metadata bound')
        return raw.decode().strip()

    def write(self, name, raw):
        fd=os.open(name,os.O_WRONLY|os.O_NOFOLLOW,dir_fd=self.fd)
        try:os.write(fd,raw)
        finally:os.close(fd)

    def check(self, *, initial=False):
        c=self.config;st=os.fstat(self.fd)
        require((st.st_dev,st.st_ino)==(c['cgroup_dev'],c['cgroup_ino']) and st.st_uid==0 and not st.st_mode&0o022,'cgroup root changed/untrusted')
        expected={'cgroup.type':'domain','memory.max':str(MEMORY),'memory.swap.max':'0',
                  'memory.oom.group':'1','pids.max':'1','cpuset.cpus.effective':str(c['cpu']),
                  'cpu.max':'100000 100000','cgroup.max.depth':'0','cgroup.max.descendants':'0'}
        for name,value in expected.items():
            s=os.stat(name,dir_fd=self.fd,follow_symlinks=False)
            require(s.st_uid==0 and not s.st_mode&0o022,'controller writable by workload')
            require(self.read(name)==value,'effective kernel limit mismatch: '+name)
        require(dict(line.split() for line in self.read('cgroup.events').splitlines()).get('populated')=='0' if initial else True,'backend already populated')
        for name in ['cgroup.kill','memory.peak','memory.current','memory.events','pids.events']:
            require(os.stat(name,dir_fd=self.fd,follow_symlinks=False).st_uid==0,'kernel cleanup/stats interface missing')
        require(int(self.read('memory.peak'))>=0 and int(self.read('memory.current'))>=0,'kernel peak accounting unavailable')
        entries=mounts(bounded_text('/proc/self/mountinfo',1024*1024))
        require(any(x['fstype']=='cgroup2' and (str(self.cgroup)==x['path'] or str(self.cgroup).startswith(x['path']+'/')) for x in entries),'not cgroup v2')
        matches=[x for x in entries if x['path']==str(self.output)]
        require(len(matches)==1 and matches[0]['fstype']=='tmpfs' and matches[0]['id']==c['output_mount_id'],'dedicated tmpfs mount required')
        require({'nosuid','nodev'}<=matches[0]['options'],'private mount nosuid/nodev required')
        s=self.output.lstat();v=os.statvfs(self.output)
        require((s.st_dev,s.st_ino)==(c['output_dev'],c['output_ino']) and s.st_uid==c['worker_uid'] and stat.S_IMODE(s.st_mode)==0o700,'private mount identity changed')
        require(0<v.f_files<=INODES and v.f_blocks*v.f_frsize<=OUTPUT,'kernel filesystem/inode cap missing')
        if initial:require(not list(self.output.iterdir()),'fresh empty output mount required')
        state=Path(c['state_directory']).lstat()
        require(stat.S_ISDIR(state.st_mode) and state.st_uid==0 and stat.S_IMODE(state.st_mode)==0o700,'root control state required')

    def child_setup(self):
        """Runs before exec. No model/data instructions before this succeeds."""
        self.write('cgroup.procs',str(os.getpid()).encode())
        resource.setrlimit(resource.RLIMIT_FSIZE,(FILE_SIZE,FILE_SIZE))
        os.sched_setaffinity(0,{self.config['cpu']})
        os.setgroups([])
        os.setresgid(self.config['worker_gid'],self.config['worker_gid'],self.config['worker_gid'])
        os.setresuid(self.config['worker_uid'],self.config['worker_uid'],self.config['worker_uid'])
        libc=ctypes.CDLL(None,use_errno=True)
        _checked(libc.prctl(38,1,0,0,0),'no_new_privs')
        restrict_files(self.output,self.abi)
        restrict_syscalls()
        os.close(self.fd) # No inherited cgroup control descriptor in the workload.

    def stats(self):
        return {'memory_peak_bytes':int(self.read('memory.peak')),'memory_current_bytes':int(self.read('memory.current')),
                'memory_events':self.read('memory.events'),'pids_events':self.read('pids.events'),
                'cgroup_events':self.read('cgroup.events')}

    def cleanup(self):
        try:
            self.write('cgroup.kill',b'1')
            deadline=time.monotonic()+2
            while time.monotonic()<deadline:
                if dict(line.split() for line in self.read('cgroup.events').splitlines()).get('populated')=='0' and not self.read('cgroup.procs'):
                    return {'cleanup_verified_empty':True,'mechanism':'cgroup.kill; membership independent of sessions/ancestry'}
                time.sleep(.01)
        except (OSError,UnsupportedEnvelope) as error:
            raise CleanupFailure('cgroup cleanup could not be verified') from error
        raise CleanupFailure('cgroup still populated; cleanup failed, never report empty')


def run_phase(command, log, backend, env, *, deadline, cwd=None):
    require(backend is not None,'explicit verified Linux backend required before process launch')
    require(threading.active_count()==1,'single-threaded controller required before preexec')
    backend.check(initial=False)
    require(dict(line.split() for line in backend.read('cgroup.events').splitlines()).get('populated')=='0','previous workload not empty')
    require(time.monotonic()<deadline,'shared wall budget exhausted')
    proc=None;reason=None;cleanup=None;cleanup_attempted=False;started=time.monotonic()
    try:
        proc=subprocess.Popen(command,stdin=subprocess.DEVNULL,stdout=log,stderr=subprocess.STDOUT,env=env,cwd=cwd,
                              start_new_session=True,preexec_fn=backend.child_setup,pass_fds=(backend.fd,))
        while proc.poll() is None:
            backend.check(initial=False) # Supplemental limit-drift check, NOT the memory limiter.
            if time.monotonic()>=deadline:reason='shared_wall_deadline';break
            time.sleep(min(.05,max(0,deadline-time.monotonic())))
        # Always kill/check the cgroup, including early-parent-exit and detached-session cases.
        cleanup_attempted=True
        cleanup=backend.cleanup()
        if cleanup.get('cleanup_verified_empty') is not True:raise CleanupFailure('backend did not verify cleanup')
        code=proc.wait(timeout=3)
        stats=backend.stats()
        return {'returncode':code,'termination_reason':reason,'wall_seconds':time.monotonic()-started,
                'kernel_limits':{'memory.max':MEMORY,'memory.swap.max':0,'pids.max':1,'cpuset':backend.config['cpu'],
                    'RLIMIT_FSIZE':FILE_SIZE,'tmpfs_max_inodes':INODES,'aggregate_logical_output_max':INODES*FILE_SIZE},
                'kernel_stats':stats,**cleanup,'peaks_are_kernel_accounted_not_sampled':True}
    except BaseException as original:
        # Reaping is bounded and must not replace a known cleanup failure.
        cleanup_error=None
        if not cleanup_attempted:
            try:backend.cleanup()
            except CleanupFailure as error:cleanup_error=error
        if proc is not None:
            try:proc.wait(timeout=3)
            except (subprocess.TimeoutExpired, OSError):pass
        if cleanup_error is not None:raise cleanup_error from original
        raise
