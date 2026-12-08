"""UNEXECUTED one-time root helper. No daemon/service, package install or model execution."""
import argparse
import json
import os
from pathlib import Path
import pwd
import subprocess
import sys
import stat


def provision(parent, group, output, state, uid, cpu, destination):
    if sys.platform!='linux' or os.geteuid()!=0:raise SystemExit('Explicit Linux root provisioning required')
    user=pwd.getpwuid(uid)
    if uid<=0 or user.pw_gid<=0 or cpu<0:raise SystemExit('Existing unprivileged worker account and CPU required')
    paths=[Path(x) for x in [parent,group,output,state,destination]]
    if any(not p.is_absolute() or p!=p.resolve() or any(c.isspace() for c in str(p)) for p in paths):raise SystemExit('Canonical paths required')
    parent,group,output,state,destination=paths
    if group.parent!=parent or group.exists() or output.exists() or state.exists() or destination.exists():raise SystemExit('New dedicated paths required')
    for path in paths:
        for ancestor in path.parents:
            st=ancestor.lstat()
            if not stat.S_ISDIR(st.st_mode) or st.st_uid!=0 or st.st_mode&0o022:
                raise SystemExit('Root-owned non-writable ancestors required; no sticky-parent exception')
    needed={'memory','pids','cpuset','cpu'}
    if not needed<=set((parent/'cgroup.subtree_control').read_text().split()):
        raise SystemExit('Operator must supply an already enabled cgroup-v2 parent; helper never alters global controllers')
    group.mkdir(mode=0o755)
    for name,value in {'memory.max':str(1024**3),'memory.swap.max':'0','memory.oom.group':'1',
       'pids.max':'1','cpuset.mems':(parent/'cpuset.mems.effective').read_text().strip(),
       'cpuset.cpus':str(cpu),'cpu.max':'100000 100000','cgroup.max.depth':'0','cgroup.max.descendants':'0'}.items():
        (group/name).write_text(value)
    # No delegation to the worker: controller alone can migrate/kill/change controls.
    output.mkdir(mode=0o700)
    subprocess.run(['mount','-t','tmpfs','-o',f'size=128m,nr_inodes=16,mode=0700,uid={uid},gid={user.pw_gid},nosuid,nodev',
                    'daehl-rank-private',str(output)],check=True,timeout=10)
    state.mkdir(mode=0o700)
    cg=group.stat();out=output.stat()
    mount_id=None
    for line in Path('/proc/self/mountinfo').read_text().splitlines():
        fields=line.split()
        if fields[4]==str(output):mount_id=int(fields[0])
    if mount_id is None:raise SystemExit('Dedicated mount not established; do not run')
    config={'schema_id':'nordicnumbers.rank-linux-envelope/v1','worker_uid':uid,'worker_gid':user.pw_gid,'cpu':cpu,
       'cgroup':str(group),'cgroup_dev':cg.st_dev,'cgroup_ino':cg.st_ino,
       'output':str(output),'output_dev':out.st_dev,'output_ino':out.st_ino,
       'output_mount_id':mount_id,'state_directory':str(state)}
    fd=os.open(destination,os.O_WRONLY|os.O_CREAT|os.O_EXCL,0o644)
    with os.fdopen(fd,'w') as stream:json.dump(config,stream,sort_keys=True,indent=2)
    print('Provisioned kernel metadata only; no input/compute authority, no fit, no automatic cleanup.')


if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__)
    for name in ['parent','group','output','state','destination']:p.add_argument('--'+name,required=True)
    p.add_argument('--uid',required=True,type=int);p.add_argument('--cpu',required=True,type=int)
    p.add_argument('--provision',action='store_true');a=p.parse_args()
    if not a.provision:p.error('No changes without explicit root --provision release')
    provision(a.parent,a.group,a.output,a.state,a.uid,a.cpu,a.destination)
