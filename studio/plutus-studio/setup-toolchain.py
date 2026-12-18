#!/usr/bin/env python3
"""Same pinned compiler runner as Studio; no separate CLI dependency."""
import argparse,fcntl,time,sys
from pathlib import Path
from types import SimpleNamespace
import server as m

def main():
    p=argparse.ArgumentParser();p.add_argument('--project',required=True);p.add_argument('--jobs',type=int,default=2);p.add_argument('--skip-update',action='store_true');a=p.parse_args()
    root=Path(a.project).resolve();state=m.safe(root,'.coxy-studio');state.mkdir(mode=0o700,exist_ok=True)
    with m.safe(state,'studio.lock').open('a') as lock:
        try:fcntl.flock(lock.fileno(),fcntl.LOCK_EX|fcntl.LOCK_NB)
        except BlockingIOError:raise m.Problem('Stop the Studio before the full toolchain setup')
        s=m.Studio(SimpleNamespace(project=str(root),network='preprod',cardano_cli=None,node_socket=None,build_mode='nix',enable_submit=False,managed_preprod=True))
        for op in ['doctor']+([] if a.skip_update else ['update'])+['build','test']:
            print('Toolchain setup:',op,flush=True);j=s.start({'op':op,'jobs':a.jobs,'target':'all'});offset=0
            while True:
                t=s.tail(j['id'],offset);offset=t['offset'];print(t['text'],end='',flush=True)
                if t['job']['status']!='running' and not t['text']:break
                time.sleep(.3)
            m.need(t['job']['status']=='pass','Toolchain step failed: '+op+'; see Studio history. Preprod node remains running.')
        print('PASS: pinned toolchain setup, build and tests')
if __name__=='__main__':
    try:main()
    except (m.Problem,OSError,ValueError) as e:print('ERROR:',e,file=sys.stderr);sys.exit(1)
