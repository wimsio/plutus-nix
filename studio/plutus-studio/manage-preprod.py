#!/usr/bin/env python3
"""Fixed operations for Studio's authenticated Preprod setup jobs."""
import argparse, sys, time, subprocess
import preprod as n
import node_manager as manager
import server as m

def main():
    p=argparse.ArgumentParser();p.add_argument('--project',required=True);p.add_argument('op',choices=['start','bootstrap','activate','stop','finish','wallet']);p.add_argument('volume',nargs='?',default='');a=p.parse_args();root=n.root_from(a.project)
    n.ensure_local_docker()
    if a.op=='finish':
        end=time.monotonic()+8*3600-60
        while time.monotonic()<end:
            with n.manage_lock(root):
                cfg=n.settings(root);m.need(cfg,'Missing Preprod configuration');attempt=manager.read_attempt(root)
                if attempt and not attempt.get('activated'):
                    b=manager.inspect_boot(cfg,attempt['container'],attempt['database']);m.need(b,'Bootstrap container missing; use recovery manager')
                    if not b['running']:
                        m.need(b['status']=='exited' and b['exitCode']==0,'Mithril failed; see Prerequisites logs and retry');manager.activate(root)
                    else:
                        print('Mithril running; see live phase progress in Prerequisites',flush=True)
                else:manager.start(root)
            r=n.status(root);print(r['state'],r.get('tip',{}),flush=True)
            if r['ready']:return
            time.sleep(15)
        raise m.Problem('Preprod readiness timeout; container and database preserved')
    with n.manage_lock(root):
        if a.op=='start':manager.start(root)
        elif a.op=='bootstrap':manager.bootstrap(root,a.volume or None)
        elif a.op=='activate':manager.activate(root)
        elif a.op=='stop':
            cfg=n.settings(root);m.need(cfg,'No configured node')
            if n.owned_container(cfg):n.docker('stop','-t','60',cfg['container'],timeout=90,capture=False)
        elif a.op=='wallet':
            cfg=n.settings(root);m.need(cfg,'Configure node/image first');n.create_wallet(root,cfg)
if __name__=='__main__':
    try:main()
    except (m.Problem,OSError,ValueError,subprocess.SubprocessError) as e:print('ERROR:',e,file=sys.stderr);sys.exit(1)
