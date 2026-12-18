#!/usr/bin/env python3
"""Coxy Plutus Studio v0.3.0: migrate a workspace to a space-free path.
Reads only installed Python source and public Preprod service metadata.
No wallet keys, signing operations, Docker mutations, or Nix changes.
Dry-run by default. Stop all Studio/CLI builds before applying.
"""
import argparse
import contextlib
import fcntl
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import tempfile
import time

OLD = '''def names(root):
    id=hashlib.sha256(str(root).encode()).hexdigest()[:12]
    base='coxy-preprod-'+id
    return base,base+'-db',base+'-ipc'
'''
NEW = '''def names(root):
    # Existing Preprod identity survives an absolute workspace path change.
    # settings() and owned_container() still validate network, image and volumes.
    f=m.safe(root,'.coxy-studio/preprod.json')
    if f.is_file():
        r=m.read_json(f)
        base=r.get('container') if isinstance(r,dict) else None
        m.need(isinstance(base,str) and re.fullmatch(r'coxy-preprod-[0-9a-f]{12}',base) and r.get('database')==base+'-db' and r.get('ipc')==base+'-ipc','Invalid persisted Preprod identity')
        return base,base+'-db',base+'-ipc'
    id=hashlib.sha256(str(root).encode()).hexdigest()[:12]
    base='coxy-preprod-'+id
    return base,base+'-db',base+'-ipc'
'''

def require(condition, message):
    if not condition:
        raise SystemExit('ERROR: '+message)


def regular(p):
    return p.is_file() and not p.is_symlink()


def atomic_text(p, data, mode):
    fd, tmp=tempfile.mkstemp(prefix='.path-fix-', dir=p.parent)
    try:
        with os.fdopen(fd,'w',encoding='utf-8',newline='') as f:
            f.write(data)
            f.flush()
            os.fsync(f.fileno())
        os.chmod(tmp,mode)
        os.replace(tmp,p)
    finally:
        if os.path.exists(tmp): os.unlink(tmp)


def main():
    ap=argparse.ArgumentParser(description=__doc__)
    ap.add_argument('project',help='Existing project directory')
    ap.add_argument('--name',default='coxy-plutus-local-studio',help='New folder name, ASCII letters/digits/hyphens/underscores')
    ap.add_argument('--apply',action='store_true',help='Perform the migration after checks')
    a=ap.parse_args()
    require(re.fullmatch(r'[A-Za-z0-9][A-Za-z0-9_-]*',a.name),'Use a space-free folder name')
    raw=Path(a.project).expanduser().absolute()
    require(not raw.is_symlink(),'Do not migrate a symlink')
    root=raw.resolve(strict=True)
    dest=root.parent/a.name
    require(not any(c.isspace() for c in str(dest)),'Destination parent also contains whitespace')
    require(root!=dest,'Workspace already has the requested folder name')
    require(not os.path.lexists(dest),'Destination already exists; no files changed')
    require(not Path.cwd().resolve().is_relative_to(root),'Run this helper from outside the workspace (cd to its parent)')
    require(regular(root/'coxy-plutus-nix.cabal') and regular(root/'flake.lock'),'Not a Coxy Plutus workspace')
    state=root/'.coxy-studio'; studio=root/'plutus-studio'; p=studio/'preprod.py'
    require(state.is_dir() and not state.is_symlink() and studio.is_dir() and not studio.is_symlink(),'Unexpected Studio/state layout')
    require(regular(p),'Installed v0.3.0 preprod.py not found')
    cfgfile=state/'preprod.json'
    require(regular(cfgfile),'Missing Preprod service metadata; refusing to guess node/wallet identity')
    cfg=json.loads(cfgfile.read_text(encoding='utf-8'))
    require(isinstance(cfg,dict),'Invalid service metadata')
    base=cfg.get('container')
    require(isinstance(base,str) and re.fullmatch(r'coxy-preprod-[0-9a-f]{12}',base) and cfg.get('database')==base+'-db' and cfg.get('ipc')==base+'-ipc','Invalid service names')
    require(cfg.get('network')=='preprod' and cfg.get('magic')==1 and cfg.get('tag')=='ghcr.io/blinklabs-io/dingo:0.94.2' and isinstance(cfg.get('image'),str) and re.fullmatch(r'ghcr\.io/blinklabs-io/dingo@sha256:[0-9a-f]{64}',cfg['image']),'Unexpected Preprod image/network configuration')
    source=p.read_text(encoding='utf-8')
    if source.count(NEW)==1:
        patched=source
    else:
        require(source.count(OLD)==1,'Unrecognized preprod.py; this helper targets Studio v0.3.0 only')
        patched=source.replace(OLD,NEW,1)
    compile(patched,str(p),'exec')
    cache=root/'dist-newstyle'
    require(not cache.is_symlink(),'Unexpected symlink at dist-newstyle; review manually')
    require(not cache.exists() or cache.is_dir(),'Unexpected dist-newstyle file')
    suffix=time.strftime('%Y%m%d-%H%M%S')+'-'+str(os.getpid())
    backup=p.with_name('preprod.py.bak-path-'+suffix)
    cache_backup=root/('dist-newstyle.before-rename-'+suffix)
    print('Workspace:',root)
    print('New path:',dest)
    print('Preserve existing node:',base)
    print('Preserve volumes:',cfg['database'],cfg['ipc'])
    print('Existing wallet identity lookup will reuse the same node ID.')
    print('No Docker or wallet files will be changed.')
    if cache.exists():print('Move old build cache aside:',cache_backup.name)
    if not a.apply:
        print('DRY RUN: no changes made. Stop Studio/builds, then rerun with --apply.')
        return
    changed=False; cache_moved=False; moved=False
    with contextlib.ExitStack() as stack:
        # The same advisory locks used by v0.3.0 Studio, Preprod and CLI.
        lockpaths=[state/'studio.lock',state/'preprod.lock']
        cli=root/'logs'/'cli'
        if cli.exists():
            require(cli.is_dir() and not cli.is_symlink() and not cli.parent.is_symlink(),'Unexpected CLI lock directory')
            lockpaths.append(cli/'.lock')
        for lp in lockpaths:
            require(not lp.is_symlink() and (not lp.exists() or lp.is_file()),'Unexpected lock path')
            f=stack.enter_context(lp.open('a'))
            try:fcntl.flock(f,fcntl.LOCK_EX|fcntl.LOCK_NB)
            except BlockingIOError:raise SystemExit('ERROR: Stop Studio and all setup/build/sign operations first')
        require(p.read_text(encoding='utf-8')==source and json.loads(cfgfile.read_text(encoding='utf-8'))==cfg,'Workspace changed during check; retry')
        try:
            if patched!=source:
                shutil.copy2(p,backup)
                atomic_text(p,patched,p.stat().st_mode & 0o777)
                changed=True
            if cache.exists():
                cache.rename(cache_backup);cache_moved=True
            require(not os.path.lexists(dest),'Destination appeared during migration')
            root.rename(dest);moved=True
        except BaseException:
            if not moved:
                if cache_moved:cache_backup.rename(cache)
                if changed:atomic_text(p,source,backup.stat().st_mode & 0o777)
            raise
    print('PASS: Workspace renamed; previous service ID preserved.')
    print('Next: cd to the new workspace and run ./plutus-studio/preprod.sh status')
    print('Rebuild with ./plutus-studio/setup-preprod.sh --skip-update --jobs 2')
    print('The original Cabal cache is retained as a backup. Future Studio upgrades must retain the identity fix.')

if __name__=='__main__':
    main()
