#!/usr/bin/env python3
"""Loopback-only Plutus workspace. Python stdlib; no signing keys or arbitrary shell API."""
import argparse
import fcntl
import hashlib
import io
import json
import mimetypes
import os
import re
import secrets
import shutil
import signal
import subprocess
import sys
import tempfile
import threading
import time
import uuid
import zipfile
from pathlib import Path
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from urllib.parse import urlsplit, parse_qs, unquote

VERSION = '0.4.4'
STUDIO_DIR = Path(__file__).resolve().parent
WEB = Path(__file__).resolve().parent / 'web'
NAME = re.compile(r'[a-z][a-z0-9-]{0,47}\Z')
ID = re.compile(r'[a-f0-9]{32}\Z')
HEX = re.compile(r'[0-9a-fA-F]*\Z')
UTXO = re.compile(r'[a-fA-F0-9]{64}#[0-9]{1,5}\Z')
ADDR = re.compile(r'addr_test1[023456789acdefghjklmnpqrstuvwxyz]{20,180}\Z')
COMPONENT = re.compile(r'^(library(?: [\w-]+)?|executable [\w-]+|test-suite [\w-]+|common [\w-]+)\s*$', re.M)
MAX_BODY = 2_000_000
MAX_LOG = 5_000_000
class Problem(Exception): pass

def need(ok, message):
    if not ok: raise Problem(message)

def sha(b): return hashlib.sha256(b).hexdigest()
def enc(obj): return json.dumps(obj, ensure_ascii=False, indent=2).encode()
def atomic(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp = tempfile.mkstemp(prefix='.studio-', dir=path.parent)
    try:
        with os.fdopen(fd, 'wb') as f: f.write(data)
        os.replace(tmp, path)
    finally:
        if os.path.exists(tmp): os.unlink(tmp)

def safe(root, rel):
    need(isinstance(rel,str) and 0 < len(rel) < 512, 'Invalid relative path')
    p=Path(rel)
    need(not p.is_absolute() and '..' not in p.parts and '\\' not in rel and '\x00' not in rel, 'Invalid relative path')
    q=root
    for part in p.parts:
        q=q/part
        need(not q.is_symlink(), 'Symlink paths are not supported')
    need(q.resolve().is_relative_to(root.resolve()), 'Path outside workspace')
    return q

def read_json(path): return json.loads(path.read_text(encoding='utf-8'))
def read_text(path):
    need(path.is_file() and path.stat().st_size <= MAX_BODY, 'File missing or exceeds size limit')
    return path.read_text(encoding='utf-8')

def fields(block, field):
    # Cabal's simple component layout in this project. Reject ambiguous clones.
    m=re.search(r'^  '+re.escape(field)+r':\s*([^\n]*)(?:\n((?:    [^\n]+\n?)*))?',block,re.M)
    if not m: return []
    return re.split(r'[\s,]+', (m.group(1)+' '+(m.group(2) or '')).strip()) if (m.group(1) or m.group(2)) else []

def cabal_catalog(text):
    ms=list(COMPONENT.finditer(text)); blocks={}
    for i,m in enumerate(ms): blocks[m[1]]=text[m.start():ms[i+1].start() if i+1<len(ms) else len(text)].rstrip()+'\n'
    return blocks

def valid_data(value, depth=0):
    need(depth<32 and isinstance(value,dict), 'Expected Cardano detailed-schema script data')
    k=set(value)
    if k=={'int'}: need(type(value['int']) is int and abs(value['int']) < 2**256, 'Invalid script integer')
    elif k=={'bytes'}: need(isinstance(value['bytes'],str) and HEX.fullmatch(value['bytes']) and len(value['bytes'])%2==0 and len(value['bytes'])<=4096, 'Invalid script bytes')
    elif k=={'constructor','fields'}:
        need(type(value['constructor']) is int and 0<=value['constructor']<=2**32-1 and isinstance(value['fields'],list) and len(value['fields'])<=128,'Invalid constructor')
        for x in value['fields']: valid_data(x,depth+1)
    elif k=={'list'}:
        need(isinstance(value['list'],list) and len(value['list'])<=128,'Invalid script list')
        for x in value['list']: valid_data(x,depth+1)
    elif k=={'map'}:
        need(isinstance(value['map'],list) and len(value['map'])<=128,'Invalid script map')
        for x in value['map']:
            need(isinstance(x,dict) and set(x)=={'k','v'},'Invalid map entry')
            valid_data(x['k'],depth+1); valid_data(x['v'],depth+1)
    else: raise Problem('Use detailed schema: int, bytes, constructor/fields, list, or map')
    return value

def addr(s, key=False):
    need(isinstance(s,str) and ADDR.fullmatch(s),'Use a public addr_test1... address (testnet only)')
    chars='qpzry9x8gf2tvdw0s3jn54khce6mua7l'; raw=s.split('1',1)[1]; acc=bits=0; data=bytearray()
    for c in raw[:-6]:
        acc=(acc<<5)|chars.index(c); bits+=5
        if bits>=8: bits-=8; data.append((acc>>bits)&255)
    need(bool(data) and data[0]&15==0 and bech32_address('addr_test',data)==s,'Invalid testnet address checksum/network tag')
    kind=data[0]>>4; need(kind in range(8) and ((kind<=3 and len(data)==57) or (kind in (4,5) and 32<=len(data)<=64) or (kind in (6,7) and len(data)==29)),'Invalid Shelley payment address length/type')
    if key: need(kind in (0,2,4,6),'Change/reference address must have a key payment credential')
    return s

def utxo(s):
    need(isinstance(s,str) and UTXO.fullmatch(s),'UTxO must be 64 hex characters followed by #index')
    return s.lower()

def integer(x, minimum=0, maximum=2**63-1):
    need(type(x) is int and minimum<=x<=maximum,'Invalid integer quantity or slot')
    return x

def asset(a):
    need(isinstance(a,str) and re.fullmatch(r'[0-9a-fA-F]{56}(?:\.[0-9a-fA-F]{0,64})?',a) and ('.' not in a or len(a.split('.')[1])%2==0),'Asset must be policyId[.hexTokenName]')
    return a.lower().rstrip('.')

def value_string(o):
    need(isinstance(o,dict),'Output must be an object')
    v=str(integer(o.get('lovelace'),1)); assets=o.get('assets',{})
    need(isinstance(assets,dict) and len(assets)<=32,'Invalid asset quantities')
    for a,n in assets.items(): v+='+'+str(integer(n,1))+' '+asset(a)
    return v

def bech32_address(hrp, data):
    # CIP-19 Shelley enterprise script address; no stake credential, testnet tag 0.
    chars='qpzry9x8gf2tvdw0s3jn54khce6mua7l'
    acc=bits=0; values=[]
    for n in data:
        acc=(acc<<8)|n; bits+=8
        while bits>=5: bits-=5; values.append((acc>>bits)&31)
    if bits: values.append((acc<<(5-bits))&31)
    chk=1
    for v in [ord(x)>>5 for x in hrp]+[0]+[ord(x)&31 for x in hrp]+values+[0]*6:
        top=chk>>25; chk=((chk&0x1ffffff)<<5)^v
        for i,g in enumerate([0x3b6a57b2,0x26508e6d,0x1ea119fa,0x3d4233dd,0x2a1462b3]):
            if (top>>i)&1: chk^=g
    chk^=1
    return hrp+'1'+''.join(chars[v] for v in values+[(chk>>5*(5-i))&31 for i in range(6)])

# Only this minimal starter scaffold is generated by Studio; all other Haskell is user-editable trusted code.
STARTER='''{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}
{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
module MODULE (OwnerDatum(..), Claim(..), validator) where
import qualified PlutusLedgerApi.V2 as L
import qualified PlutusTx as T
import PlutusLedgerApi.V2.Contexts (txSignedBy)
import PlutusTx.Prelude (Bool, BuiltinUnit, check, traceIfFalse)
import PlutusCore.Version (plcVersion100)
data OwnerDatum = OwnerDatum L.PubKeyHash
T.makeIsDataIndexed ''OwnerDatum [('OwnerDatum, 0)]
data Claim = Claim
T.makeIsDataIndexed ''Claim [('Claim, 0)]
{-# INLINABLE validate #-}
validate :: OwnerDatum -> Claim -> L.ScriptContext -> Bool
validate (OwnerDatum owner) Claim ctx =
  traceIfFalse "owner signature required" (txSignedBy (L.scriptContextTxInfo ctx) owner)
{-# INLINABLE untyped #-}
untyped :: L.BuiltinData -> L.BuiltinData -> L.BuiltinData -> BuiltinUnit
untyped d r c = check (validate (L.unsafeFromBuiltinData d) (L.unsafeFromBuiltinData r) (L.unsafeFromBuiltinData c))
validator :: L.SerialisedScript
validator = L.serialiseCompiledCode $$(T.compile [||untyped||])
'''
# Same API/target as project. Explicit target flag in pragma; no unused imports.
STARTER=STARTER.replace('import PlutusCore.Version (plcVersion100)\n','')

class Studio:
    def __init__(self,args):
        self.root=Path(args.project).resolve(); self.args=args
        need(self.root.is_dir(),'Project not found')
        self.cabal=safe(self.root,'coxy-plutus-nix.cabal')
        for p in ['cabal.project','flake.lock','flake.nix','scripts/targets.txt']:
            need(safe(self.root,p).is_file(), 'Not a Coxy Plutus workspace: missing '+p)
        need(self.cabal.is_file(),'Missing coxy-plutus-nix.cabal')
        self.state=safe(self.root,'.coxy-studio'); self.state.mkdir(mode=0o700,exist_ok=True)
        os.chmod(self.state,0o700)
        for d in ['jobs','backups','dapps']:
            safe(self.state,d).mkdir(mode=0o700,exist_ok=True)
        self.token=secrets.token_urlsafe(32); self.lock=threading.RLock(); self.running=None; self.proc=None; self.cancelled=False
        self.cli=shutil.which(args.cardano_cli) if args.cardano_cli else shutil.which('cardano-cli')
        self.managed_preprod=getattr(args,'managed_preprod',False)
        if self.managed_preprod:
            need(args.network=='preprod' and not args.cardano_cli and not args.node_socket,'Managed service is Preprod only')
            self.cli=str(STUDIO_DIR/'docker-cardano-cli')
        self.magic=1 if args.network=='preprod' else 2
        self.node_socket='/ipc/dingo.socket' if self.managed_preprod else (args.node_socket or os.environ.get('CARDANO_NODE_SOCKET_PATH',''))
        self.mode=args.build_mode
        if self.mode=='auto':
            self.mode='nix'
            if shutil.which('ghc') and shutil.which('cabal'):
                try:
                    if (subprocess.check_output(['ghc','--numeric-version'],text=True,timeout=5).strip()=='9.6.7'
                        and shutil.which('pkg-config')
                        and subprocess.run(['pkg-config','--exists','libsodium','libsecp256k1','libblst'],stdout=subprocess.DEVNULL,stderr=subprocess.DEVNULL,timeout=5).returncode==0): self.mode='native'
                except (OSError,subprocess.SubprocessError): pass
        # Recover interrupted records; never automatically retry a submit.
        for p in safe(self.state,'jobs').iterdir():
            if p.is_symlink() or not p.is_dir() or not ID.fullmatch(p.name): continue
            f=p/'job.json'
            if not f.is_symlink() and f.is_file():
                try:
                    j=read_json(f)
                    if j.get('status')=='running':
                        j['status']='interrupted'; j['message']='Studio restarted; check chain before retrying any submission'; atomic(f,enc(j))
                except (OSError,ValueError): pass
    def blocks(self): return cabal_catalog(read_text(self.cabal))
    def sources(self,dirs):
        out=[]
        for d in dirs:
            if not d or not re.fullmatch(r'(src|app|test|smoke)(/[A-Za-z0-9_-]+)*',d): continue
            p=safe(self.root,d)
            if not p.is_dir(): continue
            for f in sorted(p.rglob('*.hs')):
                rel=f.relative_to(self.root).as_posix()
                if f.is_symlink() or not f.is_file() or any(part.startswith('.') for part in Path(rel).parts): continue
                try: safe(self.root,rel)
                except Problem: continue
                if f.stat().st_size<=MAX_BODY: out.append(rel)
        return sorted(set(out))
    def catalog(self):
        b=self.blocks(); libs={k.split(' ',1)[1]:v for k,v in b.items() if k.startswith('library ')}
        targets=[]; tests=[]; allfiles=[]
        for key,block in b.items():
            fs=self.sources(fields(block,'hs-source-dirs')); allfiles+=fs
            if key.startswith('test-suite '): tests.append({'name':key.split()[1],'files':fs})
            if not key.startswith('executable compile-'): continue
            name=key.removeprefix('executable compile-'); deps=[l for l in libs if re.search(r'coxy-plutus-nix:'+re.escape(l)+r'(?![\w-])',block)]
            for l in deps: fs+=self.sources(fields(libs[l],'hs-source-dirs'))
            targets.append({'name':name,'files':sorted(set(fs)), 'library':deps[0] if len(deps)==1 else None,'cloneable':len(deps)==1 and len(fields(block,'hs-source-dirs'))==1 and len(fields(libs[deps[0]],'hs-source-dirs'))==1 and name!='starter', 'decodeOnly':name=='starter'})
        orphans=[]
        dex=safe(self.root,'src/targets/dex-pools')
        if dex.is_dir() and not any(t['name'] in ('stableswap','v4-pool') for t in targets): orphans.append('DEX sources exist but are not registered in Cabal. Install the DEX extension registration in your working project to expose its exporters.')
        return {'targets':targets,'tests':tests,'files':sorted(set(allfiles)), 'notes':orphans,'mode':self.mode,'compilerRunner':'Studio built-in Nix' if self.mode=='nix' else 'Native GHC/Cabal','network':self.args.network,'cardanoCli':bool(self.cli),'nodeConfigured':bool(self.node_socket),'managedPreprod':self.managed_preprod,'version':VERSION}
    def source_path(self,rel):
        need(rel in self.catalog()['files'],'Only registered Haskell source files are editable')
        return safe(self.root,rel)
    def source(self,rel):
        p=self.source_path(rel); s=read_text(p); return {'path':rel,'text':s,'sha':sha(p.read_bytes())}
    def idle(self): need(self.running is None,'Another Studio job is active; wait or cancel the build')
    def save(self,d):
        with self.lock:
            self.idle(); p=self.source_path(d.get('path')); old=p.read_bytes()
            need(d.get('sha')==sha(old),'Source changed on disk; reload before saving')
            s=d.get('text'); need(isinstance(s,str) and len(s.encode())<=MAX_BODY and '\x00' not in s,'Invalid source')
            backup=safe(self.state,'backups/'+uuid.uuid4().hex+'/'+d['path']); atomic(backup,old); atomic(p,s.encode())
            return self.source(d['path'])
    def create(self,d):
        with self.lock:
            self.idle(); name=d.get('name'); template=d.get('template','owner-signer')
            need(isinstance(name,str) and NAME.fullmatch(name) and name!='owner-signer','Use a unique lowercase name with letters, digits and hyphens')
            b=self.blocks(); need('library '+name not in b and 'executable compile-'+name not in b,'Project name already registered')
            src='src/targets/'+name; app='app/'+name
            need(not safe(self.root,src).exists() and not safe(self.root,app).exists(),'Project directories already exist')
            old=self.cabal.read_bytes(); targetfile=safe(self.root,'scripts/targets.txt'); oldtargets=targetfile.read_bytes()
            if template=='owner-signer':
                mod='Studio'+''.join(x.capitalize() for x in name.split('-'))
                sources={mod+'.hs':STARTER.replace('MODULE',mod)}
                apps={'Main.hs':f'module Main where\nimport Coxy.Lab (exportArtifacts)\nimport qualified {mod}\nmain :: IO ()\nmain = exportArtifacts [("{name}-validator", {mod}.validator)]\n'}
                extra=f'''\nlibrary {name}\n  import: onchain\n  hs-source-dirs: {src}\n  exposed-modules: {mod}\n  build-depends: coxy-plutus-nix\n\nexecutable compile-{name}\n  import: host\n  hs-source-dirs: {app}\n  main-is: Main.hs\n  build-depends: coxy-plutus-nix, coxy-plutus-nix:{name}, plutus-ledger-api\n'''
            else:
                t=next((x for x in self.catalog()['targets'] if x['name']==template),None)
                need(t and t['cloneable'],'This exporter cannot be cloned automatically; use owner-signer starter')
                lib=t['library']; lb=b['library '+lib]; eb=b['executable compile-'+template]
                ld=fields(lb,'hs-source-dirs')[0]; ed=fields(eb,'hs-source-dirs')[0]
                sources={str(Path(f).relative_to(ld)):read_text(safe(self.root,f)) for f in self.sources([ld])}
                apps={str(Path(f).relative_to(ed)):read_text(safe(self.root,f)) for f in self.sources([ed])}
                need(sources and 'Main.hs' in apps,'No cloneable source/exporter')
                lb=re.sub(r'^library '+re.escape(lib)+r'\s*$', 'library '+name,lb,count=1,flags=re.M)
                lb=re.sub(r'^  hs-source-dirs:.*$', '  hs-source-dirs: '+src,lb,count=1,flags=re.M)
                eb=re.sub(r'^executable compile-'+re.escape(template)+r'\s*$', 'executable compile-'+name,eb,count=1,flags=re.M)
                eb=re.sub(r'^  hs-source-dirs:.*$', '  hs-source-dirs: '+app,eb,count=1,flags=re.M)
                eb=re.sub(r'coxy-plutus-nix:'+re.escape(lib)+r'(?![\w-])','coxy-plutus-nix:'+name,eb)
                extra='\n'+lb+'\n'+eb
            backup=safe(self.state,'backups/'+uuid.uuid4().hex); atomic(backup/self.cabal.name,old); atomic(backup/'targets.txt',oldtargets)
            try:
                for rel,data in sources.items(): atomic(safe(self.root,src+'/'+rel),data.encode())
                for rel,data in apps.items(): atomic(safe(self.root,app+'/'+rel),data.encode())
                atomic(self.cabal,old.rstrip()+b'\n'+extra.encode()); atomic(targetfile,oldtargets.rstrip()+b'\n'+name.encode()+b'\n')
            except Exception:
                atomic(self.cabal,old); atomic(targetfile,oldtargets); shutil.rmtree(safe(self.root,src),ignore_errors=True); shutil.rmtree(safe(self.root,app),ignore_errors=True); raise
            return {'name':name,'files':self.sources([src,app])}
    def stamp(self):
        h=hashlib.sha256()
        extra=['coxy-plutus-nix.cabal','cabal.project','flake.lock','flake.nix','nix/shell.nix']
        if safe(self.root,'cabal.project.freeze').is_file(): extra.append('cabal.project.freeze')
        for rel in self.catalog()['files']+[f for f in extra if safe(self.root,f).is_file()]:
            h.update(rel.encode()); h.update(safe(self.root,rel).read_bytes())
        return h.hexdigest()
    def jobdir(self,jid):
        need(isinstance(jid,str) and ID.fullmatch(jid),'Invalid job ID'); p=safe(self.state,'jobs/'+jid); need(p.is_dir(),'Unknown job'); return p
    def record(self,jid): return read_json(safe(self.jobdir(jid),'job.json'))
    def jobs(self):
        r=[]
        for p in safe(self.state,'jobs').iterdir():
            if ID.fullmatch(p.name) and not p.is_symlink() and (p/'job.json').is_file() and not (p/'job.json').is_symlink():
                try:
                    record=self.record(p.name)
                    if isinstance(record,dict) and isinstance(record.get('started'),(int,float)): r.append(record)
                except (OSError,ValueError,Problem): pass
        return sorted(r,key=lambda x:x['started'],reverse=True)[:100]
    def tail(self,jid,offset):
        record=self.record(jid); p=safe(self.jobdir(jid),'output.log'); size=p.stat().st_size if p.exists() else 0
        offset=max(0,min(size,offset));
        with p.open('rb') as f: f.seek(offset); data=f.read(200000); end=f.tell()
        return {'job':record,'text':data.decode(errors='replace'),'offset':end,'more':end<p.stat().st_size}
    def write_log(self,jid,s):
        p=safe(self.jobdir(jid),'output.log'); b=s.encode(errors='replace')
        if p.stat().st_size<MAX_LOG:
            with p.open('ab') as f: f.write(b[:MAX_LOG-p.stat().st_size])
    def run(self,jid,args,timeout=1800,capture=False,env=None,cwd=None):
        # No shell and no arbitrary command endpoint. All args built by this server.
        need(not self.cancelled,'Job cancelled')
        self.write_log(jid,'\n$ '+' '.join(str(x) for x in args)+'\n')
        p=subprocess.Popen([str(x) for x in args],cwd=cwd or self.root,env=env,stdin=subprocess.DEVNULL,stdout=subprocess.PIPE,stderr=subprocess.STDOUT,start_new_session=True)
        with self.lock:
            self.proc=p
            if self.cancelled:
                try: os.killpg(p.pid,signal.SIGTERM)
                except ProcessLookupError: pass
        timed=[False]
        def expire():
            timed[0]=True
            try: os.killpg(p.pid,signal.SIGKILL)
            except ProcessLookupError: pass
        timer=threading.Timer(timeout,expire); timer.start(); captured=bytearray()
        try:
            while True:
                chunk=p.stdout.read1(16384)
                if not chunk: break
                self.write_log(jid,chunk.decode(errors='replace'))
                if capture and len(captured)<MAX_LOG: captured.extend(chunk[:MAX_LOG-len(captured)])
            rc=p.wait()
        finally:
            timer.cancel()
            if p.stdout is not None: p.stdout.close()
            with self.lock: self.proc=None
        need(not timed[0], 'Command timed out; submission status may be unknown')
        need(not self.cancelled,'Job cancelled')
        need(rc==0,'Command failed (exit '+str(rc)+'); see live log')
        return captured.decode(errors='replace').strip()
    def stage_nix_source(self, dest):
        # The pinned shell depends on the Cabal project and Haskell sources.
        # Never pass the entire workspace (logs, wallets, build caches) to Nix.
        files=['flake.nix','flake.lock','nix/shell.nix','cabal.project','coxy-plutus-nix.cabal']
        for rel in ('LICENSE','cabal.project.freeze'):
            if safe(self.root,rel).is_file(): files.append(rel)
        for directory in ('src','app','smoke','test'):
            base=safe(self.root,directory)
            if not base.is_dir(): continue
            for parent,dirs,names in os.walk(base,followlinks=False):
                for name in dirs:
                    need(not (Path(parent)/name).is_symlink(),'Symlinked source directory; review project first')
                for name in names:
                    if name.endswith('.hs'):
                        files.append((Path(parent)/name).relative_to(self.root).as_posix())
        for rel in files:
            source=safe(self.root,rel)
            need(source.is_file(),'Missing pinned source: '+rel)
            target=dest/rel; target.parent.mkdir(parents=True,exist_ok=True)
            shutil.copyfile(source,target)
    def cabal_run(self,jid,argv,jobs=2):
        need(not any(c.isspace() for c in str(self.root)),'Use a workspace path without whitespace (Cabal/Nix linker compatibility)')
        need(not self.cancelled,'Job cancelled')
        # Match the original CLI's project lock. Never start a concurrent CLI build.
        lockpath=safe(self.root,'logs/cli/.lock'); lockpath.parent.mkdir(parents=True,exist_ok=True)
        with lockpath.open('a') as lock:
            try: fcntl.flock(lock.fileno(),fcntl.LOCK_EX|fcntl.LOCK_NB)
            except BlockingIOError: raise Problem('Another automated CLI/Studio build is active; retry after it finishes')
            need(not safe(self.root,'cabal.project.local').exists(),'cabal.project.local exists; review/remove it manually before using the pinned environment')
            cmd=['bash',str(STUDIO_DIR/'compiler-env.sh'),*argv]
            if self.mode=='native':
                self.write_log(jid,'Compiler runner: native GHC/Cabal (verified before use)\n')
                return self.run(jid,cmd,timeout=7200)
            self.write_log(jid,'Compiler runner: built-in pinned Nix; no external plutus CLI required.\nUsing original flake.lock and its declared binary cache configuration; no lock updates.\n')
            with tempfile.TemporaryDirectory(prefix='coxy-plutus-source-') as tmp:
                self.stage_nix_source(Path(tmp))
                return self.run(jid,['bash',str(STUDIO_DIR/'nix-launch.sh'),'--extra-experimental-features','nix-command flakes','develop','--accept-flake-config','--no-update-lock-file','--no-write-lock-file','--max-jobs',str(jobs),'--cores',str(jobs),'path:'+tmp+'#ghc96','--command',*cmd],timeout=7200)
    def cardano(self,jid,args,net=False,cap=False,timeout=120,offline=False):
        need(self.cli,'cardano-cli is not on PATH; install it separately or use --cardano-cli')
        if net and not offline: need(self.node_socket,'Start Studio with --node-socket or CARDANO_NODE_SOCKET_PATH')
        env=os.environ.copy(); env.pop('CARDANO_NODE_NETWORK_ID',None); env.pop('CARDANO_ERA',None)
        if self.node_socket: env['CARDANO_NODE_SOCKET_PATH']=self.node_socket
        return self.run(jid,[self.cli,*args,*(['--testnet-magic',str(self.magic)] if net else [])],timeout=timeout,capture=cap,env=env)
    def start(self,d):
        need(isinstance(d,dict),'Invalid job'); op=d.get('op'); need(op in ['doctor','update','check','build','compile','test','tip','utxos','address','tx','submit','confirm','node-start','node-bootstrap','node-activate','node-stop','node-setup-all','node-wallet','designer-resolve','plan-resolve','lucid-install','lucid-check','lucid-build','lucid-export','helios-install','helios-check','helios-build','helios-export'],'Unknown operation')
        with self.lock:
            self.idle(); integer(d.get('jobs',2),1,16); jid=uuid.uuid4().hex; p=safe(self.state,'jobs/'+jid); p.mkdir(mode=0o700); (p/'output.log').touch(mode=0o600)
            j={'id':jid,'op':op,'target':str(d.get('target',''))[:80],'started':time.time(),'status':'running','network':self.args.network}
            if op in ('doctor','update','check','build','test','compile'):
                j['jobs']=integer(d.get('jobs',2),1,16)
                # Store only structured safe compiler metadata, never arbitrary user command text.
            atomic(p/'job.json',enc(j)); self.running=jid; self.cancelled=False
            threading.Thread(target=self.worker,args=(jid,d,j),daemon=True).start(); return j
    def cancel(self,jid):
        with self.lock:
            need(self.running==jid,'Job not running'); need(self.record(jid)['op']!='submit','Submission cannot be cancelled/retried from the UI')
            self.cancelled=True
            if self.proc:
                try: os.killpg(self.proc.pid,signal.SIGTERM)
                except ProcessLookupError: pass
            return {'ok':True}
    def worker(self,jid,d,j):
        try:
            j['result']=self.execute(jid,d); j['status']='pass'
        except (Problem,OSError,ValueError,subprocess.SubprocessError) as e:
            j['status']='unknown' if d.get('op')=='submit' and (self.jobdir(jid)/'submission-attempt.json').is_file() else ('cancelled' if self.cancelled else 'fail'); j['message']=str(e); self.write_log(jid,'\nERROR: '+str(e)+'\n')
        except Exception as e:
            j['status']='fail'; j['message']='Unexpected Studio error: '+type(e).__name__; self.write_log(jid,'\n'+j['message']+'\n')
        finally:
            j['finished']=time.time()
            with self.lock:
                atomic(self.jobdir(jid)/'job.json',enc(j)); self.running=None; self.proc=None
    def artifact(self,ref):
        need(isinstance(ref,str) and '/' in ref,'Choose a fresh exported script'); jid,name=ref.split('/',1)
        need(re.fullmatch(r'[A-Za-z0-9][A-Za-z0-9_.-]{0,127}\.plutus',name),'Invalid artifact name')
        j=self.record(jid); need(j['status']=='pass' and j['op']=='compile','Artifact export did not succeed')
        a=next((x for x in j.get('result',{}).get('artifacts',[]) if x['ref']==ref),None); need(a,'Unknown exported artifact')
        p=safe(self.jobdir(jid),'artifacts/'+name); need(sha(p.read_bytes())==a['sha'],'Artifact modified on disk; recompile')
        return p,a
    def artifacts(self):
        out=[]
        for j in self.jobs():
            if j['status']=='pass' and j['op']=='compile': out.extend(j.get('result',{}).get('artifacts',[]))
        if not out: return out
        stamp=self.stamp()
        return [{**a,'fresh':a.get('stamp')==stamp} for a in out]
    def execute(self,jid,d):
        op=d['op']; p=self.jobdir(jid); cat=self.catalog(); jobs=integer(d.get('jobs',2),1,16); target=d.get('target','all')
        if self.cancelled: raise Problem('Cancelled')
        if op.startswith('node-'):
            need(self.managed_preprod and self.args.network=='preprod','Managed Preprod only')
            need(d.get('review')=='PREPROD','Confirm the managed Preprod operation')
            command=['python3',str(STUDIO_DIR/'manage-preprod.py'),'--project',str(self.root)]
            if op=='node-bootstrap':
                volume=d.get('volume') or ''
                need(isinstance(volume,str) and (not volume or re.fullmatch(r'coxy-preprod-[0-9a-f]{12}-mithril-[0-9]{10,16}',volume)),'Invalid volume')
                self.run(jid,command+['bootstrap',volume],timeout=2400);return {}
            if op=='node-setup-all':
                # Persist per-stage results so the dashboard is not confused by an aggregate job.
                volume=d.get('volume') or '';need(isinstance(volume,str) and (not volume or re.fullmatch(r'coxy-preprod-[0-9a-f]{12}-mithril-[0-9]{10,16}',volume)),'Invalid volume')
                progress={'job':jid,'steps':{},'started':time.time()};path=safe(self.state,'setup-progress.json')
                def step(name,fn):
                    progress['steps'][name]={'status':'running','at':time.time()};atomic(path,enc(progress));self.write_log(jid,'\nSetup step: '+name+'\n')
                    try:fn()
                    except BaseException:
                        progress['steps'][name]={'status':'fail','at':time.time()};atomic(path,enc(progress));raise
                    progress['steps'][name]={'status':'pass','at':time.time()};atomic(path,enc(progress))
                step('node',lambda:self.run(jid,command+(['bootstrap',volume] if volume else ['start']),timeout=2400))
                step('wallet',lambda:self.run(jid,command+['wallet'],timeout=2400))
                step('doctor',lambda:self.cabal_run(jid,[],jobs))
                if not d.get('skipUpdate',False):step('update',lambda:self.cabal_run(jid,['update'],jobs))
                step('build',lambda:self.cabal_run(jid,['build','all','-j'+str(jobs)],jobs))
                step('test',lambda:self.cabal_run(jid,['test','all','--test-show-details=direct','-j'+str(jobs)],jobs))
                step('ready',lambda:self.run(jid,command+['finish'],timeout=28800))
                return {'message':'Compiler checks, build and tests passed; Preprod ready. Fund the local test wallet using the faucet and prepare collateral.'}
            action={'node-start':'start','node-activate':'activate','node-stop':'stop','node-wallet':'wallet'}.get(op)
            need(action,'Unknown node operation');self.run(jid,command+[action],timeout=2400);return {}
        if op=='doctor':
            self.cabal_run(jid,[],jobs)
            if self.cli: self.cardano(jid,['--version'])
            return {'message':'Compiler check passed. Cardano node connectivity is checked separately.'}
        if op=='update': self.cabal_run(jid,['update'],jobs); return {}
        if op=='check': self.cabal_run(jid,['check'],jobs); return {}
        if op=='build':
            import diagnostics
            need(target in diagnostics.build_targets(self),'Unknown build target')
            self.cabal_run(jid,['build',target,'-j'+str(jobs)],jobs); return {}
        if op=='test':
            need(target=='all' or target in [x['name'] for x in cat['tests']],'Unknown test suite')
            before=self.stamp();self.cabal_run(jid,['test',target,'--test-show-details=direct','-j'+str(jobs)],jobs); need(before==self.stamp(),'Source changed during test; rerun'); return {'stamp':before}
        if op=='compile':
            need(target in [x['name'] for x in cat['targets']],'Unknown exporter')
            before=self.stamp(); a=p/'artifacts'; a.mkdir()
            export_args=[str(a)]
            params=d.get('dexParams')
            if params is not None:
                need(target in ['stableswap','v4-pool'] and isinstance(params,dict),'Only DEX exporters support parameterized Studio export')
                seed=utxo(params.get('seed')); txid,ix=seed.split('#'); owner=params.get('owner'); need(isinstance(owner,str) and re.fullmatch(r'[a-fA-F0-9]{56}',owner),'Owner must be a 28-byte public payment key hash')
                a1=asset(params.get('assetA')); a2=asset(params.get('assetB')); ac,_,at=a1.partition('.'); bc,_,bt=a2.partition('.')
                need(a1!=a2,'Select two different assets')
                if target=='stableswap':
                    curve=[str(integer(params.get(k),1 if k!='fee' else 0)) for k in ['amp','scaleA','scaleB','fee']]
                else:
                    curve=[str(integer(params.get(k),1)) for k in ['virtualA','virtualB','lowerPrice','upperPrice']]
                    if params.get('feeMode','fixed')=='fixed': curve+=['fixed',str(integer(params.get('fee'),0,9999))]
                    else:
                        hook=params.get('feeSigner'); need(isinstance(hook,str) and re.fullmatch(r'[a-fA-F0-9]{56}',hook),'Fee signer must be a public payment key hash')
                        curve+=['authorized',hook,str(integer(params.get('feeMin'),0,9999)),str(integer(params.get('feeMax'),0,9999))]
                export_args=['--params',str(a),txid,ix,owner,ac,at,bc,bt,*curve]
            self.cabal_run(jid,['run','exe:compile-'+target,'-j'+str(jobs),'--',*export_args],jobs)
            need(before==self.stamp(),'Source changed while compiling; recompile')
            artifacts=[]
            for f in sorted(a.glob('*.plutus')):
                if f.is_symlink(): continue
                e=read_json(f); need(e.get('type') in ('PlutusScriptV1','PlutusScriptV2','PlutusScriptV3','PlutusScriptV4'),'Not a Plutus text envelope')
                h=e.get('cborHex',''); need(isinstance(h,str) and len(h)>0 and len(h)%2==0 and HEX.fullmatch(h),'Invalid script CBOR hex')
                hashfile=f.with_suffix('.script-hash.hex'); hx=read_text(hashfile).strip() if hashfile.is_file() and not hashfile.is_symlink() else ''
                role='policy' if 'policy' in f.stem or 'universal-mint' in f.stem else 'validator'
                if f.name==target+'-validator.plutus' and safe(self.state,'designer-registered/'+target+'.json').is_file():role='validator'
                artifacts.append({'ref':jid+'/'+f.name,'name':f.name,'target':target,'type':e['type'],'bytes':len(h)//2,'sha':sha(f.read_bytes()),'scriptHash':hx if re.fullmatch(r'[a-fA-F0-9]{56}',hx) else '', 'role':role,'sample':('example' in f.name.lower() or 'demo' in f.name.lower() or target=='amm'),'stamp':before})
            need(artifacts or target=='starter','Exporter produced no .plutus artifacts')
            data_files=[]
            for f in sorted(a.glob('*.json')):
                if not f.is_symlink() and re.fullmatch(r'[A-Za-z0-9][A-Za-z0-9_.-]{0,127}-(?:initial-datum|mint-redeemer)\.json',f.name):
                    valid_data(read_json(f)); data_files.append(f.name)
            return {'artifacts':artifacts,'dataFiles':data_files,'decodeOnly':not artifacts}
        if op=='helios-install':return helios_runtime.check(self,jid,install=True)
        if op=='helios-check':return helios_runtime.check(self,jid)
        if op=='helios-build':return helios_runtime.build(self,jid,d)
        if op=='helios-export':return helios_runtime.export(self,jid,d)
        if op=='lucid-install':return lucid_runtime.check(self,jid,install=True)
        if op=='lucid-check':return lucid_runtime.check(self,jid)
        if op=='lucid-build':return lucid_runtime.build(self,jid,d)
        if op=='lucid-export':return lucid_runtime.export(self,jid,d)
        if op=='plan-resolve':
            return transaction_plan.resolve_live(self,jid,d)
        if op=='designer-resolve':return designer.resolve_terminal(self,jid,d,utxo,addr,lambda pkh:bech32_address('addr_test',bytes.fromhex('60'+pkh)),valid_data,value_string)
        if op=='tip': return {'tip':self.cardano(jid,['conway','query','tip'],net=True,cap=True)}
        if op=='utxos':
            path=p/'utxos.json'; self.cardano(jid,['conway','query','utxo','--address',addr(d.get('address')),'--out-file',path],net=True)
            return {'utxos':read_json(path)}
        if op=='address':
            script,a=self.artifact(d.get('artifact'))
            if a['role']=='policy':
                if self.cli: return {'policyId':self.cardano(jid,['conway','transaction','policyid','--script-file',script],cap=True)}
                need(a['scriptHash'],'Install cardano-cli or export a script hash'); return {'policyId':a['scriptHash'],'message':'Exported hash; verify using cardano-cli.'}
            if self.cli: return {'address':self.cardano(jid,['address','build','--payment-script-file',script],net=True,cap=True,offline=True)}
            need(a['scriptHash'],'Install cardano-cli or export a script hash')
            return {'address':bech32_address('addr_test',bytes.fromhex('70'+a['scriptHash'])),'message':'Derived from exported script hash; verify with cardano-cli before funding.'}
        if op=='tx':
            if 'plan' in d:return transaction_plan.build(self,jid,d)
            if d.get('kind')=='wallet-split':return self.split_wallet(jid,d)
            return self.build_tx(jid,d)
        if op=='submit': return self.submit(jid,d)
        if op=='confirm':
            txid=d.get('txid'); need(isinstance(txid,str) and re.fullmatch(r'[0-9a-fA-F]{64}',txid),'Invalid tx id'); ix=integer(d.get('index',0),0,65535)
            path=p/'utxos.json'; self.cardano(jid,['conway','query','utxo','--tx-in',txid+'#'+str(ix),'--out-file',path],net=True)
            r=read_json(path); return {'found':bool(r),'utxos':r,'message':'Output found on node' if r else 'Output not found: may be pending, spent, or unknown. Not proof of rejection.'}
        raise Problem('Unknown operation')
    def build_tx(self,jid,d):
        p=self.jobdir(jid); kind=d.get('kind'); need(kind in ['publish','lock','spend','mint'],'Unsupported transaction kind')
        need(d.get('review')=='TESTNET','Confirm TESTNET after reviewing script and parameters')
        script,a=self.artifact(d.get('artifact')); need(a['stamp']==self.stamp(),'Source changed since export; compile again before building transactions')
        gate=designer.transaction_guard(self,a['target']); need(gate is None or gate['ok'], '; '.join(gate['reasons']) if gate else '')
        if kind=='lock' and gate is not None:designer.check_lock_datum(self,a['target'],d.get('datum'),valid_data)
        change=addr(d.get('change'),key=True); inputs=d.get('inputs',[]); need(isinstance(inputs,list) and 1<=len(inputs)<=20,'Select 1–20 funding UTxOs'); ins=[utxo(x) for x in inputs]; need(len(set(ins))==len(ins),'Duplicate funding inputs')
        w=self.public_wallet()
        if w and change==w['address']:
            wf=p/'utxos.json';self.cardano(jid,['conway','query','utxo','--address',change,'--out-file',wf],net=True)
            owned=read_json(wf)
            need(all(isinstance(owned.get(x),dict) and owned[x].get('address')==change for x in ins),'Funding inputs must belong to the connected test wallet and remain unspent')
            if kind in ['spend','mint']:
                colref=utxo(d.get('collateral'));c=owned.get(colref,{});v=c.get('value',{})
                need(c.get('address')==change and isinstance(v,dict) and set(v)=={'lovelace'} and type(v['lovelace']) is int and v['lovelace']>0,'Select separate pure-ADA collateral owned by the connected wallet')
        args=['conway','transaction','build'];
        for x in ins: args+=['--tx-in',x]
        if kind in ['lock','spend']: need(a['role']=='validator','Select a spending validator, not a minting policy')
        if kind=='mint': need(a['role']=='policy','Select a minting policy')
        script_address=None
        if kind=='lock': script_address=self.cardano(jid,['address','build','--payment-script-file',script],net=True,cap=True,offline=True); addr(script_address)
        if kind=='publish':
            args+=['--tx-out',change+'+'+value_string({'lovelace':d.get('lovelace'),'assets':{}}),'--tx-out-reference-script-file',script]
        if kind=='lock':
            atomic(p/'datum.json',enc(valid_data(d.get('datum')))); args+=['--tx-out',script_address+'+'+value_string({'lovelace':d.get('lovelace'),'assets':d.get('assets',{})}),'--tx-out-inline-datum-file',p/'datum.json']
        if kind in ['spend','mint']:
            col=utxo(d.get('collateral')); need(col not in ins,'Collateral must be a separate ADA-only key-controlled UTxO')
            atomic(p/'redeemer.json',enc(valid_data(d.get('redeemer'))))
            if kind=='spend':
                si=utxo(d.get('scriptInput')); need(si not in ins and si!=col,'Duplicate script input or collateral'); args+=['--tx-in',si,'--tx-in-script-file',script,'--tx-in-inline-datum-present','--tx-in-redeemer-file',p/'redeemer.json']
            else:
                pid=self.cardano(jid,['conway','transaction','policyid','--script-file',script],cap=True); need(re.fullmatch(r'[a-fA-F0-9]{56}',pid),'Cannot derive minting policy ID')
                mint=d.get('mint'); need(isinstance(mint,dict) and 1<=len(mint)<=32,'Provide mint/burn token-name map'); parts=[]
                for token,n in mint.items():
                    need(isinstance(token,str) and len(token)<=64 and len(token)%2==0 and HEX.fullmatch(token),'Token name must be hex'); integer(n,-2**63+1,2**63-1); need(n!=0,'Zero mint quantity'); parts.append(str(n)+' '+pid+('.'+token if token else ''))
                args+=['--mint','+'.join(parts),'--mint-script-file',script,'--mint-redeemer-file',p/'redeemer.json']
            args+=['--tx-in-collateral',col]
            outputs=d.get('outputs'); need(isinstance(outputs,list) and 1<=len(outputs)<=20,'Specify one or more outputs')
            for i,o in enumerate(outputs):
                need(isinstance(o,dict),'Invalid output'); args+=['--tx-out',addr(o.get('address'))+'+'+value_string(o)]
                if 'datum' in o:
                    file=p/f'datum-{i}.json'; atomic(file,enc(valid_data(o['datum']))); args+=['--tx-out-inline-datum-file',file]
        signers=d.get('signers',[]); need(isinstance(signers,list) and len(signers)<=20,'Invalid signer list')
        for s in signers:
            need(isinstance(s,str) and re.fullmatch(r'[a-fA-F0-9]{56}',s),'Required signer must be a 28-byte public payment key hash'); args+=['--required-signer-hash',s]
        for key,flag in [('validFrom','--invalid-before'),('validUntil','--invalid-hereafter')]:
            if d.get(key) is not None: args+=[flag,str(integer(d[key]))]
        if d.get('validFrom') is not None and d.get('validUntil') is not None: need(d['validFrom']<d['validUntil'],'Invalid validity interval')
        args+=['--change-address',change,'--out-file',p/'tx.body']
        self.cardano(jid,args,net=True,timeout=300)
        body=p/'tx.body'; need(body.is_file(),'CLI produced no transaction body')
        txid=self.cardano(jid,['conway','transaction','txid','--tx-body-file',body],cap=True); need(re.fullmatch(r'[a-fA-F0-9]{64}',txid),'Cannot derive transaction ID')
        # View command is useful but CLI versions differ; do not invalidate a valid body on view error.
        try: view=self.cardano(jid,['debug','transaction','view','--tx-body-file',body],cap=True)
        except Problem:
            need(not self.cancelled,'Job cancelled')
            view='View command unavailable in installed CLI. Review the downloaded body in your external signer.'
        return {'txid':txid,'bodySha':sha(body.read_bytes()),'kind':kind,'artifact':a['ref'],'network':self.args.network,'scriptAddress':script_address,'changeAddress':change,'view':view,'message':'Unsigned transaction only. Review and sign in your own wallet/CLI.'}
    def public_wallet(self):
        if self.args.network!='preprod' or not self.managed_preprod:return None
        import preprod
        return preprod.public_wallet(self.root)
    def node_status(self):
        if not self.managed_preprod:return {'state':'external','ready':False,'message':'External node: use Check node tip'}
        import preprod
        return preprod.status(self.root)
    def split_wallet(self,jid,d):
        # A normal self-payment with change: reserve 5 ADA in one pure-ADA output.
        need(d.get('review')=='TESTNET','Type TESTNET before building a collateral split')
        w=self.public_wallet();need(w,'Create the dedicated Preprod test wallet first')
        change=w['address'];p=self.jobdir(jid);input_ref=utxo(d.get('input'))
        ufile=p/'utxos.json';self.cardano(jid,['conway','query','utxo','--address',change,'--out-file',ufile],net=True)
        u=read_json(ufile).get(input_ref);need(isinstance(u,dict) and u.get('address')==change,'Funding input not found at connected test wallet')
        v=u.get('value');need(isinstance(v,dict) and set(v)=={'lovelace'} and type(v['lovelace']) is int and v['lovelace']>=10_000_000,'Select a pure-ADA UTxO with at least 10 test ADA')
        self.cardano(jid,['conway','transaction','build','--tx-in',input_ref,'--tx-out',change+'+5000000','--change-address',change,'--out-file',p/'tx.body'],net=True,timeout=300)
        body=p/'tx.body';need(body.is_file(),'CLI produced no transaction body');txid=self.cardano(jid,['conway','transaction','txid','--tx-body-file',body],cap=True);need(re.fullmatch(r'[a-fA-F0-9]{64}',txid),'Cannot derive transaction ID')
        view=self.cardano(jid,['debug','transaction','view','--tx-body-file',body],cap=True)
        return {'txid':txid,'bodySha':sha(body.read_bytes()),'kind':'wallet-split','network':'preprod','changeAddress':change,'view':view,'message':'Unsigned collateral preparation: one 5 tADA self-output plus change. Review, sign, submit and confirm before use.'}
    def submit(self,jid,d):
        need(self.args.enable_submit,'Submission disabled. Restart with --enable-submit if desired; external submission remains possible')
        source=d.get('buildJob'); j=self.record(source); need(j['status']=='pass' and j['op']=='tx' and j['network']==self.args.network,'Select a successful build on this network')
        expected=j['result']['txid']; need(d.get('confirm')==expected,'Type the exact transaction ID to authorize submission')
        # One actual network attempt per transaction ID; unknown outcome is not safe to retry.
        for prior in safe(self.state,'jobs').iterdir():
            if ID.fullmatch(prior.name) and not prior.is_symlink():
                attempt=prior/'submission-attempt.json'
                if attempt.is_file() and not attempt.is_symlink():
                    need(read_json(attempt).get('txid')!=expected,'Submission already attempted. Check chain before taking any external action.')
        signed=d.get('signed')
        if d.get('localWallet') is True:
            w=self.public_wallet();need(w and j['result'].get('changeAddress')==w['address'],'Not a connected test-wallet build')
            f=safe(self.jobdir(source),'test-wallet.signed');need(f.is_file() and f.stat().st_size<=MAX_BODY,'Run the terminal signer first');signed=read_json(f)
        need(isinstance(signed,dict) and set(signed)<= {'type','description','cborHex'} and re.fullmatch(r'(?:Witnessed )?Tx (?:ConwayEra|DijkstraEra|BabbageEra)',str(signed.get('type',''))),'Only a signed public transaction text envelope is accepted, never key files')
        h=signed.get('cborHex'); need(isinstance(h,str) and 0<len(h)<=MAX_BODY and len(h)%2==0 and HEX.fullmatch(h),'Invalid signed transaction')
        # Ephemeral public signed transaction; never accept a user-supplied filesystem path.
        p=self.jobdir(jid); f=p/'signed.tx'; atomic(f,enc(signed))
        try:
            actual=self.cardano(jid,['conway','transaction','txid','--tx-file',f],cap=True); need(actual==expected,'Signed transaction body does not match reviewed draft')
            atomic(p/'submission-attempt.json',enc({'txid':expected,'network':self.args.network,'time':time.time()}))
            self.cardano(jid,['conway','transaction','submit','--tx-file',f],net=True,timeout=120)
        finally: f.unlink(missing_ok=True)
        return {'txid':expected,'message':'Node accepted submission; confirmation is separate. Check output on node.'}
    def dapp(self,d):
        with self.lock:
            self.idle(); title=d.get('title'); need(isinstance(title,str) and 1<=len(title.strip())<=80,'Enter a dApp title')
            script,a=self.artifact(d.get('artifact')); kind=d.get('kind'); need(kind in ['publish','lock','spend','mint'],'Choose an action')
            need((kind!='mint' or a['role']=='policy') and (kind not in ['lock','spend'] or a['role']=='validator'),'Artifact role does not match action')
            fs=d.get('fields',[]); need(isinstance(fs,list) and len(fs)<=40,'Too many fields'); normalized=[]
            for f in fs:
                need(isinstance(f,dict),'Invalid field'); label=f.get('label'); dest=f.get('dest'); typ=f.get('type')
                need(isinstance(label,str) and 1<=len(label)<=80 and dest in ['datum','redeemer'] and typ in ['int','bytes','pkh','bool'],'Invalid field definition')
                normalized.append({'label':label,'dest':dest,'type':typ})
            config={'title':title,'artifact':a,'network':self.args.network,'kind':kind,'datumIndex':integer(d.get('datumIndex',0),0,10000),'redeemerIndex':integer(d.get('redeemerIndex',0),0,10000),'fields':normalized,'version':VERSION}
            did=uuid.uuid4().hex; dest=safe(self.state,'dapps/'+did); dest.mkdir(mode=0o700); config['id']=did
            files={'index.html':(WEB/'dapp.html').read_bytes(),'style.css':(WEB/'dapp.css').read_bytes(),'app.js':(WEB/'dapp.js').read_bytes(),'tx.js':(WEB/'tx.js').read_bytes(),'api.js':(WEB/'api.js').read_bytes(),'config.js':b'window.COX_CONFIG = '+enc(config)+b';\n','manifest.json':enc(config),'contract.plutus':script.read_bytes(),'README.txt':('Coxy Plutus Studio dApp\nOpen index.html via a static local HTTP server or file. Hosted mode exports public transaction recipes only; no signing and no remote access to Studio.\nFor live transaction construction use the generated dApp link inside your original Studio. Review datum/redeemer indices, inputs, outputs and validator constraints. Testnet only.\n').encode()}
            for name,data in files.items(): atomic(safe(dest,name),data)
            return {'id':did,'title':title,'url':'/dapps/'+did+'/index.html','download':'/api/download?kind=dapp&id='+did}
    def list_dapps(self):
        out=[]
        for p in safe(self.state,'dapps').iterdir():
            if ID.fullmatch(p.name) and p.is_dir() and not p.is_symlink() and not (p/'manifest.json').is_symlink():
                try:
                    d=read_json(p/'manifest.json'); out.append({'id':p.name,'title':d['title'],'url':'/dapps/'+p.name+'/index.html','download':'/api/download?kind=dapp&id='+p.name})
                except (ValueError,OSError,KeyError): pass
        return out
    def dapp_dir(self,did):
        need(isinstance(did,str) and ID.fullmatch(did),'Invalid dApp ID'); p=safe(self.state,'dapps/'+did); need(p.is_dir(),'dApp not found'); return p

import builder as advanced
advanced.configure((need,safe,atomic,enc,sha,read_json,read_text),WEB)
import designer
designer.configure((need,safe,atomic,enc,sha,read_json,read_text))
import blueprint
blueprint.configure(need,valid_data)
import transaction_plan
transaction_plan.configure(sys.modules[__name__])
import lucid_runtime
import helios_runtime

class Handler(BaseHTTPRequestHandler):
    server_version='CoxyPlutusStudio/'+VERSION
    def log_message(self,format,*args): pass
    @property
    def studio(self): return self.server.studio
    def check(self,mutation=False):
        host=self.headers.get('Host',''); need(host in (f'127.0.0.1:{self.server.server_port}',f'localhost:{self.server.server_port}'),'Invalid Host')
        origin=self.headers.get('Origin'); need(not origin or origin=='http://'+host,'Cross-origin access denied')
        need(self.headers.get('Sec-Fetch-Site','same-origin') in ('same-origin','none'),'Cross-site access denied')
        if mutation: need(secrets.compare_digest(self.headers.get('X-Studio-Token',''),self.studio.token),'Invalid Studio session')
    def send(self,data,content='application/json; charset=utf-8',status=200,filename=None):
        if isinstance(data,(dict,list)): data=enc(data)
        elif isinstance(data,str): data=data.encode()
        self.send_response(status); self.send_header('Content-Type',content); self.send_header('Content-Length',str(len(data)))
        self.send_header('Cache-Control','no-store'); self.send_header('X-Content-Type-Options','nosniff'); self.send_header('X-Frame-Options','DENY'); self.send_header('Referrer-Policy','no-referrer')
        self.send_header('Content-Security-Policy',"default-src 'self'; script-src 'self'; style-src 'self' 'unsafe-inline'; font-src 'self'; worker-src 'self'; img-src 'self' data:; connect-src 'self'; object-src 'none'; base-uri 'none'; frame-ancestors 'none'; form-action 'self'")
        if filename: self.send_header('Content-Disposition','attachment; filename="'+filename+'"')
        self.end_headers(); self.wfile.write(data)
    def error(self,e):
        try: self.send({'error':str(e)},status=400)
        except (BrokenPipeError,ConnectionResetError): pass
    def do_GET(self):
        try:
            self.check(); u=urlsplit(self.path); path=unquote(u.path); q={k:v[0] for k,v in parse_qs(u.query).items()}; s=self.studio
            if path=='/api/session': return self.send({'token':s.token,'network':s.args.network,'enableSubmit':s.args.enable_submit,'version':VERSION,'managedPreprod':s.managed_preprod})
            if path=='/api/test-wallet': return self.send({'wallet':s.public_wallet()})
            if path=='/api/node-status': return self.send(s.node_status())
            if path=='/api/prerequisites':
                import node_manager
                return self.send(node_manager.dashboard(s))
            if path=='/api/catalog': return self.send(s.catalog())
            if path=='/api/source': return self.send(s.source(q.get('path')))
            if path=='/api/jobs': return self.send({'jobs':s.jobs(),'running':s.running})
            if path=='/api/diagnostics':
                import diagnostics
                return self.send(diagnostics.report(s,q.get('id')))
            if path=='/api/console-targets':
                import diagnostics
                return self.send({'buildTargets':diagnostics.build_targets(s)})
            if path=='/api/job': return self.send(s.tail(q.get('id'),int(q.get('offset','0'))))
            if path=='/api/artifacts': return self.send({'artifacts':s.artifacts()})
            if path=='/api/helios/status':return self.send(helios_runtime.status(s))
            if path=='/api/lucid/status':return self.send(lucid_runtime.status(s))
            if path=='/api/transaction-plan/catalog':return self.send(transaction_plan.metadata())
            if path=='/api/blueprint/source': return self.send(blueprint.inventory(s,q.get('target')))
            if path=='/api/designer/catalog': return self.send({**designer.CAT,'types':designer.TYPES,'rules':designer.RULES,'blocks':designer.BLOCKS})
            if path=='/api/designer/projects': return self.send(designer.list_specs(s))
            if path=='/api/designer/project': return self.send(designer.load(s,q.get('id')))
            if path=='/api/designer/template': return self.send(designer.quick_claim() if q.get('industry')=='quick-claim' else designer.make_draft(q.get('industry')))
            if path=='/api/designer/import': return self.send(designer.imported(s,q.get('target')))
            if path=='/api/designer/zip': return self.send(designer.export(s,q.get('id')),'application/zip',filename='coxy-contract-design.zip')
            if path=='/api/builder/hints': return self.send(advanced.hints(s,q.get('ref')))
            if path=='/api/builder/projects': return self.send(advanced.projects(s))
            if path=='/api/builder/project': return self.send(advanced.load(s,q.get('id')))
            if path=='/api/builder/zip': return self.send(advanced.download(s,q.get('id')),'application/zip',filename='coxy-builder-'+q['id'][:8]+'.zip')
            if path.startswith('/runtime/'):
                parts=path.split('/'); need(len(parts)==4,'Invalid runtime path')
                return self.send(advanced.runtime(s,parts[2],parts[3]),mimetypes.guess_type(parts[3])[0] or 'application/octet-stream')
            if path.startswith('/vendor/monaco/'):
                p=safe(WEB,path.lstrip('/')); need(p.is_file() and p.suffix in ('.js','.css','.ttf','.txt'),'Unknown editor asset')
                return self.send(p.read_bytes(),mimetypes.guess_type(p.name)[0] or 'application/octet-stream')
            if path=='/api/dapps': return self.send({'dapps':s.list_dapps()})
            if path=='/api/download':
                kind=q.get('kind'); jid=q.get('id')
                if kind=='script':
                    p,a=s.artifact(q.get('ref')); return self.send(p.read_bytes(),'application/octet-stream',filename=p.name)
                if kind=='dapp':
                    p=s.dapp_dir(jid); buf=io.BytesIO()
                    with zipfile.ZipFile(buf,'w',zipfile.ZIP_DEFLATED) as z:
                        for name in ['index.html','style.css','app.js','tx.js','api.js','config.js','manifest.json','contract.plutus','README.txt']:
                            z.writestr(name,safe(p,name).read_bytes())
                    return self.send(buf.getvalue(),'application/zip',filename='coxy-dapp-'+jid[:8]+'.zip')
                p=s.jobdir(jid); j=s.record(jid)
                if kind=='log': return self.send(safe(p,'output.log').read_bytes(),'text/plain; charset=utf-8',filename='studio-'+jid[:8]+'.log')
                if kind in ('helios-cbor','helios-snapshot','helios-kit'):
                    name,op,key,mime={'helios-cbor':('unsigned.cbor.hex','helios-build','cborSha','text/plain; charset=utf-8'),'helios-snapshot':('helios-snapshot.json','helios-build','snapshotSha','application/json'),'helios-kit':('helios-kit.zip','helios-export','zipSha','application/zip')}[kind];need(j['op']==op and j['status']=='pass','No successful Helios job');f=safe(p,name);need(sha(f.read_bytes())==j['result'][key],'Helios result modified on disk');return self.send(f.read_bytes(),mime,filename=name)
                if kind in ('lucid-cbor','lucid-snapshot','lucid-kit'):
                    name,op,key,mime={'lucid-cbor':('unsigned.cbor.hex','lucid-build','cborSha','text/plain; charset=utf-8'),'lucid-snapshot':('lucid-snapshot.json','lucid-build','snapshotSha','application/json'),'lucid-kit':('lucid-kit.zip','lucid-export','zipSha','application/zip')}[kind];need(j['op']==op and j['status']=='pass','No successful Lucid job');f=safe(p,name);need(sha(f.read_bytes())==j['result'][key],'Lucid result modified on disk');return self.send(f.read_bytes(),mime,filename=name)
                if kind=='body':
                    need(j['op']=='tx' and j['status']=='pass','No successful unsigned transaction'); f=safe(p,'tx.body'); need(sha(f.read_bytes())==j['result']['bodySha'],'Transaction body changed'); return self.send(f.read_bytes(),'application/octet-stream',filename='tx-'+jid[:8]+'.body')
                if kind=='artifacts':
                    need(j['op']=='compile' and j['status']=='pass','No successful compile'); buf=io.BytesIO()
                    with zipfile.ZipFile(buf,'w',zipfile.ZIP_DEFLATED) as z:
                        for a in j['result']['artifacts']:
                            f,_=s.artifact(a['ref']); z.writestr(f.name,f.read_bytes())
                            for ext in ['.cbor.hex','.script-hash.hex']:
                                f2=f.with_suffix(ext)
                                if f2.is_file() and not f2.is_symlink(): z.writestr(f2.name,f2.read_bytes())
                        for name in j['result'].get('dataFiles',[]):
                            f=safe(p,'artifacts/'+name); z.writestr(name,f.read_bytes())
                        z.writestr('manifest.json',enc(j['result']))
                    return self.send(buf.getvalue(),'application/zip',filename='plutus-'+jid[:8]+'.zip')
                raise Problem('Unknown download')
            if path.startswith('/dapps/'):
                parts=path.split('/'); need(len(parts)==4 and parts[3] in ['index.html','style.css','app.js','tx.js','api.js','config.js','manifest.json','contract.plutus'],'Unknown dApp file')
                p=safe(s.dapp_dir(parts[2]),parts[3]); return self.send(p.read_bytes(),mimetypes.guess_type(p.name)[0] or 'application/octet-stream')
            name='index.html' if path=='/' else path.lstrip('/')
            need(name in ['index.html','style.css','studio.js','api.js','tx.js','builder-ui.js','builder-ui.css','editor-host.js','prerequisites.js','prerequisites.css','diagnostics.js','diagnostics.css','designer-ui.js','designer-ui.css','blueprint-ui.js','schema-form.js','schema-form.css','transaction-plan.js','transaction-plan.css'],'Unknown Studio path')
            p=WEB/name; return self.send(p.read_bytes(),mimetypes.guess_type(p.name)[0] or 'application/octet-stream')
        except (Problem,ValueError,OSError,TypeError,KeyError) as e: self.error(e)
    def do_POST(self):
        try:
            self.check(True); need(self.headers.get('Content-Type','').split(';')[0]=='application/json','JSON required'); n=int(self.headers.get('Content-Length','0')); need(0<n<=MAX_BODY,'Request exceeds limit'); d=json.loads(self.rfile.read(n)); need(isinstance(d,dict),'JSON object required'); s=self.studio; p=urlsplit(self.path).path
            if p=='/api/lucid/deadline':return self.send({'slot':lucid_runtime.deadline_slot(s.args.network,d.get('milliseconds'),d.get('direction'))})
            if p=='/api/transaction-plan/check':return self.send({'plan':transaction_plan.normalize(d.get('plan'))})
            if p=='/api/transaction-plan/preview':return self.send(transaction_plan.resolve(s,d.get('plan'),d.get('values')))
            if p=='/api/blueprint/inspect': return self.send(blueprint.inspect(d.get('blueprint')))
            if p=='/api/blueprint/generate': return self.send(blueprint.source_doc(s,d))
            if p=='/api/blueprint/validate': return self.send({'value':blueprint.validate_value(d['binding'],d['value']),'schemaMatch':True})
            if p=='/api/blueprint/forms': return self.send(blueprint.make_forms(s,d))
            if p=='/api/designer/preview': return self.send(designer.generate(d.get('spec')))
            if p=='/api/designer/save': return self.send(designer.save(s,d))
            if p=='/api/designer/register': return self.send(designer.register(s,d))
            if p=='/api/designer/blueprint': return self.send(designer.linked_blueprint(s,d))
            if p=='/api/designer/forms': return self.send(designer.to_builder(s,d))
            if p=='/api/designer/import-forms': return self.send(designer.import_forms(s,d))
            if p=='/api/builder/save': return self.send(advanced.save(s,d))
            if p=='/api/builder/readiness': return self.send(advanced.readiness(s,d.get('draft')))
            if p=='/api/builder/source': return self.send(advanced.source(s,d))
            if p=='/api/save': return self.send(s.save(d))
            if p=='/api/create': return self.send(s.create(d))
            if p=='/api/console':
                import diagnostics
                return self.send(s.start(diagnostics.parse_command(s,d.get('command'))))
            if p=='/api/job': return self.send(s.start(d))
            if p=='/api/cancel': return self.send(s.cancel(d.get('id')))
            if p=='/api/dapp': return self.send(s.dapp(d))
            raise Problem('Unknown operation')
        except (Problem,ValueError,OSError,TypeError,KeyError) as e: self.error(e)

def main():
    p=argparse.ArgumentParser(description='Local Coxy Plutus Studio — testnet only')
    p.add_argument('--version',action='version',version='Coxy Plutus Studio '+VERSION)
    p.add_argument('--project',required=True); p.add_argument('--port',type=int,default=8766); p.add_argument('--build-mode',choices=['auto','native','nix'],default='auto'); p.add_argument('--network',choices=['preprod','preview'],default='preprod'); p.add_argument('--cardano-cli'); p.add_argument('--node-socket'); p.add_argument('--enable-submit',action='store_true'); p.add_argument('--managed-preprod',action='store_true')
    args=p.parse_args(); need(1024<=args.port<=65535,'Choose a non-privileged port'); need(os.geteuid()!=0 or os.environ.get('COXY_STUDIO_TEST')=='1','Run as your normal user, not root')
    project=Path(args.project).resolve(); need(project.is_dir(),'Project not found'); need(safe(project,'coxy-plutus-nix.cabal').is_file(),'Not a Coxy Plutus workspace')
    state=safe(project,'.coxy-studio'); state.mkdir(mode=0o700,exist_ok=True)
    lock=safe(state,'studio.lock').open('a')
    try: fcntl.flock(lock.fileno(),fcntl.LOCK_EX|fcntl.LOCK_NB)
    except BlockingIOError: raise Problem('Another Studio is running for this project')
    s=Studio(args); server=ThreadingHTTPServer(('127.0.0.1',args.port),Handler); server.studio=s
    print(f'Coxy Plutus Studio {VERSION} | http://127.0.0.1:{args.port} | {args.network} | {s.mode} (built-in compiler runner)',flush=True)
    try: server.serve_forever()
    except KeyboardInterrupt: pass
    finally:
        if s.proc:
            try: os.killpg(s.proc.pid,signal.SIGTERM)
            except ProcessLookupError: pass
        server.server_close()
if __name__=='__main__':
    sys.modules.setdefault('server',sys.modules[__name__])
    try: main()
    except Problem as e: print('ERROR:',e,file=sys.stderr); sys.exit(1)
