#!/usr/bin/env python3
"""Local Preprod service management and explicit terminal test-wallet signer.
No secret material is returned to Studio. Do not use this test wallet on mainnet.
"""
import argparse, contextlib, fcntl, hashlib, json, os, re, shutil, subprocess, sys, time
from pathlib import Path
import server as m

IMAGE='ghcr.io/blinklabs-io/dingo:0.94.2'
MAGIC='1'
SOCKET='/ipc/dingo.socket'
FAUCET='https://docs.cardano.org/cardano-testnet/tools/faucet/'
DIGEST=re.compile(r'ghcr\.io/blinklabs-io/dingo@sha256:[0-9a-f]{64}\Z')

def command(args, timeout=60, capture=True, check=True):
    # Never accept commands from HTTP. All Docker arguments are constructed here.
    return subprocess.run([str(x) for x in args],check=check,timeout=timeout,text=True,stdout=subprocess.PIPE if capture else None,stderr=subprocess.PIPE if capture else None)

def docker(*args,**kw): return command(['docker',*args],**kw)

def ensure_local_docker():
    m.need(shutil.which('docker'),'Docker missing. Run setup-preprod.sh --install-docker')
    host=os.environ.get('DOCKER_HOST')
    if not host or os.environ.get('DOCKER_CONTEXT'):
        host=docker('context','inspect','--format','{{.Endpoints.docker.Host}}').stdout.strip()
    m.need(host.startswith('unix://'),'Use a local Linux Docker Engine; remote Docker is not supported')
    m.need(os.getuid()==1000,'This Docker profile requires host UID 1000 (the upstream Dingo image user). Use an external node for other UID layouts.')
    docker('info','--format','{{.ServerVersion}}')

def root_from(path):
    root=Path(path).resolve()
    m.need((root/'coxy-plutus-nix.cabal').is_file() and (root/'flake.lock').is_file(),'Not a Coxy Plutus workspace')
    state=m.safe(root,'.coxy-studio');state.mkdir(mode=0o700,exist_ok=True);os.chmod(state,0o700)
    return root

def names(root):
    # Persist the original node/wallet namespace even after moving the workspace.
    f=m.safe(root,'.coxy-studio/preprod.json')
    if f.is_file():
        r=m.read_json(f);base=r.get('container') if isinstance(r,dict) else None
        m.need(isinstance(base,str) and re.fullmatch(r'coxy-preprod-[0-9a-f]{12}',base) and r.get('ipc')==base+'-ipc','Invalid persisted Preprod identity')
        db=r.get('database');m.need(isinstance(db,str) and (db==base+'-db' or re.fullmatch(re.escape(base)+r'-mithril-[0-9]{10,16}',db)),'Invalid persisted database name')
        return base,db,base+'-ipc'
    base='coxy-preprod-'+hashlib.sha256(str(root).encode()).hexdigest()[:12]
    return base,base+'-db',base+'-ipc'

def settings(root):
    f=m.safe(root,'.coxy-studio/preprod.json')
    if not f.is_file():return None
    r=m.read_json(f);base,db,ipc=names(root)
    m.need(isinstance(r,dict) and r.get('network')=='preprod' and r.get('magic')==1 and r.get('container')==base and r.get('database')==db and r.get('ipc')==ipc and r.get('tag')==IMAGE and isinstance(r.get('image'),str) and DIGEST.fullmatch(r['image']),'Invalid Preprod service metadata')
    return r

def owned_container(cfg):
    # Never operate on a container just because it has a similar name.
    p=docker('container','inspect','--format','{{json .}}',cfg['container'],check=False)
    if p.returncode: return None
    r=json.loads(p.stdout);labels=r['Config'].get('Labels') or {}
    m.need(labels.get('org.coxy.preprod')==cfg['container'] and r['Config']['Image']==cfg['image'],'Container name collision or image mismatch; refusing to modify')
    m.need('CARDANO_NETWORK=preprod' in r['Config'].get('Env',[]) and 'CARDANO_BLOCK_PRODUCER=false' in r['Config'].get('Env',[]),'Container network or role mismatch')
    mounts={x.get('Destination'):x.get('Name') for x in r.get('Mounts',[])}
    m.need(mounts.get('/data/db')==cfg['database'] and mounts.get('/ipc')==cfg['ipc'],'Container database/socket volume mismatch')
    return r

def volume(root,name):
    p=docker('volume','inspect','--format','{{json .Labels}}',name,check=False)
    if p.returncode:docker('volume','create','--label','org.coxy.preprod='+names(root)[0],name)
    else:m.need((json.loads(p.stdout) or {}).get('org.coxy.preprod')==names(root)[0],'Volume name collision')

def start_node(root):
    import node_manager
    return node_manager.start(root)

def probe(cfg):
    c=owned_container(cfg)
    if not c or not c['State']['Running']:return {'state':'stopped','ready':False,'message':'Start the Preprod container'}
    health=docker('exec',cfg['container'],'wget','-q','-T','5','-O','-','http://127.0.0.1:12799/readyz',check=False,timeout=15)
    tip=docker('exec',cfg['container'],'cardano-cli','conway','query','tip','--testnet-magic','1',check=False,timeout=25)
    try:t=json.loads(tip.stdout) if tip.returncode==0 else None
    except ValueError:t=None
    ready=health.returncode==0 and isinstance(t,dict) and type(t.get('slot')) is int and t['slot']>0
    return {'state':'ready' if ready else 'syncing','ready':ready,'tip':t,'message':'Preprod tip and Dingo readiness passed' if ready else 'Node running; waiting for sync/readiness or socket connectivity'}

def status(root):
    cfg=settings(root)
    if not cfg:return {'state':'not-configured','ready':False,'message':'Run ./plutus-studio/setup-preprod.sh'}
    try:ensure_local_docker();return {**probe(cfg),'container':cfg['container'],'image':cfg['tag'],'network':'preprod'}
    except (OSError,ValueError,subprocess.SubprocessError,m.Problem):return {'state':'unavailable','ready':False,'message':'Docker or node unavailable. Run node status/logs in terminal.'}

def mount(source,target=None,readonly=False):
    source=str(source);target=str(target or source);m.need(',' not in source and ',' not in target,'Docker bind mount paths may not contain commas')
    return 'type=bind,source='+source+',target='+target+(',readonly' if readonly else '')

def isolated_cli(cfg,args,binds=(),node=False,capture=True,timeout=120):
    # No host network, docker socket, home directory, or project-wide mount.
    cmd=['run','--rm','--network','none','--user',f'{os.getuid()}:{os.getgid()}','--entrypoint','cardano-cli']
    if node:cmd+=['--mount','type=volume,source='+cfg['ipc']+',target=/ipc,readonly','-e','CARDANO_NODE_SOCKET_PATH='+SOCKET]
    for b in binds:cmd+=['--mount',b]
    return docker(*cmd,cfg['image'],*args,timeout=timeout,capture=capture)

# CLI bridge only accepts known public job paths and operations, never key files.
INPUT_FLAGS={'--payment-script-file','--script-file','--tx-in-script-file','--tx-in-redeemer-file','--tx-out-inline-datum-file','--tx-out-reference-script-file','--mint-script-file','--mint-redeemer-file','--tx-body-file','--tx-file'}
OUTPUT_NAMES={'utxos.json','tx.body'}
INPUT_NAMES={'tx.body','signed.tx','datum.json','redeemer.json'}
ALLOWED=[('--version',),('conway','query','tip'),('conway','query','utxo'),('conway','query','protocol-parameters'),('address','build'),('conway','transaction','policyid'),('conway','transaction','build'),('conway','transaction','txid'),('debug','transaction','view'),('conway','transaction','submit')]

def bridge_plan(root,args):
    m.need(any(tuple(args[:len(x)])==x for x in ALLOWED),'Unsupported public CLI operation')
    m.need('--mainnet' not in args and '--socket-path' not in args and not any('signing-key' in x or 'verification-key' in x for x in args),'Public CLI bridge refuses signing/key/mainnet options')
    for i,x in enumerate(args):
        if x=='--testnet-magic':m.need(i+1<len(args) and args[i+1]=='1','Preprod magic 1 required')
    root_jobs=m.safe(root,'.coxy-studio/jobs'); binds={}
    for i,x in enumerate(args):
        if not x.startswith('/'):continue
        flag=args[i-1] if i else ''
        p=Path(x);m.need(p.is_relative_to(root_jobs),'Public CLI bridge only mounts Studio job files')
        rel=p.relative_to(root_jobs);p=m.safe(root_jobs,str(rel));parts=rel.parts
        m.need(len(parts) in (2,3) and m.ID.fullmatch(parts[0]),'Invalid public job path')
        if flag=='--out-file':
            m.need(len(parts)==2 and p.name in OUTPUT_NAMES,'Invalid output filename'); m.need(not p.exists(),'Output file already exists');binds[p.parent]=False
        else:
            m.need(flag in INPUT_FLAGS and p.is_file(),'Unsupported CLI file argument')
            m.need((len(parts)==3 and parts[1]=='artifacts' and p.suffix=='.plutus') or (len(parts)==2 and (p.name in INPUT_NAMES or re.fullmatch(r'datum-[0-9]+\.json',p.name))),'Not an approved public file')
            binds.setdefault(p,True)
    # A writable output parent already contains its own datum/redeemer files.
    return [mount(p,readonly=ro) for p,ro in binds.items() if not (ro and p.parent in binds and binds[p.parent] is False)]

def cli_main():
    root=root_from(Path.cwd());cfg=settings(root);m.need(cfg,'Run Preprod setup first');args=sys.argv[1:];binds=bridge_plan(root,args)
    online=tuple(args[:2])==('conway','query') or tuple(args[:3]) in [('conway','transaction','build'),('conway','transaction','submit')]
    if online:m.need('--testnet-magic' in args,'Online operations must explicitly use Preprod magic 1')
    if online and tuple(args[:3])!=('conway','query','tip'):
        m.need(probe(cfg)['ready'],'Preprod node not ready; check sync in Wallet / node status')
    p=isolated_cli(cfg,args,binds,node=online,capture=False,timeout=330)
    return p.returncode

def wallet_dir(root):
    # Dedicated wallet outside project and outside Docker node mounts.
    home=Path.home()/'.local'/'share'/'coxy-plutus-test-wallets'
    home.mkdir(mode=0o700,parents=True,exist_ok=True);m.need(not home.is_symlink() and home.stat().st_uid==os.getuid(),'Unsafe wallet directory');os.chmod(home,0o700)
    d=home/names(root)[0];m.need(not d.is_symlink(),'Unsafe wallet directory');return d

def public_wallet(root):
    f=m.safe(root,'.coxy-studio/test-wallet.json')
    if not f.is_file():return None
    r=m.read_json(f);m.need(isinstance(r,dict) and set(r)=={'network','address','paymentKeyHash'} and r['network']=='preprod','Invalid public wallet record');m.addr(r['address'],key=True);m.need(isinstance(r['paymentKeyHash'],str) and re.fullmatch('[0-9a-f]{56}',r['paymentKeyHash']),'Invalid public payment key hash')
    # Compare actual enterprise address bytes to the public key hash.
    m.need(r['address']==m.bech32_address('addr_test',bytes.fromhex('60'+r['paymentKeyHash'])),'Wallet address does not match public key hash')
    return r

def create_wallet(root,cfg):
    d=wallet_dir(root);os.umask(0o077)
    if not d.exists():
        m.need(public_wallet(root) is None,'Public identity exists but the local wallet is missing; restore your local test wallet, do not generate a replacement')
        d.mkdir(mode=0o700)
        isolated_cli(cfg,['address','key-gen','--verification-key-file','/wallet/payment.vkey','--signing-key-file','/wallet/payment.skey'],[mount(d,'/wallet')],capture=False)
    m.need(d.is_dir() and d.stat().st_uid==os.getuid(),'Unsafe wallet directory');os.chmod(d,0o700)
    for n in ['payment.vkey','payment.skey']:
        p=m.safe(d,n);m.need(p.is_file() and p.stat().st_uid==os.getuid(),'Incomplete wallet; do not regenerate or overwrite existing keys');os.chmod(p,0o600)
    # Derive public address/hash without ever reading the signing-key bytes in Python.
    vkey=m.safe(d,'payment.vkey');b=[mount(vkey,'/wallet/payment.vkey',True)]
    address=isolated_cli(cfg,['address','build','--payment-verification-key-file','/wallet/payment.vkey','--testnet-magic','1'],b).stdout.strip()
    h=isolated_cli(cfg,['address','key-hash','--payment-verification-key-file','/wallet/payment.vkey'],b).stdout.strip()
    m.addr(address,key=True);m.need(re.fullmatch('[0-9a-f]{56}',h) and address==m.bech32_address('addr_test',bytes.fromhex('60'+h)),'Address/key hash mismatch')
    r={'network':'preprod','address':address,'paymentKeyHash':h};old=public_wallet(root)
    m.need(old is None or old==r,'Public wallet identity changed; refusing to overwrite')
    m.atomic(m.safe(root,'.coxy-studio/test-wallet.json'),m.enc(r));print(json.dumps(r,indent=2));print('Fund only with Preprod test ADA:',FAUCET)

def sign(root,cfg,jid):
    m.need(m.ID.fullmatch(jid),'Use the full Studio build job ID'); p=m.safe(root,'.coxy-studio/jobs/'+jid); j=m.read_json(m.safe(p,'job.json'));m.need(j['op']=='tx' and j['status']=='pass' and j['network']=='preprod','Choose a successful Preprod unsigned build')
    body=m.safe(p,'tx.body');m.need(m.sha(body.read_bytes())==j['result']['bodySha'],'Unsigned body changed');expected=j['result']['txid'];m.need(re.fullmatch('[0-9a-fA-F]{64}',expected),'Invalid txid')
    w=public_wallet(root);m.need(w,'Create the local test wallet first');m.need(j['result'].get('changeAddress')==w['address'],'Build must use the connected test wallet as change address; rebuild in v0.3.0')
    # Use a private temporary staging directory, bind only the public body and output.
    import tempfile
    d=wallet_dir(root);key=m.safe(d,'payment.skey');m.need(key.is_file() and key.stat().st_uid==os.getuid() and key.stat().st_mode&0o077==0,'Wallet key missing or permissions unsafe')
    dest=m.safe(p,'test-wallet.signed');m.need(not dest.exists(),'Signed transaction already exists; review before any further action')
    with tempfile.TemporaryDirectory(prefix='coxy-sign-') as tmp:
        t=Path(tmp);(t/'tx.body').write_bytes(body.read_bytes());m.need(m.sha((t/'tx.body').read_bytes())==j['result']['bodySha'],'Body changed during copy')
        bind=[mount(t,'/tx')]
        actual=isolated_cli(cfg,['conway','transaction','txid','--tx-body-file','/tx/tx.body'],bind).stdout.strip();m.need(actual==expected,'Body transaction ID mismatch')
        view=isolated_cli(cfg,['debug','transaction','view','--tx-body-file','/tx/tx.body'],bind).stdout;print(view);print('Preprod only. Expected transaction ID:',expected);print('Test wallet:',w['address'])
        m.need(sys.stdin.isatty(),'Signing requires interactive terminal review');m.need(input('Type the complete transaction ID to sign: ').strip()==expected,'Signing cancelled')
        isolated_cli(cfg,['conway','transaction','sign','--tx-body-file','/tx/tx.body','--signing-key-file','/wallet/payment.skey','--testnet-magic','1','--out-file','/tx/signed.tx'],bind+[mount(key,'/wallet/payment.skey',True)],capture=False)
        signed_id=isolated_cli(cfg,['conway','transaction','txid','--tx-file','/tx/signed.tx'],bind).stdout.strip();m.need(signed_id==expected,'Signed body changed');m.atomic(dest,(t/'signed.tx').read_bytes())
    print('Signed public transaction:',dest);print('Return to Studio/dApp and submit once using the exact transaction ID. Nothing has been submitted.')

@contextlib.contextmanager
def manage_lock(root):
    with m.safe(root,'.coxy-studio/preprod.lock').open('a') as f:
        try:fcntl.flock(f.fileno(),fcntl.LOCK_EX|fcntl.LOCK_NB)
        except BlockingIOError:raise m.Problem('Another node or wallet setup operation is active')
        yield

def main():
    p=argparse.ArgumentParser(description='Coxy Plutus Preprod node and terminal test wallet');p.add_argument('--project',default='.');p.add_argument('command',choices=['start','status','wait','logs','stop','create-wallet','wallet','sign','mithril','activate','setup-status']);p.add_argument('job',nargs='?');p.add_argument('--timeout',type=int,default=120);a=p.parse_args();m.need(os.geteuid()!=0,'Run as normal workstation user, not root');root=root_from(a.project)
    if a.command=='status':
        r=status(root);print(json.dumps(r,indent=2));return
    if a.command=='wallet':print(json.dumps(public_wallet(root),indent=2));return
    ensure_local_docker()
    if a.command=='start':
        with manage_lock(root):start_node(root)
        return
    cfg=settings(root);m.need(cfg,'Run Preprod setup/start first')
    if a.command=='logs':m.need(owned_container(cfg),'Node container not found');docker('logs','--tail','100','-f',cfg['container'],capture=False,timeout=None)
    elif a.command=='stop':
        with manage_lock(root):
            if owned_container(cfg):docker('stop',cfg['container'],capture=False)
    elif a.command=='wait':
        until=time.monotonic()+max(1,a.timeout)
        while True:
            r=status(root);print(json.dumps(r),flush=True)
            if r['ready']:return
            if time.monotonic()>=until:raise m.Problem('Preprod not ready yet; node is left running. Retry wait/status later.')
            time.sleep(10)
    elif a.command=='create-wallet':
        with manage_lock(root):create_wallet(root,cfg)
    elif a.command=='sign':
        m.need(isinstance(a.job,str),'Supply build job ID')
        with manage_lock(root):sign(root,cfg,a.job)
    elif a.command=='mithril':
        import node_manager as manager
        with manage_lock(root):
            m.need(sys.stdin.isatty() and input('Start/retry verified Preprod recovery in a separate volume? Type PREPROD: ')=='PREPROD','Cancelled')
            manager.bootstrap(root,a.job)
    elif a.command=='activate':
        import node_manager as manager
        with manage_lock(root):manager.activate(root)
    elif a.command=='setup-status':
        from types import SimpleNamespace
        import node_manager as manager
        # CLI status reads public records without constructing a second Studio instance.
        class View:
            managed_preprod=True
            def __init__(self,root):self.root=root
            def jobs(self):return []
        print(json.dumps(manager.dashboard(View(root)),indent=2))

if __name__=='__main__':
    sys.modules.setdefault('preprod',sys.modules[__name__])
    try:main()
    except (m.Problem,ValueError,OSError,subprocess.SubprocessError) as e:print('ERROR:',str(e),file=sys.stderr);sys.exit(1)
