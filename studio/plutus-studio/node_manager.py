"""Preprod dashboard and explicit, restart-safe Mithril lifecycle.
Only fixed Docker operations; public service metadata, never wallet credentials.
"""
import json, math, os, re, shutil, socket, subprocess, sys, time
from pathlib import Path
import preprod as n
import server as m

GIB=1024**3
HOST='storage.googleapis.com'
URL='https://storage.googleapis.com/cdn.aggregator.release-preprod.api.mithril.network/cardano-database/immutable/00000.tar.zst'
EXTERNAL='coxy-mithril-bootstrap'
PHASES={'bootstrap':'Snapshot download / verification','immutable_copy':'Immutable block import','ledger_import':'Ledger import','gap_blocks':'Volatile gap','post_ledger_state':'Ledger finalization','backfill':'Metadata backfill','index_rebuild':'Index rebuild','complete':'Finalizing'}

def checked(*args, **kw):
    p=n.docker(*args,check=False,**kw)
    m.need(p.returncode==0,'Docker operation failed: '+(p.stderr or p.stdout or '').strip()[-1800:])
    return p.stdout.strip()

def read_attempt(root):
    p=m.safe(root,'.coxy-studio/mithril.json')
    if not p.is_file(): return None
    a=m.read_json(p); base=n.names(root)[0]
    m.need(isinstance(a,dict) and a.get('container')==base+'-bootstrap' and valid_db(base,a.get('database')) and a.get('network')=='preprod','Invalid Mithril attempt record')
    return a

def save_attempt(root,a): m.atomic(m.safe(root,'.coxy-studio/mithril.json'),m.enc(a))

def valid_db(base,db):
    return isinstance(db,str) and (db==base+'-db' or re.fullmatch(re.escape(base)+r'-mithril-[0-9]{10,16}',db) is not None)

def image_id(cfg):return checked('image','inspect','--format','{{.Id}}',cfg['image'])

def inspect_boot(cfg,name,db=None):
    # Inspect only public metadata for this exact bootstrap container.
    fmt='{{json .State}}\n{{json .Mounts}}\n{{json .Config.Cmd}}\n{{json .Image}}\n{{json .Config.Labels}}'
    p=n.docker('container','inspect','--format',fmt,name,check=False,timeout=8)
    if p.returncode:return None
    state,mounts,cmd,img,labels=map(json.loads,p.stdout.strip().splitlines())
    env=checked('container','inspect','--format','{{range .Config.Env}}{{if eq . \"CARDANO_NETWORK=preprod\"}}preprod{{end}}{{end}}',name,timeout=8)
    m.need(env=='preprod','Bootstrap network is not verified as Preprod')
    dest=[x for x in mounts if x.get('Destination')=='/data/db' and x.get('Type')=='volume']
    m.need(len(dest)==1 and all(x.get('Type')=='volume' and x.get('Destination') in ('/data/db','/ipc') for x in mounts) and valid_db(cfg['container'],dest[0].get('Name')),'Unexpected bootstrap mounts; refusing to manage')
    volume=dest[0]['Name']
    m.need(db is None or volume==db,'Bootstrap database mismatch')
    m.need(cmd==['mithril','sync'] and img==image_id(cfg),'Unexpected bootstrap image or command')
    if name!=EXTERNAL:m.need((labels or {}).get('org.coxy.preprod')==cfg['container'],'Bootstrap container ownership mismatch')
    return {'container':name,'database':volume,'running':bool(state.get('Running')),'exitCode':state.get('ExitCode'),'status':state.get('Status'),'oom':bool(state.get('OOMKilled'))}

def volumes(cfg):
    names=checked('volume','ls','--format','{{.Name}}',timeout=10).splitlines()
    return sorted(x for x in names if valid_db(cfg['container'],x))

def volume_info(db):
    path=checked('volume','inspect','--format','{{.Mountpoint}}',db,timeout=8)
    return path

def assert_unused(db):
    m.need(not checked('ps','--filter','volume='+db,'--format','{{.Names}}',timeout=8),'A running container already uses this database; stop it before import or activation')

def disk_probe(name=None,db_path=None):
    # Prefer actual filesystem of the selected Docker volume, not project disk.
    r={'path':db_path,'freeBytes':None,'usedBytes':None}
    if db_path:
        try:r['freeBytes']=shutil.disk_usage(db_path).free
        except OSError:pass
    if name:
        try:
            p=n.docker('exec',name,'df','-Pk','/data/db',check=False,timeout=5)
            if p.returncode==0:r['freeBytes']=int(p.stdout.splitlines()[-1].split()[3])*1024
            # du is intentionally bounded; large or busy DBs may not answer in time.
            p=n.docker('exec',name,'du','-sk','/data/db',check=False,timeout=8)
            if p.returncode==0:r['usedBytes']=int(p.stdout.split()[0])*1024
        except (OSError,ValueError,IndexError,subprocess.SubprocessError):pass
    return r

def finite(v):
    try:
        f=float(v);return f if math.isfinite(f) else None
    except (ValueError,TypeError):return None

def percent(v):
    f=finite(v);return f if f is not None and 0<=f<=100 else None

def metrics(text):
    # Version-matched Dingo v0.94.2 Prometheus metrics. All percentages are phase-local.
    fields={};stages={};active=[];totals={}
    for line in text.splitlines():
        match=re.fullmatch(r'dingo_mithril_sync_([a-z_]+)(?:\{([^}]*)\})?\s+(\S+)(?:\s+\d+)?',line)
        if not match:continue
        key,labels,value=match.groups();labels=labels or '';v=finite(value)
        if v is None or 'network="preprod"' not in labels:continue
        phase=re.search(r'phase="([a-z_]+)"',labels);stage=re.search(r'stage="([A-Za-z0-9_. -]{1,80})"',labels)
        if key=='phase_active' and phase and v==1:active.append(phase[1])
        elif key=='ledger_import_percent' and stage:stages[stage[1]]=percent(v)
        elif key=='ledger_import_total' and stage:totals[stage[1]]=v
        elif key in {'download_bytes','download_total_bytes','download_percent','download_bytes_per_second','immutable_copy_percent','immutable_tip_slot','immutable_current_slot','backfill_percent','backfill_tip_slot','snapshot_epoch','snapshot_immutable_file_number','completed'}:fields[key]=v
    if not fields and not active:return None
    phase=next((p for p in reversed(tuple(PHASES)) if p in active),None)
    download=percent(fields.get('download_percent')) if fields.get('download_total_bytes',0)>0 else None
    return {'phase':PHASES.get(phase,phase or 'Waiting for phase metrics'),'activePhases':active,'downloadPercent':download,'downloadBytes':fields.get('download_bytes') if download is not None else None,'downloadTotal':fields.get('download_total_bytes') if download is not None else None,'bytesPerSecond':fields.get('download_bytes_per_second') if download is not None else None,'copyPercent':percent(fields.get('immutable_copy_percent')) if fields.get('immutable_tip_slot',0)>0 else None,'ledgerStages':{k:v for k,v in stages.items() if totals.get(k,0)>0},'backfillPercent':percent(fields.get('backfill_percent')) if fields.get('backfill_tip_slot',0)>0 else None,'epoch':fields.get('snapshot_epoch') or None,'immutableFile':fields.get('snapshot_immutable_file_number') or None}

def container_metrics(name):
    try:
        p=n.docker('exec',name,'wget','-q','-T','4','-O','-','http://127.0.0.1:12798/metrics',timeout=6,check=False)
        return metrics(p.stdout) if p.returncode==0 else None
    except (OSError,subprocess.SubprocessError):return None

def logs(name):
    try:
        p=n.docker('logs','--tail','35',name,check=False,timeout=8)
        # Node-only logs; never inspect home directory or signer. Bound the response.
        return ((p.stdout or '')+'\n'+(p.stderr or '')).strip()[-14000:]
    except (OSError,subprocess.SubprocessError):return 'Logs temporarily unavailable'

def prepare_cfg(root):
    n.ensure_local_docker();cfg=n.settings(root)
    if cfg is None:
        n.docker('pull',n.IMAGE,timeout=1800,capture=False)
        refs=json.loads(checked('image','inspect','--format','{{json .RepoDigests}}',n.IMAGE))
        digest=next((x for x in refs if n.DIGEST.fullmatch(x)),None);m.need(digest,'Cannot pin image digest')
        base,db,ipc=n.names(root);cfg={'network':'preprod','magic':1,'container':base,'database':db,'ipc':ipc,'image':digest,'tag':n.IMAGE}
        m.atomic(m.safe(root,'.coxy-studio/preprod.json'),m.enc(cfg))
    if n.docker('image','inspect',cfg['image'],check=False).returncode:n.docker('pull',cfg['image'],timeout=1800,capture=False)
    n.volume(root,cfg['ipc'])
    return cfg

def ipv4():
    # Resolve anew for each attempt; preserve TLS hostname and certificate checks.
    result=socket.getaddrinfo(HOST,443,socket.AF_INET,socket.SOCK_STREAM)
    m.need(result,'Cannot resolve snapshot host over IPv4')
    ip=result[0][4][0];socket.inet_pton(socket.AF_INET,ip)
    return ip

def bootstrap(root,chosen=None):
    cfg=prepare_cfg(root);base=cfg['container'];old=n.owned_container(cfg)
    if chosen is not None:m.need(valid_db(base,chosen) and chosen!=base+'-db','Select a separate recovery volume; original database is preserved')
    m.need(not inspect_boot(cfg,EXTERNAL),'External bootstrap container still exists. Let it finish before using recovery manager.')
    a=read_attempt(root)
    if a and not a.get('activated'):
        existing=inspect_boot(cfg,a['container'],a['database'])
        if existing and existing['running']:
            m.need(chosen is None or chosen==a['database'],'Another bootstrap is running');return a
        if existing and existing['exitCode']==0 and existing['status']=='exited':
            m.need(chosen is None or chosen==a['database'],'Activate successful bootstrap before selecting another database');return a
    if chosen is None:
        chosen=a['database'] if a and not a.get('activated') else (base+'-db' if not old and base+'-db' not in volumes(cfg) else base+'-mithril-'+str(time.time_ns()//1000000))
    m.need(valid_db(base,chosen),'Choose a workspace-owned recovery volume')
    m.need(not (old or (a and a.get('activated'))) or chosen!=cfg['database'],'Never import into the active/previous node database; choose a recovery volume')
    new_volume=chosen not in volumes(cfg)
    if new_volume:n.volume(root,chosen)
    else:
        label=json.loads(checked('volume','inspect','--format','{{json .Labels}}',chosen)) or {}
        m.need(label.get('org.coxy.preprod',base)==base,'Volume belongs to another workspace')
    assert_unused(chosen)
    path=volume_info(chosen);free=disk_probe(db_path=path)['freeBytes']
    # Docker root may be inaccessible to the normal user; explicit filesystem check remains visible.
    if free is None:
        probe=n.docker('run','--rm','--network','none','--entrypoint','df','--mount','type=volume,source='+chosen+',target=/data/db,readonly',cfg['image'],'-Pk','/data/db',check=False,timeout=30)
        if probe.returncode==0:
            try:free=int(probe.stdout.splitlines()[-1].split()[3])*1024
            except (ValueError,IndexError):pass
    m.need(free is not None,'Cannot verify free space on the recovery volume; check Docker disk before import')
    minimum=60 if new_volume else 10
    m.need(free>=minimum*GIB,'Less than '+str(minimum)+' GiB free on selected Docker volume; free space first (100 GiB total planning recommended)')
    host=ipv4()
    # Same TLS hostname, IPv4 override and bridge networking as the planned bootstrap.
    checked('run','--rm','--network','bridge','--add-host',HOST+':'+host,'--entrypoint','wget',cfg['image'],'-q','-T','15','-O','/dev/null',URL,timeout=40)
    print('IPv4 HTTPS archive preflight passed; certificate verification enabled.',flush=True)
    if old and old['State']['Running']:n.docker('stop','-t','60',base,timeout=90,capture=False)
    assert_unused(chosen)
    if a and inspect_boot(cfg,a['container'],a['database']):
        n.docker('rename',a['container'],base+'-bootstrap-previous-'+str(time.time_ns()//1000000))
    a={'network':'preprod','container':base+'-bootstrap','database':chosen,'started':time.time(),'ipv4':host}
    save_attempt(root,a)
    n.docker('run','-d','--name',a['container'],'--label','org.coxy.preprod='+base,'--restart','no','--log-opt','max-size=30m','--log-opt','max-file=3','--network','bridge','--add-host',HOST+':'+host,'--env','CARDANO_NETWORK=preprod','--env','CARDANO_BLOCK_PRODUCER=false','--env','DINGO_STORAGE_MODE=core','--env','DINGO_MITHRIL_VERIFY_CERTS=true','--env','RESTORE_SNAPSHOT=','--env','DINGO_METRICS_PORT=12798','--env','DINGO_METRICS_BIND_ADDR=127.0.0.1','--mount','type=volume,source='+chosen+',target=/data/db',cfg['image'],'mithril','sync',timeout=180,capture=False)
    print('Mithril bootstrap started:',a['container'],'database:',chosen,flush=True);return a

def serve(root,cfg):
    # Only invoked for a previously configured node or a successful bootstrap.
    c=n.owned_container(cfg)
    if c is None:
        assert_unused(cfg['database'])
        n.docker('run','-d','--name',cfg['container'],'--label','org.coxy.preprod='+cfg['container'],'--restart','unless-stopped','--log-opt','max-size=20m','--log-opt','max-file=3','--env','CARDANO_NETWORK=preprod','--env','CARDANO_BLOCK_PRODUCER=false','--env','DINGO_STORAGE_MODE=core','--env','DINGO_MITHRIL_VERIFY_CERTS=true','--env','RESTORE_SNAPSHOT=','--env','DINGO_HEALTH_PORT=12799','--mount','type=volume,source='+cfg['database']+',target=/data/db','--mount','type=volume,source='+cfg['ipc']+',target=/ipc',cfg['image'],timeout=180,capture=False)
    elif not c['State']['Running']:n.docker('start',cfg['container'],capture=False)
    return cfg

def activate(root):
    cfg=n.settings(root);m.need(cfg,'No configured Preprod node');a=read_attempt(root);m.need(a,'No managed Mithril attempt')
    b=inspect_boot(cfg,a['container'],a['database']);m.need(b and not b['running'] and b['status']=='exited' and b['exitCode']==0 and not b['oom'],'Mithril has not exited successfully; do not activate')
    m.need(not inspect_boot(cfg,EXTERNAL),'External bootstrap is still present')
    assert_unused(a['database']);old=n.owned_container(cfg)
    if old and cfg['database']==a['database']:
        # Repeat activation is harmless only if stopped; the database is already selected.
        a['activated']=True;save_attempt(root,a);return serve(root,cfg)
    new={**cfg,'database':a['database']};archive=None
    backup=m.safe(root,'.coxy-studio/preprod-before-activation-'+str(time.time_ns()//1000000)+'.json')
    m.atomic(backup,m.enc(cfg))
    if old:
        m.need(not old['State']['Running'],'Stop the old node before activating recovery')
        archive=cfg['container']+'-previous-'+str(time.time_ns()//1000000)
        n.docker('rename',cfg['container'],archive)
    try:
        m.atomic(m.safe(root,'.coxy-studio/preprod.json'),m.enc(new))
        # Record successful import before serve; if serve fails, Start can retry without reimport.
        a['activated']=True;save_attempt(root,a)
    except BaseException:
        m.atomic(m.safe(root,'.coxy-studio/preprod.json'),m.enc(cfg))
        if archive:n.docker('rename',archive,cfg['container'])
        raise
    print('Activated verified recovery volume:',new['database'],'Previous database preserved.',flush=True)
    return serve(root,new)

def start(root):
    cfg=prepare_cfg(root);a=read_attempt(root)
    m.need(not inspect_boot(cfg,EXTERNAL),'External Mithril bootstrap is active/present; monitor it in Prerequisites and do not start the original node')
    if a and not a.get('activated'):
        b=inspect_boot(cfg,a['container'],a['database'])
        if b and b['running']:return cfg
        if b and b['status']=='exited' and b['exitCode']==0:return activate(root)
        bootstrap(root);return cfg
    old=n.owned_container(cfg)
    if old:
        if not old['State']['Running'] and not (a and a.get('activated')):
            candidates=[v for v in volumes(cfg) if v!=cfg['database']]
            m.need(not candidates,'Recovery volume exists; use Prerequisites > Verify/reuse recovery before starting the old node')
        return serve(root,cfg)
    if a and a.get('activated') and a['database']==cfg['database']:return serve(root,cfg)
    m.need(not any(v!=cfg['database'] for v in volumes(cfg)),'Recovery volume exists; select it in Prerequisites')
    bootstrap(root);return cfg

def dashboard(s):
    root=s.root;out={'network':'preprod','managed':s.managed_preprod,'checks':[],'node':{'state':'not-configured','ready':False},'bootstrap':None,'volumes':[],'disk':{},'logs':'','wallet':False,'sampledAt':time.time()}
    def row(name,state,detail):out['checks'].append({'name':name,'state':state,'detail':str(detail)[:400]})
    row('Python','installed',sys.version.split()[0]);row('Workspace path','needed' if any(c.isspace() for c in str(root)) else 'installed','Rename to a space-free directory before compiling' if any(c.isspace() for c in str(root)) else str(root));row('Pinned Nix flake','installed','flake.lock present; GHC 9.6.7 / Plutus 1.72.0.0')
    def probe(name,args,needed=True):
        try:
            p=subprocess.run(args,stdout=subprocess.PIPE,stderr=subprocess.PIPE,text=True,timeout=5)
            row(name,'installed' if p.returncode==0 else 'needed',p.stdout.strip().splitlines()[0] if p.returncode==0 and p.stdout.strip() else ('Not available in host environment' if needed else 'Check inside pinned Nix shell'))
        except (OSError,subprocess.SubprocessError):row(name,'needed' if needed else 'check','Check inside pinned Nix shell' if not needed else 'Install or start service')
    probe('Nix',['bash',str(m.STUDIO_DIR/'nix-launch.sh'),'--version']);probe('Host GHC',['ghc','--numeric-version'],False);probe('Host Cabal',['cabal','--version'],False);probe('curl',['curl','--version']);probe('Git',['git','--version'],False)
    recent=s.jobs(); aggregate={}
    record=m.safe(root,'.coxy-studio/setup-progress.json')
    if record.is_file():
        try:
            data=m.read_json(record);aggregate={k:{**v,'id':data.get('job')} for k,v in data.get('steps',{}).items()};active=next((j for j in recent if j.get('id')==data.get('job')),None)
            if not active or active.get('status')!='running':
                aggregate={k:{**v,'status':'interrupted' if v.get('status')=='running' else v.get('status')} for k,v in aggregate.items()}
        except (OSError,ValueError,AttributeError):aggregate={}
    out['setupSteps']=aggregate
    for op,label in [('doctor','Pinned compiler + crypto libraries'),('update','Cabal package indices'),('build','Cabal build all'),('test','Cabal test all')]:
        j=next((x for x in recent if x.get('op')==op and (op not in ('test','build') or x.get('target') in ('all',''))),None)
        step=aggregate.get(op,{})
        if step and (not j or step.get('at',0)>j.get('finished',j.get('started',0))):j=step
        row(label,{'pass':'passed','running':'running','fail':'failed'}.get(j.get('status') if j else None,'check'),('Last recorded '+str(j['status'])+'; rerun after source/configuration changes') if j else 'Not checked in Studio')
        out['checks'][-1].update({'operation':op,'jobId':j.get('id') if j else None})
    if not s.managed_preprod:row('Managed Preprod','needed','Restart Studio in managed Preprod mode');return out
    try:
        n.ensure_local_docker();row('Docker Engine','running',checked('info','--format','{{.ServerVersion}}',timeout=6))
        cfg=n.settings(root)
        if not cfg:
            for name,detail in [('Dingo image + Cardano CLI','Choose Start setup to pull pinned image'),('Mithril','Not initialized'),('Preprod node','Not started'),('Test wallet','Create dedicated Preprod test wallet')]:row(name,'needed',detail)
            return out
        out['volumes']=volumes(cfg);out['database']=cfg['database'];out['container']=cfg['container'];out['image']=cfg['tag'];out['wallet']=bool(n.public_wallet(root));row('Test wallet','installed' if out['wallet'] else 'needed','Existing public identity' if out['wallet'] else 'Create dedicated Preprod wallet (terminal signer)')
        row('Dingo image + Cardano CLI','installed' if n.docker('image','inspect',cfg['image'],check=False,timeout=5).returncode==0 else 'needed',cfg['tag']+' (CLI version checked by Doctor)')
        a=read_attempt(root);external=inspect_boot(cfg,EXTERNAL)
        b=external or (inspect_boot(cfg,a['container'],a['database']) if a and not a.get('activated') else None)
        if b:
            b['external']=bool(external);b['metrics']=container_metrics(b['container']) if b['running'] else None;out['bootstrap']=b;out['logs']=logs(b['container']);out['disk']=disk_probe(b['container'] if b['running'] else None,volume_info(b['database']))
            row('Mithril','running' if b['running'] else ('passed' if b['exitCode']==0 and b['status']=='exited' and not b['external'] else 'check' if b['external'] else 'failed'),'External bootstrap: verify/reuse after exit' if b['external'] else 'Separate bootstrap; activation requires exit 0')
            out['node']={'state':'bootstrap','ready':False,'message':'Node not activated while bootstrap is present'}
        else:
            out['node']=n.status(root);running=out['node']['state'] in ('ready','syncing');out['disk']=disk_probe(cfg['container'] if running else None,volume_info(cfg['database']) if cfg['database'] in out['volumes'] else None)
            if running:out['logs']=logs(cfg['container'])
            row('Mithril','passed' if a and a.get('activated') else 'check','Activated managed import' if a and a.get('activated') else 'Legacy/external import completion not recorded')
        row('Preprod node','running' if out['node']['ready'] else out['node']['state'],out['node'].get('message',''))
        try:
            p=n.docker('stats','--no-stream','--format','{{.CPUPerc}}|{{.MemUsage}}|{{.NetIO}}',b['container'] if b and b['running'] else cfg['container'],check=False,timeout=5)
            if p.returncode==0 and p.stdout.strip():out['resources']=p.stdout.strip().split('|')
        except subprocess.SubprocessError:pass
    except (m.Problem,OSError,ValueError,KeyError,subprocess.SubprocessError) as e:
        if not any(c['name']=='Docker Engine' for c in out['checks']):row('Docker Engine','needed',str(e))
        row('Node diagnostics','check',str(e));out['error']=str(e)[:500]
        for name in ('Dingo image + Cardano CLI','Mithril','Preprod node','Test wallet'):
            if not any(c['name']==name for c in out['checks']):row(name,'check','Cannot verify until Docker/service configuration is available')
    return out
