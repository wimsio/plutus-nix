"""Experimental, opt-in Lucid adapter. Read-only local queries, no signing or submit."""
import hashlib
import io
import json
import os
import re
import shutil
import zipfile
from pathlib import Path
import transaction_plan as plan

VERSION='0.4.29'
ROOT=Path(__file__).resolve().parent/'lucid'
SLOTS={'preprod':(1655769600000,86400),'preview':(1666656000000,0)}

def deadline_slot(network,ms,direction):
    plan.need(network in SLOTS and direction in ('after','before'),'Unsupported network/boundary')
    zero,slot=SLOTS[network];plan.need(type(ms) is int and zero<=ms<=plan.LIMIT,'Use Shelley-era POSIX milliseconds (not seconds)')
    diff=ms-zero
    return slot+(diff+999 if direction=='after' else diff)//1000

def runtime_dir(s):return plan.api().safe(s.state,'lucid-runtime')
def status(s):
    m=plan.api();r=runtime_dir(s);version=None
    p=m.safe(r,'node_modules/@lucid-evolution/lucid/package.json')
    if p.is_file():
        try:version=m.read_json(p).get('version')
        except (ValueError,OSError):pass
    checks=[j for j in s.jobs() if j.get('op') in ('lucid-check','lucid-install')]
    return {'nodeAvailable':bool(shutil.which('node')),'npmAvailable':bool(shutil.which('npm')),'requiredVersion':VERSION,'installedVersion':version,'codecCheckPassed':bool(version==VERSION and checks and checks[0]['status']=='pass'),'nodeProvider':'Dingo via existing Cardano CLI queries; reviewed snapshot only','nativeBuildVerified':any(j.get('op')=='lucid-build' and j.get('status')=='pass' for j in s.jobs()),'limitations':['No global datum/NFT index','No signing/submission','Reference-script publication: use CLI','Native runtime requires local SDK installation']}

def prepare(s):
    m=plan.api();r=runtime_dir(s);r.mkdir(mode=0o700,exist_ok=True)
    for name in ('package.json','worker.mjs','runtime.mjs'):
        dest=m.safe(r,name);m.atomic(dest,(ROOT/name).read_bytes())
    m.atomic(m.safe(r,"empty-global.npmrc"),b"")
    m.atomic(m.safe(r,".npmrc"),b"")
    return r

def isolated_env(r):
    # Do not pass user wallet variables, npm tokens or account configuration to npm/Node.
    return {'PATH':os.environ.get('PATH','/usr/bin:/bin'),'HOME':str(r),'LANG':'C.UTF-8','XDG_CONFIG_HOME':str(r),'NPM_CONFIG_USERCONFIG':'/dev/null','NPM_CONFIG_GLOBALCONFIG':str(r/'empty-global.npmrc'),'NPM_CONFIG_CACHE':str(r/'npm-cache')}

def check(s,jid,install=False):
    m=plan.api();r=prepare(s);node=shutil.which('node');npm=shutil.which('npm');plan.need(node,'Install Node.js 20+ first')
    env=isolated_env(r);v=s.run(jid,[node,'--version'],timeout=10,capture=True,env=env,cwd=r);match=re.search(r'v(\d+)\.',v);plan.need(match and int(match.group(1))>=20,'Node.js 20+ required')
    if install:
        plan.need(npm,'npm unavailable; install Node.js with npm')
        # Fixed registry and package manifest, explicit user action; no lifecycle scripts.
        lock=m.safe(r,'package-lock.json');verb='ci' if lock.is_file() else 'install'
        s.run(jid,[npm,verb,'--prefix',r,'--registry=https://registry.npmjs.org','--ignore-scripts','--no-audit','--no-fund','--userconfig=/dev/null','--globalconfig='+str(r/'empty-global.npmrc')],timeout=900,env=env,cwd=r)
    plan.need(status(s)['installedVersion']==VERSION,'Install pinned Lucid SDK '+VERSION+' from Runtime first')
    s.run(jid,[node,r/'worker.mjs','check'],timeout=120,env=env,cwd=r)
    return {'sdkVersion':VERSION,'nodeVersion':v,'codecCheck':'pass','nativeBuild':'not established by codec check'}

# Bounded CBOR reader for unsigned transaction inspection. Maps remain ordered pairs
# so ledger maps with complex keys (redeemers, data) do not require hashable keys.
class Map(list):pass
class Tag(tuple):pass
class Reader:
    def __init__(self,b):self.b=b;self.i=0;self.nodes=0
    def take(self,n):
        plan.need(0<=n<=len(self.b)-self.i,'Truncated CBOR');p=self.i;self.i+=n;return self.b[p:self.i]
    def item(self,depth=0):
        self.nodes+=1;plan.need(depth<64 and self.nodes<100000,'CBOR limit exceeded')
        x=self.take(1)[0];major=x>>5;ai=x&31
        n=ai if ai<24 else int.from_bytes(self.take(1<<(ai-24)),'big') if ai<=27 else None
        plan.need(n is not None or ai==31,'Invalid CBOR length')
        if major in (0,1):plan.need(n is not None,'Invalid integer');return n if major==0 else -1-n
        if major in (2,3):
            if n is not None:b=self.take(n)
            else:
                chunks=[]
                while self.i<len(self.b) and self.b[self.i]!=255:
                    a=self.item(depth+1);plan.need(isinstance(a,bytes if major==2 else str),'Invalid indefinite string');chunks.append(a if major==2 else a.encode())
                plan.need(self.take(1)==b'\xff','Missing break');b=b''.join(chunks)
            return b if major==2 else b.decode('utf-8')
        if major in (4,5):
            o=[] if major==4 else Map();count=0
            while (count<n if n is not None else self.i<len(self.b) and self.b[self.i]!=255):
                k=self.item(depth+1);o.append(k if major==4 else (k,self.item(depth+1)));count+=1
            if n is None:plan.need(self.take(1)==b'\xff','Missing break')
            return o
        if major==6:plan.need(n is not None,'Invalid CBOR tag');return Tag((n,self.item(depth+1)))
        if major==7 and ai in (20,21,22):return {20:False,21:True,22:None}[ai]
        raise ValueError('Unsupported CBOR simple value')

def asmap(x):
    plan.need(isinstance(x,Map),'Expected CBOR map');d={}
    for k,v in x:
        plan.need(isinstance(k,(int,bytes,str)) and k not in d,'Invalid/duplicate CBOR map key');d[k]=v
    return d

def seq(x):
    if isinstance(x,Tag):plan.need(x[0]==258,'Unexpected set tag');x=x[1]
    plan.need(type(x) is list,'Expected CBOR list');return x

def refs(x):
    out=[]
    for p in seq(x):
        plan.need(type(p) is list and len(p)==2 and isinstance(p[0],bytes) and len(p[0])==32 and type(p[1]) is int and p[1]>=0,'Invalid input reference');out.append(p[0].hex()+'#'+str(p[1]))
    plan.need(len(set(out))==len(out),'Duplicate inputs in SDK body');return out

def native_assets(x):
    out={}
    for policy,tokens in asmap(x).items():
        plan.need(isinstance(policy,bytes) and len(policy)==28,'Invalid policy ID')
        for token,n in asmap(tokens).items():
            plan.need(isinstance(token,bytes) and len(token)<=32 and type(n) is int and n!=0,'Invalid native quantity');out[policy.hex()+('.'+token.hex() if token else '')]=n
    return out

def output(x):
    m=plan.api()
    if type(x) is list:plan.need(len(x)==2,'Legacy output datum unsupported');a,v=x;datum=None;ref=False
    else:
        d=asmap(x);plan.need(set(d)<= {0,1,2,3} and 0 in d and 1 in d,'Unexpected output fields');a,v=d[0],d[1];datum=None;ref=3 in d
        if 2 in d:
            opt=d[2];plan.need(type(opt) is list and len(opt)==2 and opt[0]==1 and isinstance(opt[1],Tag) and opt[1][0]==24 and isinstance(opt[1][1],bytes),'Only inline CBOR datum outputs supported');rr=Reader(opt[1][1]);datum=plutus_data(rr.item());plan.need(rr.i==len(rr.b),'Trailing datum bytes')
    plan.need(isinstance(a,bytes),'Invalid output address');address=m.addr(m.bech32_address('addr_test',a));
    if type(v) is int:lovelace=v;assets={}
    else:plan.need(type(v) is list and len(v)==2,'Invalid output value');lovelace,assets=v[0],native_assets(v[1])
    plan.need(type(lovelace) is int and lovelace>0 and all(n>0 for n in assets.values()),'Invalid output amount')
    return {'address':address,'lovelace':lovelace,'assets':assets,'datum':datum,'hasReferenceScript':ref}

def plutus_data(x):
    if type(x) is int:return {'int':x}
    if isinstance(x,bytes):return {'bytes':x.hex()}
    if isinstance(x,Map):return {'map':[{'k':plutus_data(k),'v':plutus_data(v)} for k,v in x]}
    if type(x) is list:return {'list':[plutus_data(v) for v in x]}
    if isinstance(x,Tag):
        tag,v=x
        if tag in (2,3) and isinstance(v,bytes):
            n=int.from_bytes(v,'big');return {'int':n if tag==2 else -1-n}
        if 121<=tag<=127:i=tag-121;fields=v
        elif 1280<=tag<=1400:i=tag-1280+7;fields=v
        elif tag==102 and type(v) is list and len(v)==2:i,fields=v
        else:raise ValueError('Unknown Plutus Data tag')
        plan.need(type(i) is int and i>=0 and type(fields) is list,'Invalid constructor');return {'constructor':i,'fields':[plutus_data(v) for v in fields]}
    raise ValueError('Unsupported Plutus Data CBOR')

def inspect_unsigned(result,snapshot):
    r=snapshot['request'];h=result.get('cbor');plan.need(isinstance(h,str) and 0<len(h)<=2_000_000 and len(h)%2==0 and re.fullmatch(r'[a-fA-F0-9]+',h),'SDK did not return bounded CBOR')
    rd=Reader(bytes.fromhex(h));head=rd.take(1)[0];plan.need(head in (0x84,0x9f),'Expected four-element unsigned Conway transaction');begin=rd.i;body=asmap(rd.item());end=rd.i;witness=asmap(rd.item());valid=rd.item();aux=rd.item()
    if head==0x9f:plan.need(rd.take(1)==b'\xff','Missing transaction break')
    plan.need(rd.i==len(rd.b) and valid is True and aux is None,'Unexpected transaction structure or metadata')
    txid=hashlib.blake2b(rd.b[begin:end],digest_size=32).hexdigest();plan.need(txid==result.get('txid'),'SDK body hash mismatch')
    plan.need(not any(k in witness for k in (0,2)),'Unexpected signing witnesses')
    plan.need(set(body)<= {0,1,2,3,8,9,11,13,14,15,16,17} and {0,1,2}<=set(body),'Unexpected transaction body actions (certificates, references, governance etc.)')
    if 15 in body:plan.need(body[15]==0,'Unexpected network ID')
    inputs=refs(body[0]);collateral=refs(body.get(13,[]));allowed=set(r['inputs'])|({r['scriptInput']} if r.get('scriptInput') else set());plan.need(inputs and set(inputs)<=allowed and bool(set(inputs)&set(r['inputs'])),'SDK selected unreviewed funding inputs')
    if r.get('scriptInput'):plan.need(r['scriptInput'] in inputs,'SDK omitted spending input')
    plan.need(collateral==([r['collateral']] if r.get('collateral') else []) and not set(inputs)&set(collateral),'SDK selected unexpected collateral; use CLI fallback')
    fee=body[2];plan.need(type(fee) is int and fee>=0,'Invalid fee');total_col=body.get(17)
    if collateral:
        c=snapshot['utxos'][r['collateral']]['lovelace'];pct=snapshot['protocol']['collateralPercentage'];total_col=body.get(17,c if 16 not in body else None);plan.need(type(total_col) is int and (fee*pct+99)//100<=total_col<=c,'Collateral amount does not meet protocol limits')
        if 16 in body:
            cr=output(body[16]);plan.need(cr=={'address':r['change'],'lovelace':c-total_col,'assets':{},'datum':None,'hasReferenceScript':False},'Unexpected collateral return')
        else:plan.need(total_col==c,'Missing collateral return')
        plan.need(11 in body and 5 in witness,'Missing script integrity hash or redeemer witness')
    else:plan.need(16 not in body and 17 not in body and 11 not in body and 5 not in witness,'Unexpected collateral/script data')
    signers=seq(body.get(14,[]));plan.need(all(isinstance(k,bytes) and len(k)==28 for k in signers) and sorted(k.hex() for k in signers)==sorted(r['signers']),'SDK required signers differ from plan')
    for name,key in [('validFrom',8),('validUntil',3)]:plan.need(body.get(key)==r.get(name),'SDK validity boundary differs: '+name)
    mint=native_assets(body[9]) if 9 in body else {};expected_mint={snapshot['script']['hash']+('.'+name if name else ''):n for name,n in r.get('mint',{}).items()};plan.need(mint==expected_mint,'SDK mint differs from plan')
    outs=[output(o) for o in seq(body[1])];remaining=list(outs)
    expected=([{'address':snapshot['scriptAddress'],'lovelace':r['lovelace'],'assets':r.get('assets',{}),'datum':r['datum']}] if r['kind']=='lock' else r['outputs'])
    for o in expected:
        wanted={'address':o['address'],'lovelace':o['lovelace'],'assets':o.get('assets',{}),'datum':o.get('datum'),'hasReferenceScript':False}
        plan.need(wanted in remaining,'SDK changed a reviewed output (including min ADA or datum); revise plan and preview again');remaining.remove(wanted)
    plan.need(all(o['address']==r['change'] and o['datum'] is None and not o['hasReferenceScript'] for o in remaining),'SDK added an unexpected non-change output')
    # Verify conservation including minted/burned assets, fee, and no collateral consumption.
    balances={}
    def add(o,sign):
        for k,v in {'lovelace':o['lovelace'],**o.get('assets',{})}.items():balances[k]=balances.get(k,0)+sign*v
    for ref in inputs:add(snapshot['utxos'][ref],1)
    for k,v in mint.items():balances[k]=balances.get(k,0)+v
    for o in outs:add(o,-1)
    balances['lovelace']-=fee;plan.need(all(v==0 for v in balances.values()),'SDK body value conservation mismatch')
    budgets=[]
    if collateral:
        redeemers=witness[5];entries=([(k[0],k[1],v[0],v[1]) for k,v in redeemers] if isinstance(redeemers,Map) else seq(redeemers));plan.need(len(entries)==1,'Expected one evaluated redeemer')
        tag,index,data,ex=entries[0];expected_tag=0 if r['kind']=='spend' else 1;expected_index=sorted(inputs).index(r['scriptInput']) if r['kind']=='spend' else 0
        # Ledger input ordering uses (transaction hash, numeric output index).
        if r['kind']=='spend':expected_index=sorted(inputs,key=lambda x:(x.split('#')[0],int(x.split('#')[1]))).index(r['scriptInput'])
        plan.need(tag==expected_tag and index==expected_index and plutus_data(data)==r['redeemer'],'SDK redeemer differs from plan')
        plan.need(type(ex) is list and len(ex)==2 and all(type(x) is int and x>0 for x in ex),'Missing evaluated execution budget');plan.need(ex[0]<=snapshot['protocol']['maxTxExecutionUnits']['memory'] and ex[1]<=snapshot['protocol']['maxTxExecutionUnits']['steps'],'Execution budget exceeds protocol maximum');budgets=[{'purpose':r['kind'],'index':index,'memory':ex[0],'steps':ex[1]}]
    return {'txid':txid,'inputs':inputs,'collateral':collateral,'feeLovelace':fee,'totalCollateral':total_col,'outputs':outs,'change':remaining,'mint':mint,'signers':[x.hex() for x in signers],'validFrom':body.get(8),'validUntil':body.get(3),'executionUnits':budgets}

def build(s,jid,d,adapter=None):
    adapter=adapter or __import__(__name__)
    engine=getattr(adapter,"ENGINE","lucid-evolution"); prefix="helios" if engine=="helios" else "lucid"
    m=plan.api();plan.need(d.get('review')=='TESTNET','Type TESTNET after reviewing live plan');j=s.record(d.get('previewJob'));plan.need(j['op']=='plan-resolve' and j['status']=='pass' and j['network']==s.args.network,'Select successful live preview on this network');digest=j['result']['digest'];plan.need(d.get('planDigest')==digest,'Review digest mismatch')
    preview=plan.resolve_live(s,jid,d);plan.need(preview['digest']==digest,'Plan, values, artifact or live UTxO changed since review. Run Live preview again.');r=preview['request'];plan.need(r['kind'] in ('lock','spend','mint'),'Use Cardano CLI for reference-script publication')
    a,code,h,v=m.blueprint.artifact_identity(s,r['artifact']);plan.need(v<=3,'Native adapter supports Plutus V1–V3 only');gate=m.designer.transaction_guard(s,a['target']);plan.need(gate is None or gate['ok'],'Generated contract readiness gate failed')
    if r['kind']=='lock' and gate is not None:m.designer.check_lock_datum(s,a['target'],r['datum'],m.valid_data)
    runtime=adapter.prepare(s);plan.need(adapter.status(s)['installedVersion']==adapter.VERSION,'Install pinned '+engine+' SDK from Runtime first');node=shutil.which('node');plan.need(node,'Node.js 20+ required')
    p=s.jobdir(jid);tip=json.loads(s.cardano(jid,['conway','query','tip'],net=True,cap=True));plan.need(str(tip.get('era','')).lower()=='conway' and float(tip.get('syncProgress','0'))>=99.9,'Local node must be synchronized in Conway era');protocol=p/(prefix+'-protocol.json');s.cardano(jid,['conway','query','protocol-parameters','--out-file',protocol],net=True,timeout=45);pp=m.read_json(protocol)
    snap={'format':'coxy-'+prefix+'-snapshot/1','network':s.args.network,'request':r,'utxos':preview['utxos'],'protocol':pp,'script':{'type':'PlutusV'+str(v),'script':code,'hash':h},'scriptAddress':preview['scriptAddress'],'planDigest':digest,'tip':tip}
    inp=p/(prefix+'-snapshot.json');out=p/(prefix+'-result.json');m.atomic(inp,m.enc(snap));s.run(jid,[node,runtime/'worker.mjs','build',inp,out],timeout=300,env=isolated_env(runtime),cwd=runtime);raw=m.read_json(out);summary=inspect_unsigned(raw,snap)
    if engine=='helios':
        adapter.verify_witnesses(raw,snap)
        if summary['collateral'] and summary['totalCollateral']==snap['utxos'][r['collateral']]['lovelace']:
            summary['collateralWarning']='Entire selected collateral UTxO may be lost if phase-2 validation fails. Review before external signing.'
    # Re-read selected public UTxOs and artifact after building; reject races during evaluation.
    after=plan.resolve_live(s,jid,d);plan.need(after['digest']==digest,'Live UTxO or plan changed during native build; discard and preview again')
    pp_after=p/(prefix+'-protocol-after.json');s.cardano(jid,['conway','query','protocol-parameters','--out-file',pp_after],net=True,timeout=45);plan.need(m.read_json(pp_after)==pp,'Protocol parameters changed during build; preview again')
    hfile=p/'unsigned.cbor.hex';m.atomic(hfile,raw['cbor'].encode('ascii'));return {**summary,'engine':engine,'sdkVersion':adapter.VERSION,'network':s.args.network,'kind':r['kind'],'artifact':a['ref'],'planDigest':digest,'previewJob':j['id'],'cborSha':m.sha(hfile.read_bytes()),'snapshotSha':m.sha(inp.read_bytes()),'message':'Unsigned full transaction CBOR (not CLI tx.body). Review externally; no signature or submission.'}

def export(s,jid,d):
    m=plan.api();p=plan.normalize(d.get('plan'));plan.need(p['kind'] in ('lock','spend','mint'),'Native export supports lock/spend/mint');a,_,_=plan.schema_context(s,p,True);_,code,h,v=m.blueprint.artifact_identity(s,p['artifact']);plan.need(v<=3,'Unsupported SDK script version');script={'type':'PlutusV'+str(v),'script':code,'hash':h};dest=s.jobdir(jid)/'lucid-kit.zip'
    client="""// Same-origin Studio client: the app supplies CoxyAPI and public values. No session token embedded.
export const plan = JSON.parse(%s);
export async function preview(api, values) { const j=await api.post('/api/job',{op:'plan-resolve',plan,values});const x=await api.wait(j.id);if(x.status!=='pass')throw Error(x.message);return x; }
export async function build(api,values,reviewed,confirmation) {if(confirmation!=='TESTNET'||reviewed.status!=='pass'||reviewed.op!=='plan-resolve')throw Error('Review live plan first');const j=await api.post('/api/job',{op:'lucid-build',plan,values,review:'TESTNET',previewJob:reviewed.id,planDigest:reviewed.result.digest});return api.wait(j.id);}
"""%json.dumps(json.dumps(p))
    with zipfile.ZipFile(dest,'w',zipfile.ZIP_DEFLATED) as z:
        for name in ('package.json','worker.mjs','runtime.mjs','README.md'):z.writestr(name,(ROOT/name).read_bytes())
        z.writestr('plan.json',m.enc(p));z.writestr('contract.json',m.enc(script));z.writestr('studio-client.mjs',client)
    return {'title':p['title'],'zipSha':m.sha(dest.read_bytes()),'message':'Portable Node source kit. No runtime values or credentials included. Use reviewed snapshot separately; no hosted wallet or public provider configured.'}
