"""Helios SDK runtime: shared reviewed local-node pipeline, no key access."""
import hashlib
import json
import math
import re
import shutil
import sys
import zipfile
from pathlib import Path
import lucid_runtime as common
import transaction_plan as plan

VERSION='0.6.42'
ENGINE='helios'
ROOT=Path(__file__).resolve().parent/'helios'
FILES=('package.json','package-lock.json','worker.mjs','runtime.mjs')
PACKAGES={'tx-utils':VERSION,'ledger':'0.7.24','uplc':'0.7.20'}

def runtime_dir(s):return plan.api().safe(s.state,'helios-runtime')

def status(s):
    m=plan.api();r=runtime_dir(s);versions={}
    for name in PACKAGES:
        p=m.safe(r,'node_modules/@helios-lang/'+name+'/package.json')
        try:versions[name]=m.read_json(p).get('version') if p.is_file() else None
        except (OSError,ValueError):versions[name]=None
    jobs=[j for j in s.jobs() if j.get('op') in ('helios-install','helios-check')]
    exact=versions==PACKAGES
    return {'nodeAvailable':bool(shutil.which('node')),'npmAvailable':bool(shutil.which('npm')),'requiredVersion':VERSION,'installedVersion':versions['tx-utils'] if exact else None,'packages':versions,'codecCheckPassed':bool(exact and jobs and jobs[0]['status']=='pass'),'nativeBuildVerified':bool(exact and any(j.get('op')=='helios-build' and j.get('status')=='pass' and j.get('network')==s.args.network for j in s.jobs())),'nodeProvider':'Local Dingo via read-only Cardano CLI snapshot','limitations':['Testnet only; reviewed funding and separate collateral','Lock/spend/mint; no reference scripts or hash-only datum','SDK evaluation, independently inspected unsigned CBOR; no signing or submission']}

def prepare(s):
    m=plan.api();r=runtime_dir(s);r.mkdir(mode=0o700,exist_ok=True)
    for name in FILES:m.atomic(m.safe(r,name),(ROOT/name).read_bytes())
    m.atomic(m.safe(r,'empty-global.npmrc'),b'')
    m.atomic(m.safe(r,'.npmrc'),b'')
    return r

def check(s,jid,install=False):
    r=prepare(s);node=shutil.which('node');npm=shutil.which('npm');plan.need(node,'Install Node.js 20+ first')
    env=common.isolated_env(r);v=s.run(jid,[node,'--version'],timeout=10,capture=True,env=env,cwd=r)
    match=re.search(r'v(\d+)\.',v);plan.need(match and int(match.group(1))>=20,'Node.js 20+ required')
    if install:
        plan.need(npm,'npm unavailable; install Node.js with npm')
        s.run(jid,[npm,'ci','--prefix',r,'--registry=https://registry.npmjs.org','--ignore-scripts','--no-audit','--no-fund','--userconfig=/dev/null','--globalconfig='+str(r/'empty-global.npmrc')],timeout=900,env=env,cwd=r)
    plan.need(status(s)['installedVersion']==VERSION,'Install pinned Helios packages first')
    s.run(jid,[node,r/'worker.mjs','check'],timeout=120,env=env,cwd=r)
    return {'sdkVersion':VERSION,'nodeVersion':v,'codecCheck':'pass','nativeBuild':'not established by codec check'}

def verify_witnesses(raw,snap):
    """Check the actual attached script, not merely its claimed hash."""
    rd=common.Reader(bytes.fromhex(raw['cbor']));rd.take(1);body=common.asmap(rd.item());w=common.asmap(rd.item())
    r=snap['request'];kind=r['kind']
    pp=snap['protocol']
    plan.need(len(rd.b)<=pp['maxTxSize'],'Unsigned transaction exceeds max size')
    prices=pp['executionUnitPrices'];limits=pp['maxTxExecutionUnits']
    upper=pp['txFeeFixed']+pp['txFeePerByte']*pp['maxTxSize']+math.ceil(prices['priceMemory']*limits['memory']+prices['priceSteps']*limits['steps'])
    plan.need(pp['txFeeFixed']<=body[2]<=upper,'Fee outside conservative protocol bounds')
    if kind=='lock':
        plan.need(not w,'Unexpected lock witnesses');return
    ver=int(snap['script']['type'][-1]);key={1:3,2:6,3:7}[ver]
    plan.need(set(w)=={key,5},'Unexpected or missing script witnesses')
    scripts=common.seq(w[key]);plan.need(len(scripts)==1 and isinstance(scripts[0],bytes),'Expected one script witness')
    script=scripts[0]
    plan.need(script.hex()==snap['script']['script'].lower() and hashlib.blake2b(bytes([ver])+script,digest_size=28).hexdigest()==snap['script']['hash'],'Script witness identity mismatch')
    plan.need(isinstance(body[11],bytes) and len(body[11])==32,'Invalid script integrity hash')

def build(s,jid,d):return common.build(s,jid,d,sys.modules[__name__])

def export(s,jid,d):
    m=plan.api();p=plan.normalize(d.get('plan'));plan.need(p['kind'] in ('lock','spend','mint'),'Use CLI for reference publication')
    plan.schema_context(s,p,True);_,code,h,v=m.blueprint.artifact_identity(s,p['artifact']);plan.need(v<=3,'Unsupported script version')
    dest=s.jobdir(jid)/'helios-kit.zip'
    client="""// Public visual plan. Supply local Studio API; review before build.
export const plan=JSON.parse(%s);
export async function preview(api,values){const j=await api.post('/api/job',{op:'plan-resolve',plan,values});const r=await api.wait(j.id);if(r.status!=='pass')throw Error(r.message);return r}
export async function build(api,values,reviewed,confirmation){if(confirmation!=='TESTNET'||reviewed.status!=='pass'||reviewed.op!=='plan-resolve')throw Error('Review live plan first');const j=await api.post('/api/job',{op:'helios-build',plan,values,review:'TESTNET',previewJob:reviewed.id,planDigest:reviewed.result.digest});return api.wait(j.id)}
"""%json.dumps(json.dumps(p))
    with zipfile.ZipFile(dest,'w',zipfile.ZIP_DEFLATED) as z:
        for name in (*FILES,'README.md'):z.writestr(name,(ROOT/name).read_bytes())
        z.writestr('plan.json',m.enc(p));z.writestr('contract.json',m.enc({'type':'PlutusV'+str(v),'script':code,'hash':h}));z.writestr('studio-client.mjs',client)
    return {'title':p['title'],'zipSha':m.sha(dest.read_bytes()),'message':'Portable Helios source kit; public plan only. No signing, submission or hosted provider.'}
