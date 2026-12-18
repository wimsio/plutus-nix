"""Visual transaction plans: bounded data bindings, no eval, no shell, no signing.
One artifact, one script spend or mint policy. Backend is authoritative.
"""
import copy
import hashlib
import json
import re

FORMAT = 'coxy-visual-transaction/1'
LIMIT = 2**53-1
IDENT = re.compile(r'[A-Za-z][A-Za-z0-9_-]{0,39}\Z')
TYPES = ['integer','amount','slot','address','pkh','utxo','utxos','data','assets','mint','bytes','path']
KINDS = ['lock','spend','mint','publish']
# Fields are [name, label, type, optional]. Block output references can only point backwards.
BLOCKS = {
 'funding': {'label':'Funding inputs','kinds':KINDS,'fields':[['inputs','Funding UTxOs','utxos',False]]},
 'change': {'label':'Change / fee payer','kinds':KINDS,'fields':[['address','Key payment address','address',False]]},
 'lookup': {'label':'Read live UTxO','kinds':KINDS,'fields':[['ref','Public output reference','utxo',False]],'returns':'ref, address, lovelace, assets, datum (if inline)'},
 'script': {'label':'Spend script UTxO','kinds':['spend'],'fields':[['ref','Script input reference','utxo',False]]},
 'collateral': {'label':'Separate collateral','kinds':['spend','mint'],'fields':[['ref','Pure ADA collateral','utxo',False]]},
 'datum': {'label':'Initialization datum','kinds':['lock'],'fields':[['value','Detailed-schema datum','data',False]]},
 'redeemer': {'label':'Action redeemer','kinds':['spend','mint'],'fields':[['value','Detailed-schema redeemer','data',False]]},
 'lock-value': {'label':'Initialize / reference output value','kinds':['lock','publish'],'fields':[['lovelace','Lovelace','amount',False],['assets','Native assets','assets',True]]},
 'output': {'label':'Payment / continuing output','kinds':['spend','mint'],'fields':[['address','Recipient address','address',False],['lovelace','Lovelace','amount',False],['assets','Native assets','assets',True],['datum','Inline datum','data',True]]},
 'signer': {'label':'Required signer','kinds':KINDS,'fields':[['pkh','Payment key hash','pkh',False]]},
 'deadline-after': {'label':'Deadline → valid-from slot (ceil)','kinds':KINDS,'fields':[['milliseconds','POSIX deadline (milliseconds)','integer',False]],'returns':'slot'},
 'deadline-before': {'label':'Deadline → valid-until slot (floor)','kinds':KINDS,'fields':[['milliseconds','POSIX deadline (milliseconds)','integer',False]],'returns':'exclusive slot'},
 'validity': {'label':'Validity interval (slots)','kinds':KINDS,'fields':[['from','Valid from slot','slot',True],['until','Valid until slot (exclusive)','slot',True]]},
 'mint': {'label':'Mint / burn quantities','kinds':['mint'],'fields':[['tokens','Hex token name → signed quantity','mint',False]]},
 'add': {'label':'Calculate: add','kinds':KINDS,'fields':[['a','A','integer',False],['b','B','integer',False]],'returns':'integer'},
 'subtract': {'label':'Calculate: subtract','kinds':KINDS,'fields':[['a','A','integer',False],['b','B','integer',False]],'returns':'integer'},
 'mul-div': {'label':'Calculate: floor(A × B / D)','kinds':KINDS,'fields':[['a','A','integer',False],['b','B','integer',False],['d','Positive denominator','amount',False]],'returns':'integer (non-negative operands)'},
 'data-int': {'label':'Encode integer as Plutus Data','kinds':KINDS,'fields':[['value','Exact integer','integer',False]],'returns':'data: int'},
 'data-bytes': {'label':'Encode bytes as Plutus Data','kinds':KINDS,'fields':[['value','Hexadecimal bytes','bytes',False]],'returns':'data: bytes'},
 'replace-data': {'label':'Update nested Plutus Data','kinds':KINDS,'fields':[['source','Original datum / data','data',False],['path','Path to a data node (JSON array)','path',False],['value','Replacement data node','data',False]],'returns':'new data (source unchanged)'},
 'assert-min': {'label':'Guard: minimum integer','kinds':KINDS,'fields':[['value','Calculated amount','integer',False],['minimum','Required minimum','integer',False]],'returns':'verified integer'},
 'key-address': {'label':'Derive testnet key address','kinds':KINDS,'fields':[['pkh','Public payment key hash','pkh',False]],'returns':'address (enterprise, no stake credential)'},
}
REPEAT = {'deadline-after','deadline-before','lookup','output','signer','add','subtract','mul-div','key-address','data-int','data-bytes','replace-data','assert-min'}
REQUIRED = {'lock':{'funding','change','datum','lock-value'},'publish':{'funding','change','lock-value'},'spend':{'funding','change','script','collateral','redeemer','output'},'mint':{'funding','change','collateral','redeemer','mint','output'}}

def configure(module):
    global _api
    _api=module

def api():
    # Same module instance when Studio runs as __main__.
    return _api

def need(ok,msg):
    # ValueError is handled by both HTTP and the Studio worker.
    if not ok: raise ValueError(msg)

def keys(x,required,optional=()):
    need(isinstance(x,dict) and set(required)<=set(x)<=set(required)|set(optional),'Unexpected or missing object fields')

def safe_int(x,lo=-LIMIT,hi=LIMIT):
    need(type(x) is int and lo<=x<=hi,'Expected exact integer within allowed range');return x

def identifier(x):
    need(isinstance(x,str) and IDENT.fullmatch(x),'Invalid variable/block identifier');return x

def typed(t,v):
    m=api()
    if t in ('integer','amount','slot'):return safe_int(v,1 if t=='amount' else 0 if t=='slot' else -LIMIT)
    if t=='address':return m.addr(v)
    if t=='pkh':
        need(isinstance(v,str) and re.fullmatch(r'[0-9a-fA-F]{56}',v),'Expected public 28-byte payment key hash');return v.lower()
    if t=='utxo':return m.utxo(v)
    if t=='utxos':
        need(isinstance(v,list) and 1<=len(v)<=20,'Select 1–20 funding inputs');a=[m.utxo(i) for i in v];need(len(set(a))==len(a),'Duplicate funding inputs');return a
    if t=='bytes':
        need(isinstance(v,str) and len(v)<=4096 and len(v)%2==0 and re.fullmatch(r'[a-fA-F0-9]*',v),'Expected hexadecimal bytes');return v.lower()
    if t=='path':
        need(isinstance(v,list) and len(v)<=16,'Path must be a JSON array of keys and indexes');
        for x in v:need(type(x) is int and 0<=x<=127 or isinstance(x,str) and x in ('fields','list','map','k','v'),'State-update path must address a nested Data node')
        return copy.deepcopy(v)
    if t=='data':
        m.valid_data(v)
        def exact(x):
            if 'int' in x:safe_int(x['int'])
            for k in ('fields','list'):
                for y in x.get(k,[]):exact(y)
            for y in x.get('map',[]):exact(y['k']);exact(y['v'])
        exact(v);return copy.deepcopy(v)
    if t in ('assets','mint'):
        need(isinstance(v,dict) and len(v)<=32 and (t!='mint' or v),'Expected asset quantity object');o={}
        for k,n in v.items():
            if t=='assets':k=m.asset(k);safe_int(n,1)
            else:k=typed('bytes',k);need(len(k)<=64,'Token name exceeds 32 bytes');safe_int(n);need(n!=0,'Mint quantity cannot be zero')
            need(k not in o,'Duplicate normalized asset');o[k]=n
        return o
    raise ValueError('Unsupported value type')

def metadata():return {'format':FORMAT,'types':TYPES,'kinds':KINDS,'blocks':BLOCKS,'exampleAddress':api().bech32_address('addr_test',bytes.fromhex('60'+'11'*28))}

def normalize(plan):
    keys(plan,['format','title','network','kind','artifact','variables','blocks'],['blueprint','validator'])
    need(plan['format']==FORMAT and plan['network'] in ('preprod','preview') and plan['kind'] in KINDS,'Unsupported plan version/network/action')
    need(isinstance(plan['title'],str) and 1<=len(plan['title'].strip())<=100,'Enter plan title (1–100 chars)')
    need(plan['artifact'] is None or isinstance(plan['artifact'],str) and len(plan['artifact'])<=200,'Invalid artifact reference')
    need(isinstance(plan['variables'],list) and len(plan['variables'])<=32,'At most 32 variables');names={}
    for v in plan['variables']:
        keys(v,['name','type'],['schema']);n=identifier(v['name']);need(n not in names and v['type'] in TYPES,'Duplicate variable or unsupported type')
        if 'schema' in v:need(v['type']=='data' and v['schema'] in ('datum','redeemer'),'Invalid schema role')
        names[n]=v
    need(isinstance(plan['blocks'],list) and 1<=len(plan['blocks'])<=64,'Expected 1–64 blocks');seen=set();counts={};kind=plan['kind']
    for b in plan['blocks']:
        keys(b,['id','type','fields']);i=identifier(b['id']);t=b['type'];need(i not in seen and t in BLOCKS and kind in BLOCKS[t]['kinds'],'Duplicate ID or incompatible block: '+str(t));fs=BLOCKS[t]['fields'];keys(b['fields'],[f[0] for f in fs if not f[3]],[f[0] for f in fs if f[3]])
        for e in b['fields'].values():
            need(isinstance(e,dict),'Expected literal or data binding')
            if set(e)=={'literal'}:continue
            need(set(e) in ({'var','path'},{'block','path'}),'Only literal, variable or prior-block binding is supported')
            src='var' if 'var' in e else 'block';n=identifier(e[src]);need(n in (names if src=='var' else seen),'Unknown or forward binding: '+n)
            path=e['path'];need(isinstance(path,list) and len(path)<=16,'Binding path too deep')
            for k in path:need(type(k) is int and 0<=k<=127 or isinstance(k,str) and 1<=len(k)<=128 and k not in ('__proto__','prototype'), 'Invalid binding path component')
        seen.add(i);counts[t]=counts.get(t,0)+1;need(t in REPEAT or counts[t]==1,'Only one '+t+' block is allowed')
    need(REQUIRED[kind]<=set(counts),'Missing required blocks: '+', '.join(sorted(REQUIRED[kind]-set(counts))))
    for t,n in [('lookup',8),('output',20),('signer',20)]:need(counts.get(t,0)<=n,'Too many '+t+' blocks')
    return copy.deepcopy(plan)

def schema_context(s,p,live=False):
    m=api();doc=p.get('blueprint');artifact=p['artifact'];a=None;args={};script_address=None
    need(p['network']==s.args.network,'Plan network differs from Studio network')
    if artifact:
        a,code,h,version=m.blueprint.artifact_identity(s,artifact)
        need(p['kind']=='publish' or a['role']==('policy' if p['kind']=='mint' else 'validator'),'Artifact role does not match action')
        if a['role']=='validator':script_address=m.bech32_address('addr_test',bytes.fromhex('70'+h))
    if doc is not None:
        meta=m.blueprint.inspect(doc);i=p.get('validator');need(type(i) is int and 0<=i<len(meta['validators']),'Choose blueprint validator');row=meta['validators'][i];v=doc['validators'][i]
        need(not row['problems'] and not row['hasParameters'],'Resolve schema problems and apply parameters before use')
        args={x['kind']:x['binding'] for x in row['args']};need('redeemer' in args,'Missing redeemer schema')
        if a:
            need(doc['preamble'].get('plutusVersion')=='v'+str(version) and isinstance(v.get('compiledCode'),str) and v['compiledCode'].lower()==code and isinstance(v.get('hash'),str) and v['hash'].lower()==h,'Blueprint does not match fresh artifact code/hash/language')
            need(('datum' in args)==(a['role']=='validator'),'Blueprint role mismatch')
            for x in row['args']:need(x.get('purpose') in (None,'mint' if a['role']=='policy' else 'spend'),'Blueprint purpose mismatch')
    if live:
        need(a is not None,'Select fresh compiled artifact for live preview')
        need(p['kind']=='publish' or doc is not None,'Attach matching Blueprint before live lock/spend/mint')
        gate=m.designer.transaction_guard(s,a['target']);need(gate is None or gate['ok'],'Generated contract readiness gate failed: '+('; '.join(gate['reasons']) if gate else ''))
    return a,args,script_address

def binding_value(e,variables,results):
    if 'literal' in e:return e['literal']
    src='var' if 'var' in e else 'block';v=(variables if src=='var' else results)[e[src]]
    for k in e['path']:
        if isinstance(v,dict) and isinstance(k,str) and k in v:v=v[k]
        elif isinstance(v,list) and type(k) is int and 0<=k<len(v):v=v[k]
        else:raise ValueError('Binding path does not exist: '+e[src]+'.'+'.'.join(map(str,e['path'])))
    return v

def public_output(ref,o):
    """Normalize public CLI UTxO value; never fetch keys or wallet secrets."""
    need(isinstance(o,dict),'UTxO missing: '+ref);value=o.get('value');need(isinstance(value,dict),'UTxO value missing');assets={}
    for policy,tokens in value.items():
        if policy=='lovelace':continue
        if isinstance(tokens,dict):
            for name,n in tokens.items():assets[policy+('.'+name if name else '')]=n
        else:assets[policy]=tokens
    out={'ref':ref,'address':typed('address',o.get('address')),'lovelace':typed('amount',value.get('lovelace')),'assets':typed('assets',assets)}
    if o.get('inlineDatum') is not None:out['datum']=typed('data',o['inlineDatum'])
    # Preserve public output metadata for native SDK reconstruction and review digest.
    for k in ('inlineDatumhash','inlineDatumHash','datumhash','datumHash'):
        if o.get(k) is not None:
            h=o[k]
            if isinstance(h,str) and re.fullmatch(r'[a-fA-F0-9]{64}',h):out['datumHash']=h.lower();break
            out['unrecognizedDatumMetadata']=True
    raw=o.get('inlineDatumRaw')
    if raw is not None:
        if isinstance(raw,str) and len(raw)<=65536 and len(raw)%2==0 and re.fullmatch(r'[a-fA-F0-9]+',raw):out['datumCbor']=raw.lower()
        else:out['unrecognizedDatumMetadata']=True
    if o.get('referenceScript') is not None:out['hasReferenceScript']=True
    return out

def resolve(s,plan,values,lookup=None):
    m=api();p=normalize(plan);live=lookup is not None;a,schemas,script_address=schema_context(s,p,live)
    keys(values,[v['name'] for v in p['variables']]);vs={};results={};trace=[];cache={};d={'op':'tx','kind':p['kind'],'artifact':p['artifact'],'signers':[]};outputs=[]
    def get(ref):
        need(live,'Read live UTxO block requires Live preview (node query)')
        if ref not in cache:cache[ref]=public_output(ref,lookup(ref))
        return cache[ref]
    def check_data(role,v):
        if role in schemas:m.blueprint.validate_value(schemas[role],v)
        return v
    for var in p['variables']:
        n=var['name'];vs[n]=typed(var['type'],values[n]);role=var.get('schema');
        if role:need(role in schemas,'Attach a blueprint with '+role+' schema for '+n);check_data(role,vs[n])
    for b in p['blocks']:
        t=b['type'];i=b['id'];fs=BLOCKS[t]['fields']
        try:
            f={name:typed(typ,binding_value(b['fields'][name],vs,results)) for name,_,typ,_ in fs if name in b['fields']}
            if t=='funding':d['inputs']=f['inputs'];r=f['inputs']
            elif t=='change':d['change']=m.addr(f['address'],key=True);r=d['change']
            elif t=='lookup':r=get(f['ref'])
            elif t=='script':d['scriptInput']=f['ref'];r=f['ref']
            elif t=='collateral':d['collateral']=f['ref'];r=f['ref']
            elif t=='datum':d['datum']=check_data('datum',f['value']);r=d['datum']
            elif t=='redeemer':d['redeemer']=check_data('redeemer',f['value']);r=d['redeemer']
            elif t=='lock-value':
                d['lovelace']=f['lovelace'];d['assets']=f.get('assets',{});need(d['kind']!='publish' or not d['assets'],'Reference publication only supports ADA');r=f
            elif t=='output':outputs.append(f);r=f
            elif t=='signer':d['signers'].append(f['pkh']);r=f['pkh']
            elif t in ('deadline-after','deadline-before'):
                import lucid_runtime
                r=lucid_runtime.deadline_slot(p['network'],f['milliseconds'],t.split('-')[1])
            elif t=='validity':
                need(bool(f),'Set at least one validity boundary');d.update({k:v for k,v in [('validFrom',f.get('from')),('validUntil',f.get('until'))] if v is not None});need('from' not in f or 'until' not in f or f['from']<f['until'],'Empty validity interval');r=f
            elif t=='mint':d['mint']=f['tokens'];r=f['tokens']
            elif t=='add':r=safe_int(f['a']+f['b'])
            elif t=='subtract':r=safe_int(f['a']-f['b'])
            elif t=='mul-div':need(f['a']>=0 and f['b']>=0,'mul-div requires non-negative operands');r=safe_int(f['a']*f['b']//f['d'])
            elif t=='data-int':r={'int':f['value']}
            elif t=='data-bytes':r={'bytes':f['value']}
            elif t=='replace-data':
                r=copy.deepcopy(f['source']);path=f['path'];cur=r
                if not path:r=f['value']
                else:
                    for k in path[:-1]:
                        need(isinstance(cur,dict) and isinstance(k,str) and k in cur or isinstance(cur,list) and type(k) is int and 0<=k<len(cur),'State update path not found');cur=cur[k]
                    k=path[-1];need(isinstance(cur,dict) and isinstance(k,str) and k in cur or isinstance(cur,list) and type(k) is int and 0<=k<len(cur),'State update path not found');typed('data',cur[k]);cur[k]=f['value']
                r=typed('data',r)
            elif t=='assert-min':need(f['value']>=f['minimum'],'Calculated value is below required minimum');r=f['value']
            elif t=='key-address':r=m.bech32_address('addr_test',bytes.fromhex('60'+f['pkh']))
            results[i]=r;trace.append({'id':i,'type':t,'value':r})
        except (ValueError,m.Problem,KeyError,TypeError) as e:raise ValueError('Block '+i+' ('+t+'): '+str(e)) from e
    need(len(set(d['signers']))==len(d['signers']),'Duplicate required signers')
    refs=d['inputs']+[d[k] for k in ('scriptInput','collateral') if k in d];need(len(refs)==len(set(refs)),'Funding, collateral and script input must be distinct')
    if outputs:d['outputs']=outputs
    for o in outputs:
        m.value_string(o)
        if script_address and o['address']==script_address:
            need('datum' in o,'Continuing output needs inline datum');check_data('datum',o['datum'])
    if live:
        for ref in d['inputs']:need(get(ref)['address']==d['change'],'Funding input is not at the fee payer address: '+ref)
        if 'collateral' in d:
            col=get(d['collateral']);need(col['address']==d['change'] and not col['assets'],'Collateral must be separate, pure ADA at fee payer address')
        if 'scriptInput' in d:
            u=get(d['scriptInput']);need(u['address']==script_address,'Script UTxO does not match selected enterprise script address');need('datum' in u,'Script input needs inline datum');check_data('datum',u['datum'])
    warnings=['Plan is transaction intent, not proof of validator semantics. Review all recipients, amounts, required signers, slots, ABI and contract rules.','Fees, minimum ADA, execution budgets and change are calculated during the selected runtime build, not by this preview.']
    if not live:warnings.append('Offline preview only: UTxOs and node readiness are not checked. Live preview is required to build.')
    if not p.get('blueprint'):warnings.append('No linked blueprint; schema and artifact binding not verified.')
    if str((p.get('blueprint') or {}).get('preamble',{}).get('description','')).startswith('SOURCE-DERIVED'):warnings.append('Source-derived draft: verify actual compiler serialization before funding.')
    # Digest includes entire normalized plan, typed values, resolved intent, artifact identity and observed outputs.
    digest=hashlib.sha256(json.dumps({'plan':p,'values':vs,'request':d,'utxos':cache,'artifactSha':a['sha'] if a else None},sort_keys=True,separators=(',',':'),ensure_ascii=True,allow_nan=False).encode()).hexdigest()
    result={'request':d,'trace':trace,'utxos':cache,'digest':digest,'live':live,'artifactSha':a['sha'] if a else None,'scriptAddress':script_address,'warnings':warnings}
    need(len(json.dumps(result,ensure_ascii=True,allow_nan=False))<=4_000_000,'Resolved preview exceeds size limit; reduce repeated data')
    return result

def resolve_live(s,jid,d):
    m=api();p=s.jobdir(jid);counter=[0];import uuid;prefix=uuid.uuid4().hex[:8]
    def query(ref):
        counter[0]+=1;f=p/('plan-utxo-'+prefix+'-'+str(counter[0])+'.json');s.cardano(jid,['conway','query','utxo','--tx-in',ref,'--out-file',f],net=True,timeout=45);u=m.read_json(f);return u.get(ref) if isinstance(u,dict) else None
    return resolve(s,d.get('plan'),d.get('values'),query)

def build(s,jid,d):
    need(d.get('review')=='TESTNET','Type TESTNET after reviewing live plan and contract rules')
    j=s.record(d.get('previewJob'));need(j['op']=='plan-resolve' and j['status']=='pass' and j['network']==s.args.network,'Select successful live preview on this network')
    expected=j['result']['digest'];need(d.get('planDigest')==expected,'Reviewed plan digest differs from live preview')
    preview=resolve_live(s,jid,d);need(preview['digest']==expected,'Plan, values, artifact or live UTxO changed since review. Run Live preview again.')
    req={**preview['request'],'review':'TESTNET'};r=s.build_tx(jid,req);return {**r,'planDigest':expected,'previewJob':j['id']}
