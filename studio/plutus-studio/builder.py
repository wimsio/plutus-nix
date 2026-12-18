"""Cardano visual builder: public layout, conservative source schema hints, trusted local runtime.
No signing, no private wallet material, no execution of user source overrides.
"""
import hashlib, io, json, re, uuid, zipfile
from pathlib import Path

EDITABLE = ('index.html','style.css','app.js','offchain.js','README.txt')
PUBLIC = EDITABLE + ('config.js','manifest.json','contract.plutus','api.js','tx.js','schema-form.js','schema-form.css')
KINDS = ('publish','lock','spend','mint')
INPUTS = ('int','bytes','pkh','bool','json','date','select')
CONTENT = ('heading','divider','note','wallet','state','receipt')
HEXID = re.compile(r'[a-f0-9]{32}\Z')
CID = re.compile(r'[a-zA-Z][a-zA-Z0-9_-]{0,63}\Z')

# Inject existing helpers instead of importing the running __main__ module.
def configure(helpers, web):
    global need,safe,atomic,enc,sha,read_json,read_text,WEB
    need,safe,atomic,enc,sha,read_json,read_text=helpers
    WEB=web

def string(v,n=100):
    need(isinstance(v,str) and len(v)<=n and '\x00' not in v,'Invalid public builder text')
    return v

def idx(v):
    need(type(v) is int and 0<=v<=65535,'Invalid constructor or field position')
    return v

def role_ok(kind,role):
    return kind=='publish' or (role=='validator' and kind in ('lock','spend')) or (role=='policy' and kind=='mint')

def source_hints(s,target):
    """Only explicit constructor indices; never invent an ABI or infer script entry points."""
    targets=[x for x in s.catalog()['targets'] if x['name']==target]
    paths=set(targets[0]['files'] if targets else [])
    # Shared split types are a dependency of these three validators.
    if target in ('project-escrow','milestone','dispute'):
        paths.update(x for x in s.catalog()['files'] if x.startswith('src/targets/split-common/'))
    results=[]
    for path in sorted(paths):
        src=s.source(path)['text']
        src=re.sub(r'--[^\n]*','',src)
        for m in re.finditer(r"\bmakeIsDataIndexed\s+''([A-Z]\w*)\s*\[(.*?)\]",src,re.S):
            name=m[1]; pairs=re.findall(r"\(\s*'([A-Z]\w*)\s*,\s*(\d+)\s*\)",m[2]);
            dm=re.search(r'^\s*(?:data|newtype)\s+'+re.escape(name)+r'\b[^=\n]*\s*=\s*(.*?)(?=\n(?:\S|\s*deriving\b)|\Z)',src,re.M|re.S)
            if not dm: continue
            declaration=dm[1].strip()
            for ctor,index in pairs:
                c=re.search(r'(?:^|\|)\s*'+re.escape(ctor)+r'\b(.*?)(?=\||\Z)',declaration,re.S)
                if not c: continue
                rest=c[1].strip(); fields=[]; complete=True
                if rest.startswith('{') and '}' in rest:
                    for field in rest[1:rest.index('}')].split(','):
                        f=re.fullmatch(r'\s*(\w+)\s*::\s*(.+?)\s*',field,re.S)
                        if not f: complete=False; break
                        fields.append((f[1],f[2]))
                elif rest:
                    # Simple positional arguments only; complex applications use manual JSON.
                    if re.fullmatch(r'(?:[A-Z][\w.]*\s*)+',rest): fields=[('argument '+str(i+1),t) for i,t in enumerate(rest.split())]
                    else: complete=False
                if not complete: continue
                types={'Integer':'int','POSIXTime':'int','BuiltinByteString':'bytes','PubKeyHash':'pkh','CurrencySymbol':'bytes','TokenName':'bytes','Bool':'bool','BuiltinData':'json'}
                results.append({'type':name,'constructor':ctor,'index':int(index),'file':path,'fields':[{'label':label,'haskellType':typ,'type':types.get(typ.split('.')[-1],'json')} for label,typ in fields]})
    return results

def hints(s,ref):
    _,a=s.artifact(ref)
    return {'artifact':a,'fresh':a['stamp']==s.stamp(),'schemas':source_hints(s,a['target']),'note':'Source-level hints only. Select actual datum/redeemer and verify encoding with the Haskell instance. Nested types require detailed-schema JSON. No compiled ABI is inferred.'}

def normalize(s,d):
    need(isinstance(d,dict),'Expected builder project')
    title=string(d.get('title'),100).strip(); need(title,'Enter a title')
    ref=d.get('artifact'); _,a=s.artifact(ref)
    need(d.get('layout') in ('single','two-column'),'Choose a layout')
    need(d.get('network')==s.args.network,'Project network mismatch')
    actions=d.get('actions'); need(isinstance(actions,list) and 1<=len(actions)<=12,'Choose 1-12 actions')
    out=[]; ids=set()
    for action in actions:
        need(isinstance(action,dict),'Invalid action'); aid=action.get('id'); kind=action.get('kind')
        need(isinstance(aid,str) and CID.fullmatch(aid) and aid not in ids,'Invalid or duplicate action ID'); ids.add(aid)
        need(kind in KINDS and role_ok(kind,a['role']),'Action does not match script role')
        label=string(action.get('label'),80).strip(); need(label,'Enter action label')
        controls=action.get('controls'); need(isinstance(controls,list) and len(controls)<=60,'Too many controls'); norm=[]; cids=set(); slots={'datum':[],'redeemer':[]}
        for c in controls:
            need(isinstance(c,dict),'Invalid control'); cid=c.get('id'); typ=c.get('type')
            need(isinstance(cid,str) and CID.fullmatch(cid) and cid not in cids,'Invalid or duplicate control ID'); cids.add(cid)
            need(typ in INPUTS+CONTENT,'Unsupported control type')
            labelc=string(c.get('label'),100); need(labelc or typ=='divider','Control requires label')
            width=c.get('width','full'); need(width in ('full','half'),'Invalid control width')
            css=c.get('cssClass',''); need(isinstance(css,str) and re.fullmatch(r'[a-zA-Z0-9_-]{0,40}',css),'Invalid CSS class')
            x={'id':cid,'type':typ,'label':labelc,'help':string(c.get('help',''),300),'placeholder':string(c.get('placeholder',''),100),'width':width,'cssClass':css}
            if typ in INPUTS:
                dest=c.get('dest'); need(dest in ('datum','redeemer'),'Input needs a datum or redeemer binding')
                pos=idx(c.get('slot')); slots[dest].append(pos); x.update(dest=dest,slot=pos)
                if typ=='select':
                    opts=c.get('options'); need(isinstance(opts,list) and 1<=len(opts)<=30,'Select needs 1-30 constructor labels')
                    x['options']=[{'label':string(o['label'],80),'index':idx(o['index'])} for o in opts]
            norm.append(x)
        for dest,positions in slots.items(): need(sorted(positions)==list(range(len(positions))),'Use unique contiguous '+dest+' field positions starting at 0')
        # A lock cannot consume a redeemer; a spend/mint cannot set an input datum.
        need(not slots['redeemer'] or kind in ('spend','mint'),'Redeemer controls need spend/mint')
        need(not slots['datum'] or kind=='lock','Datum controls need lock/initialize')
        manual=action.get('manualData') is True; need(not manual or not any(slots.values()),'Manual data mode cannot also bind constructor fields')
        item={'id':aid,'kind':kind,'label':label,'manualData':manual,'datumIndex':idx(action.get('datumIndex',0)),'redeemerIndex':idx(action.get('redeemerIndex',0)),'controls':norm}
        if action.get('schemaBinding') is not None:
            import blueprint
            b=action['schemaBinding'];need(isinstance(b,dict) and manual and kind in ('lock','spend','mint') and b.get('artifactSha')==a['sha'],'Recursive schema must be bound to the selected script export; regenerate if changed')
            item['schemaBinding']={**blueprint.binding(b['schema'],b.get('definitions',{})),'artifactSha':a['sha'],'origin':string(b.get('origin','Unreviewed schema'),100)}
        out.append(item)
    return {'schema':1,'title':title,'description':string(d.get('description',''),500),'artifact':ref,'network':s.args.network,'layout':d['layout'],'actions':out,'reviewed':d.get('reviewed') is True}

def readiness(s,d):
    d=normalize(s,d); _,a=s.artifact(d['artifact']); checks=[
        {'name':'Exported script integrity','ok':True},
        {'name':'Source and build configuration match export','ok':a['stamp']==s.stamp()},
        {'name':'Reviewed datum/redeemer encoding and transaction semantics','ok':d['reviewed']},
        {'name':'Action/script role and typed field bindings','ok':True},
        {'name':'Cardano CLI installed','ok':bool(s.cli)},
        {'name':'Node socket configured','ok':bool(s.node_socket)}]
    import designer
    gate=designer.transaction_guard(s,a['target'])
    if gate is not None:checks.insert(4,{'name':'Designer source and test gate: '+('; '.join(gate['reasons']) or 'passed'),'ok':gate['ok']})
    return {'checks':checks,'ready':all(c['ok'] for c in checks[:-2]),'nodeConfigured':all(c['ok'] for c in checks[-2:]),'note':'Readiness does not certify contract security, a live node, or a deployed state UTxO. Verify public state and run testnet evaluation before signing.'}

def project_dir(s,id):
    need(isinstance(id,str) and HEXID.fullmatch(id),'Invalid builder project ID')
    return safe(s.state,'builder/'+id)

def load(s,id):
    p=safe(project_dir(s,id),'record.json'); need(p.is_file(),'Builder project not found'); r=read_json(p)
    return {**r,'revision':sha(enc(r))}

def projects(s):
    root=safe(s.state,'builder'); root.mkdir(mode=0o700,exist_ok=True); out=[]
    for p in root.iterdir():
        if HEXID.fullmatch(p.name) and p.is_dir() and not p.is_symlink():
            try:
                r=load(s,p.name); out.append({'id':p.name,'title':r['draft']['title'],'network':r['draft']['network'],'revision':r['revision']})
            except (OSError,ValueError,KeyError): pass
    return {'projects':out}

def save(s,d):
    with s.lock:
        s.idle(); draft=normalize(s,d.get('draft')); id=d.get('id') or uuid.uuid4().hex; p=project_dir(s,id)
        if p.exists(): need(load(s,id)['revision']==d.get('revision'),'Saved project changed; reload before overwriting')
        else: need(not d.get('revision'),'Saved project missing; create a new project')
        overrides=d.get('overrides',{}); need(isinstance(overrides,dict) and all(k in EDITABLE for k in overrides),'Invalid editable source filename')
        clean={k:string(v,120000) for k,v in overrides.items()}; need(sum(len(v.encode()) for v in clean.values())<=300000,'Source overrides too large')
        rec={'id':id,'draft':draft,'overrides':clean}; atomic(safe(p,'record.json'),enc(rec)); return load(s,id)

def render(s,draft,id=None):
    d=normalize(s,draft); p,a=s.artifact(d['artifact']); config={**d,'artifact':a,'id':id,'version':'0.4.4'}
    return {'index.html':read_text(WEB/'runtime.html'),'style.css':read_text(WEB/'runtime.css'),'app.js':read_text(WEB/'runtime.js'),'offchain.js':read_text(WEB/'offchain.js'),'README.txt':read_text(WEB/'runtime-readme.txt'),'config.js':'window.COX_BUILDER = '+enc(config).decode().replace('\u2028','\\u2028').replace('\u2029','\\u2029')+';\n','manifest.json':enc(config).decode(),'contract.plutus':p.read_text(),'api.js':read_text(WEB/'api.js'),'tx.js':read_text(WEB/'tx.js'),'schema-form.js':read_text(WEB/'schema-form.js'),'schema-form.css':read_text(WEB/'schema-form.css')}

def source(s,d):
    files=render(s,d.get('draft')); return {'files':{k:files[k] for k in EDITABLE}}

def runtime(s,id,name):
    need(name in PUBLIC,'Unknown runtime file'); r=load(s,id); check=readiness(s,r['draft']); need(check['ready'],'Runtime not ready: re-export and review bindings');
    # Never execute edited/exported source on Studio origin.
    return render(s,r['draft'],id)[name].encode()

def download(s,id):
    r=load(s,id); check=readiness(s,r['draft']); need(check['ready'],'Re-export script and review bindings before export'); files=render(s,r['draft']); files.update(r['overrides']); buf=io.BytesIO()
    with zipfile.ZipFile(buf,'w',zipfile.ZIP_DEFLATED) as z:
        for k,v in files.items(): z.writestr(k,v)
    return buf.getvalue()
