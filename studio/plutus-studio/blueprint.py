"""Bounded CIP-57 Plutus Data subset, explicit source-derived drafts, no compiler execution.
Source types are hints, never proof of a compiled ABI. No remote refs or code evaluation.
"""
import copy, hashlib, json, re

MAX_DEPTH=24
MAX_ITEMS=128
MAX_INT=2**53-1
PRIMITIVES={'Integer':{'dataType':'integer'},'POSIXTime':{'dataType':'integer','description':'POSIX milliseconds'},'BuiltinByteString':{'dataType':'bytes'},'PubKeyHash':{'dataType':'bytes','minLength':28,'maxLength':28},'ScriptHash':{'dataType':'bytes','minLength':28,'maxLength':28},'CurrencySymbol':{'dataType':'bytes','maxLength':28},'TokenName':{'dataType':'bytes','maxLength':32}}
META={'title','description','$comment'}
CONSTRAINTS={'integer':{'minimum','maximum','exclusiveMinimum','exclusiveMaximum','multipleOf'},'bytes':{'minLength','maxLength','enum'},'list':{'items','minItems','maxItems','uniqueItems'},'map':{'keys','values','minItems','maxItems'},'constructor':{'index','fields'}}

def configure(check,validate):
    global need,valid_data
    need,valid_data=check,validate

def ctor(name,index,fields):return {'title':name,'dataType':'constructor','index':index,'fields':fields}
def ref(name):return {'$ref':'#/definitions/'+name.replace('~','~0').replace('/','~1')}
def lookup(r,defs):
    need(isinstance(r,str) and r.startswith('#/definitions/'),'Only local #/definitions/ references are supported')
    key=r[len('#/definitions/'):];need('/' not in key and not re.search(r'~(?![01])',key),'Invalid JSON pointer')
    key=key.replace('~1','/').replace('~0','~');need(key in defs,'Missing definition: '+key);return defs[key],key

def check_schema(root,defs):
    need(isinstance(defs,dict) and len(defs)<=256 and all(isinstance(k,str) and 0<len(k)<=300 for k in defs),'Invalid definitions registry')
    seen=set();budget=[6000]
    def walk(s,depth=0):
        budget[0]-=1;need(budget[0]>=0 and depth<=MAX_DEPTH and isinstance(s,dict),'Schema too large/deep or malformed')
        for k in META & s.keys():need(isinstance(s[k],str) and len(s[k])<=4000,'Invalid schema annotation')
        if '$ref' in s:
            need(set(s)<=META|{'$ref'},'Reference siblings with validation are unsupported');d,k=lookup(s['$ref'],defs)
            if k not in seen:seen.add(k);walk(d,depth+1)
            return
        combos=set(s)&{'anyOf','oneOf','allOf'}
        if combos:
            need(len(combos)==1 and set(s)<=META|combos,'Combined schema keywords require manual authoring');k=next(iter(combos));ss=s[k];need(isinstance(ss,list) and 0<len(ss)<=64,'Invalid schema alternatives')
            for x in ss:walk(x,depth+1)
            return
        t=s.get('dataType');need(t is None or t in CONSTRAINTS,'Unsupported data type: '+str(t));need(set(s)<=META|({'dataType'}|CONSTRAINTS[t] if t else set()),'Unsupported schema keyword(s): '+', '.join(sorted(set(s)-(META|({'dataType'}|CONSTRAINTS[t] if t else set())))))
        if not t:return # opaque: manual detailed JSON, never inferred
        if t=='constructor':
            need(type(s.get('index')) is int and 0<=s['index']<=2**32-1,'Invalid constructor index');fs=s.get('fields');need(isinstance(fs,list) and len(fs)<=MAX_ITEMS,'Invalid constructor fields')
            for x in fs:walk(x,depth+1)
        elif t=='bytes':
            if 'enum' in s:need(isinstance(s['enum'],list) and 0<len(s['enum'])<=128 and all(isinstance(x,str) and len(x)<=4096 and re.fullmatch(r'(?:[0-9a-fA-F]{2})*',x) for x in s['enum']),'Invalid byte enum')
        elif t=='list':
            if 'items' in s:
                it=s['items'];need(not isinstance(it,list) or len(it)<=MAX_ITEMS,'Tuple too long')
                for x in it if isinstance(it,list) else [it]:walk(x,depth+1)
            if 'uniqueItems' in s:need(type(s['uniqueItems']) is bool,'Invalid uniqueItems')
        elif t=='map':
            for k in ('keys','values'):
                if k in s:walk(s[k],depth+1)
        for k in ('minItems','maxItems','minLength','maxLength','minimum','maximum','exclusiveMinimum','exclusiveMaximum','multipleOf'):
            if k in s:need(type(s[k]) is int and abs(s[k])<=MAX_INT and (not k.startswith(('minI','maxI','minL','maxL')) or s[k]>=0) and (k!='multipleOf' or s[k]>0),'Invalid bound: '+k)
        for lo,hi in [('minimum','maximum'),('minItems','maxItems'),('minLength','maxLength')]:
            if lo in s and hi in s:need(s[lo]<=s[hi],'Inconsistent bounds')
    walk(root)
    # Reject unproductive cycles through only refs/combinators. Recursive data under fields/items is OK.
    # Bound alias expansion separately; avoid exponential graphs.
    alias_budget=[10000]
    def bounded_alias(s,trail):
        alias_budget[0]-=1;need(alias_budget[0]>=0 and len(trail)<=MAX_DEPTH,'Reference expansion too complex')
        if '$ref' in s:
            d,k=lookup(s['$ref'],defs);need(k not in trail,'Unproductive reference cycle: '+k);bounded_alias(d,trail|{k})
        else:
            for op in ('oneOf','anyOf','allOf'):
                for x in s.get(op,[]):bounded_alias(x,trail)
    bounded_alias(root,set())
    for k in seen:bounded_alias(defs[k],{k})
    return {k:defs[k] for k in sorted(seen)}

def binding(schema,defs):
    used=check_schema(schema,defs);return {'schema':copy.deepcopy(schema),'definitions':copy.deepcopy(used)}

def validate_value(b,v):
    b=binding(b['schema'],b.get('definitions',{}));valid_data(v)
    # Browser and legacy transaction runtime use exact safe JSON numbers; never round.
    data_budget=[10000]
    def data_check(x,depth=0):
        data_budget[0]-=1;need(depth<=24 and data_budget[0]>=0,'Data exceeds recursive form limits')
        if 'int' in x:need(abs(x['int'])<=MAX_INT,'Integer outside exact browser JSON range')
        for key in ('fields','list'):
            for y in x.get(key,[]):data_check(y,depth+1)
        for y in x.get('map',[]):data_check(y['k'],depth+1);data_check(y['v'],depth+1)
    data_check(v);budget=[20000];defs=b['definitions']
    def canonical(x):return json.dumps(x,sort_keys=True,separators=(',',':')).lower()
    def check(s,x,depth=0):
        budget[0]-=1
        if budget[0]<0 or depth>MAX_DEPTH*2:raise ValueError('Value/schema expansion too complex')
        if '$ref' in s:return check(lookup(s['$ref'],defs)[0],x,depth+1)
        for op in ('anyOf','oneOf','allOf'):
            if op in s:
                hits=sum(check(y,x,depth+1) for y in s[op]);return hits>0 if op=='anyOf' else hits==1 if op=='oneOf' else hits==len(s[op])
        t=s.get('dataType');go=lambda y,z:check(y,z,depth+1)
        def length(n,lo,hi):return s.get(lo,0)<=n<=s.get(hi,MAX_INT)
        if t is None:return True
        if t=='integer':
            if set(x)!={'int'}:return False
            n=x['int'];return s.get('minimum',-MAX_INT)<=n<=s.get('maximum',MAX_INT) and ('exclusiveMinimum' not in s or n>s['exclusiveMinimum']) and ('exclusiveMaximum' not in s or n<s['exclusiveMaximum']) and n%s.get('multipleOf',1)==0
        if t=='bytes':return set(x)=={'bytes'} and length(len(x['bytes'])//2,'minLength','maxLength') and ('enum' not in s or x['bytes'].lower() in [v.lower() for v in s['enum']])
        if t=='constructor':return set(x)=={'constructor','fields'} and x['constructor']==s['index'] and len(x['fields'])==len(s['fields']) and all(go(y,z) for y,z in zip(s['fields'],x['fields']))
        if t=='list':
            if set(x)!={'list'}:return False
            xs=x['list'];it=s.get('items',{});return length(len(xs),'minItems','maxItems') and (not s.get('uniqueItems') or len(set(map(canonical,xs)))==len(xs)) and (len(it)==len(xs) and all(go(y,z) for y,z in zip(it,xs)) if isinstance(it,list) else all(go(it,z) for z in xs))
        if t=='map':
            if set(x)!={'map'}:return False
            xs=x['map'];return length(len(xs),'minItems','maxItems') and all(go(s.get('keys',{}),z['k']) and go(s.get('values',{}),z['v']) for z in xs)
        return False
    need(check(b['schema'],v),'Data does not match selected schema (constructor, field order, bounds or alternative)');return v

# Deliberately conservative parser: explicit monomorphic ADTs and exact indices only.
def split_top(t,delimiter=None):
    out=[];start=0;stack=[];pairs={')':'(',']':'[','}':'{'}
    for i,c in enumerate(t):
        if c in '([{':stack.append(c)
        elif c in ')]}':
            if not stack or stack.pop()!=pairs[c]:raise ValueError('Unbalanced Haskell type')
        elif not stack and (c==delimiter if delimiter is not None else c.isspace()):
            if t[start:i].strip():out.append(t[start:i].strip())
            start=i+1
    if stack:raise ValueError('Unbalanced Haskell type')
    if t[start:].strip():out.append(t[start:].strip())
    return out

def type_schema(t,names):
    t=t.strip();t=re.sub(r'^!\s*','',t)
    if t=='()':return ctor('Unit',0,[])
    if t.startswith('(') and t.endswith(')') and len(split_top(t))==1:
        parts=split_top(t[1:-1],',')
        if len(parts)>1:raise ValueError('Tuple Haskell serialization requires explicit blueprint')
        return type_schema(t[1:-1],names)
    if t.startswith('[') and t.endswith(']') and len(split_top(t))==1:return {'dataType':'list','items':type_schema(t[1:-1],names)}
    args=split_top(t);head=args[0] if args else '';base=head.split('.')[-1]
    if len(args)==1 and head in names:return ref(head)
    if len(args)==1 and base in PRIMITIVES:return copy.deepcopy(PRIMITIVES[base])
    if len(args)==1 and base=='Bool':return {'anyOf':[ctor('False',0,[]),ctor('True',1,[])]}
    if len(args)==2 and base=='Maybe':return {'anyOf':[ctor('Nothing',1,[]),ctor('Just',0,[type_schema(args[1],names)])]}
    if len(args)==3 and base=='Either':return {'anyOf':[ctor('Left',0,[type_schema(args[1],names)]),ctor('Right',1,[type_schema(args[2],names)])]}
    if len(args)==1 and base=='BuiltinData':return {} # actual opaque Data
    raise ValueError('Unsupported or ambiguous Haskell type: '+t)

def inventory(s,target):
    ts=[x for x in s.catalog()['targets'] if x['name']==target];need(len(ts)==1,'Choose registered target');paths=set(ts[0]['files'])
    if target in ('project-escrow','milestone','dispute'):paths.update(x for x in s.catalog()['files'] if x.startswith('src/targets/split-common/'))
    paths={p for p in paths if p.startswith('src/') and p.endswith('.hs')};decls={};errors={};locations={}
    for path in sorted(paths):
        txt=re.sub(r'\{-[\s\S]*?-\}|--[^\n]*','',s.source(path)['text'])
        for m in re.finditer(r"\bmakeIsData(?:Schema)?Indexed\s+''([A-Z]\w*)\s*\[(.*?)\]",txt,re.S):
            name=m[1]
            if name in decls or name in errors:errors[name]='Ambiguous duplicate type declaration';decls.pop(name,None);continue
            pairs=re.findall(r"\(\s*'([A-Z]\w*)\s*,\s*(\d+)\s*\)",m[2]);remain=re.sub(r"\(\s*'([A-Z]\w*)\s*,\s*(\d+)\s*\)",'',m[2])
            # Only a simple monomorphic declaration (no GADT, alias, custom instance or type parameters).
            dm=re.search(r'^(?:data|newtype)\s+'+re.escape(name)+r'\s*=\s*(.*?)(?=\n\S|\Z)',txt,re.M|re.S)
            if not dm or not pairs or remain.replace(',','').strip() or len(set(a for a,b in pairs))!=len(pairs) or len(set(int(b) for a,b in pairs))!=len(pairs):errors[name]='No unambiguous explicit declaration/index table';continue
            raw=re.split(r'\bderiving\b',dm[1],maxsplit=1)[0].strip();rows=[]
            try:
                for c in split_top(raw,'|'):
                    cm=re.fullmatch(r'([A-Z]\w*)\s*(.*)',c,re.S)
                    if not cm:raise ValueError('Unsupported constructor declaration')
                    cn,rest=cm.groups();rest=rest.strip();fields=[]
                    if rest.startswith('{') and rest.endswith('}'):
                        for f in split_top(rest[1:-1],','):
                            fm=re.fullmatch(r'([a-zA-Z_]\w*)\s*::\s*(.+)',f,re.S)
                            if not fm:raise ValueError('Unsupported record field')
                            fields.append(fm.groups())
                    else:fields=[('argument '+str(j+1),t) for j,t in enumerate(split_top(rest))]
                    rows.append((cn,fields))
                if len(rows)!=len(pairs) or {a for a,_ in rows}!={a for a,_ in pairs}:raise ValueError('Constructor declaration/index table differ')
                decls[name]=(dict((a,int(b)) for a,b in pairs),rows);locations[name]=path
            except ValueError as e:errors[name]=str(e)
    defs={}
    for name,(indices,rows) in decls.items():
        try:
            cs=[]
            for c,fs in rows:cs.append(ctor(c,indices[c],[{'title':f,**type_schema(t,set(decls))} for f,t in fs]))
            defs[name]=cs[0] if len(cs)==1 else {'title':name,'anyOf':cs}
        except ValueError as e:errors[name]=str(e)
    types=[]
    for name in sorted(decls):
        if name in defs:
            try:check_schema(ref(name),defs)
            except Exception as e:errors[name]=str(e)
        types.append({'name':name,'path':locations[name],'supported':name not in errors,'problem':errors.get(name,'')})
    for name in sorted(set(errors)-set(decls)):types.append({'name':name,'supported':False,'problem':errors[name]})
    return {'target':target,'stamp':s.stamp(),'types':types,'definitions':defs,'artifacts':[a for a in s.artifacts() if a['target']==target and a['fresh']],'note':'Source-derived draft: explicit indices, monomorphic ADTs and selected library encodings; manually verify actual types, aliases and ToData instances. No compiler ABI inferred.'}

def inspect(doc):
    need(isinstance(doc,dict) and isinstance(doc.get('preamble'),dict),'Expected CIP-57 document with preamble');pre=doc['preamble'];need(isinstance(pre.get('title'),str) and pre['title'].strip(),'Blueprint title required')
    vs=doc.get('validators');need(isinstance(vs,list) and 1<=len(vs)<=64,'Expected 1–64 validators');defs=doc.get('definitions',{});need(isinstance(defs,dict) and len(defs)<=256,'Invalid definitions');rows=[]
    for i,v in enumerate(vs):
        need(isinstance(v,dict) and isinstance(v.get('title'),str),'Invalid validator title');args=[];problems=[]
        for kind in ('datum','redeemer','parameters'):
            if kind=='parameters':
                pp=v.get(kind,[]);need(isinstance(pp,list) and len(pp)<=32,'Invalid parameters array');seq=pp
            else:seq=[v[kind]] if kind in v else []
            for j,a in enumerate(seq):
                try:
                    need(isinstance(a,dict) and 'schema' in a,'Purpose-specific argument alternatives require manual selection');b=binding(a['schema'],defs);args.append({'kind':kind,'position':j,'title':a.get('title',kind),'binding':b,'purpose':a.get('purpose')})
                except Exception as e:problems.append(kind+' '+str(j)+': '+str(e))
        if 'redeemer' not in v:problems.append('Missing redeemer schema')
        rows.append({'index':i,'title':v['title'],'args':args,'problems':problems,'hasParameters':bool(v.get('parameters'))})
    return {'title':pre['title'],'plutusVersion':pre.get('plutusVersion'),'validators':rows}

def artifact_identity(s,artifact):
    p,a=s.artifact(artifact);need(a['stamp']==s.stamp(),'Export is stale; compile again');env=json.loads(p.read_text());code=env['cborHex'].lower();ver={'PlutusScriptV1':1,'PlutusScriptV2':2,'PlutusScriptV3':3,'PlutusScriptV4':4}.get(a['type']);need(ver is not None,'Unknown script language');h=hashlib.blake2b(bytes([ver])+bytes.fromhex(code),digest_size=28).hexdigest();need(h==a.get('scriptHash','').lower(),'Exported script hash does not match serialized code; cannot link blueprint');return a,code,h,ver

def source_doc(s,d):
    inv=inventory(s,d.get('target'));need(inv['stamp']==d.get('stamp'),'Source changed; reload types');defs=inv['definitions'];selected={t['name'] for t in inv['types'] if t['supported']};red=d.get('redeemer');dat=d.get('datum');need(isinstance(red,str) and red in selected and (dat is None or isinstance(dat,str) and dat in selected),'Select supported actual datum/redeemer types')
    r={'title':red,'schema':ref(red),'purpose':'spend' if dat else 'mint'};v={'title':inv['target']+'.draft','redeemer':r};used=binding(r['schema'],defs)['definitions']
    if dat:v['datum']={'title':dat,'schema':ref(dat),'purpose':'spend'};used.update(binding(ref(dat),defs)['definitions'])
    pre={'title':inv['target'],'version':'0.4.4','description':'SOURCE-DERIVED DRAFT; selected types and serialization must be verified against actual compiled validator. Not a compiler ABI.'}
    if d.get('artifact'):
        a,code,h,ver=artifact_identity(s,d['artifact']);need(a['target']==inv['target'] and a['role']==('validator' if dat else 'policy'),'Artifact target/role mismatch');pre['plutusVersion']='v'+str(ver);v.update(compiledCode=code,hash=h)
    return {'preamble':pre,'validators':[v],'definitions':used}

def make_forms(s,d):
    import builder
    if d.get('source') is not None:doc=source_doc(s,d['source']);need(d['source'].get('artifact')==d.get('artifact'),'Source artifact mismatch');origin='Source-derived draft'
    else:doc=d.get('blueprint');origin='Imported blueprint'
    meta=inspect(doc);i=d.get('validator');need(type(i) is int and 0<=i<len(meta['validators']),'Choose validator');row=meta['validators'][i];v=doc['validators'][i];a,code,h,ver=artifact_identity(s,d.get('artifact'))
    need(not row['problems'] and not row['hasParameters'],'Resolve schema problems and apply parameters in the compiler first');need(doc['preamble'].get('plutusVersion')=='v'+str(ver) and isinstance(v.get('compiledCode'),str) and v['compiledCode'].lower()==code and isinstance(v.get('hash'),str) and v['hash'].lower()==h,'Blueprint code, script hash or language differs from fresh export')
    need(a['role'] in ('validator','policy'),'Unsupported script role');args={x['kind']:x for x in row['args']};need('redeemer' in args and ('datum' in args)==(a['role']=='validator'),'Datum/redeemer and artifact role mismatch')
    def action(k,kind):
        x=args[k];need(x.get('purpose') in (None,'spend' if a['role']=='validator' else 'mint'),'Unsupported argument purpose for this artifact');return {'id':kind,'kind':kind,'label':'Initialize datum' if kind=='lock' else 'Select redeemer and '+kind,'manualData':True,'controls':[],'schemaBinding':{**x['binding'],'artifactSha':a['sha'],'origin':origin}}
    actions=([action('datum','lock')] if a['role']=='validator' else [])+[action('redeemer','spend' if a['role']=='validator' else 'mint')]
    return builder.save(s,{'draft':{'title':(a['target']+' schema dApp')[:100],'description':origin+'; verify ABI, constructor encodings and transaction rules before review. Schema does not infer payouts or state transitions.','artifact':a['ref'],'network':s.args.network,'layout':'two-column','reviewed':False,'actions':actions}})
