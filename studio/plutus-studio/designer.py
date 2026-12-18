"""Specification designer: trusted generators only, no eval or user-supplied Haskell execution.
Industry recommendations are data, not implementations. Generated contracts are testnet research.
"""
import copy, hashlib, io, json, re, uuid, zipfile
from pathlib import Path

TYPES={'Integer':'int','POSIXTime':'int','PubKeyHash':'pkh','CurrencySymbol':'bytes','TokenName':'bytes','BuiltinByteString':'bytes','Bool':'bool'}
RULES={'signedBy':'Required datum/parameter signer','before':'Validity range ends at/before deadline','after':'Validity range begins at/after deadline','minInt':'Integer at least minimum','payInputTo':'Pay entire consumed script value to key'}
BLOCKS={'query':'Query selected public state','funding':'Select wallet funding','script':'Select one script input','datum':'Encode initial datum','redeemer':'Encode action redeemer','payout':'Specify payments','continuing':'Specify continuing state','signer':'Select required signers','validity':'Set validity slots','collateral':'Select separate collateral','balance':'Balance and evaluate','review':'Review unsigned transaction'}
CAT=json.loads(Path(__file__).with_name('catalog.json').read_text())
IND={x['id']:x for x in CAT['industries']}
NAME=re.compile(r'[a-z][a-z0-9-]{0,39}\Z')
FIELD=re.compile(r'[A-Za-z][A-Za-z0-9_]{0,47}\Z')
CTOR=re.compile(r'[A-Z][A-Za-z0-9_]{0,47}\Z')
ID=re.compile(r'[a-f0-9]{32}\Z')

def configure(helpers):
    global need,safe,atomic,enc,sha,read_json,read_text
    need,safe,atomic,enc,sha,read_json,read_text=helpers

def text(v,n=160):
    need(isinstance(v,str) and len(v)<=n and '\x00' not in v,'Invalid specification text')
    return v

def num(v):
    need(type(v) is int and 0<=v<=65535,'Constructor index must be 0–65535')
    return v

def field(f,parameter=False):
    need(isinstance(f,dict),'Invalid field')
    fid=f.get('id'); typ=f.get('type'); need(isinstance(fid,str) and FIELD.fullmatch(fid),'Use a field identifier'); need(typ in TYPES,'Unsupported field type')
    r={'id':fid,'type':typ,'label':text(f.get('label',fid))}
    if parameter:
        v=text(f.get('value',''),512)
        if typ in ('Integer','POSIXTime'): need(re.fullmatch(r'-?\d{1,18}',v) and (typ!='POSIXTime' or int(v)>=0),'Enter a fixed numeric parameter');v=str(int(v))
        elif typ=='Bool':need(v in ('true','false'),'Use true or false')
        else:
            need(re.fullmatch(r'(?:[a-fA-F0-9]{2}){0,128}',v),'Use fixed hexadecimal public bytes')
            need(typ!='PubKeyHash' or len(v)==56,'Payment key hash must be 28 bytes')
            need(typ!='CurrencySymbol' or len(v) in (0,56),'Policy ID must be 28 bytes (or empty for ADA)')
            need(typ!='TokenName' or len(v)<=64,'Token name must be at most 32 bytes');v=v.lower()
        r['value']=v
    return r

def fieldlist(rows,parameter=False):
    need(isinstance(rows,list) and len(rows)<=32,'Maximum 32 fields per group');out=[field(x,parameter) for x in rows];need(len({x['id'] for x in out})==len(out),'Duplicate field identifier');return out

def make_draft(industry,name=None):
    need(industry in IND,'Unknown industry');i=IND[industry]
    name=name or re.sub(r'[^a-z0-9-]','-',i['id'].lower())[:40].strip('-')
    labels={c['id']:c['label'] for c in i['constraints']}
    return {'name':name,'title':i['label'],'industry':industry,'datumIndex':0,'datumFields':i['datumFields'],'parameters':[], 'actions':[{'name':a['id'],'label':a['label'],'index':j,'fields':a.get('redeemerFields',[]),'enabled':False,'rules':[{'kind':'legacy','id':k,'label':labels[k]} for k in i['defaultActionConstraints'].get(a['id'],[])], 'blocks':default_blocks()} for j,a in enumerate(i['actions'])]}

def default_blocks():return ['query','funding','script','redeemer','payout','signer','validity','collateral','balance','review']

def normalize(d):
    need(isinstance(d,dict),'Expected contract specification'); name=d.get('name');need(isinstance(name,str) and NAME.fullmatch(name),'Use lowercase project name, letters/digits/hyphens (max 40)');title=text(d.get('title','')).strip();need(title,'Title required')
    ind=d.get('industry','');need(ind=='' or ind in IND,'Unknown industry');datum=fieldlist(d.get('datumFields',[]));params=fieldlist(d.get('parameters',[]),True)
    rows=d.get('actions');need(isinstance(rows,list) and 1<=len(rows)<=12,'Select 1–12 actions');out=[];names=set();indices=set()
    for a in rows:
        need(isinstance(a,dict),'Invalid action');an=a.get('name');i=num(a.get('index'));need(isinstance(an,str) and CTOR.fullmatch(an) and an not in ('DesignDatum','DesignAction','DesignParams','True','False','Just','Nothing','Left','Right','LT','EQ','GT') and an not in names and i not in indices,'Unique, valid Haskell constructor and index required');names.add(an);indices.add(i)
        fs=fieldlist(a.get('fields',[]));scope={**{'datum.'+x['id']:x['type'] for x in datum},**{'parameter.'+x['id']:x['type'] for x in params},**{'redeemer.'+x['id']:x['type'] for x in fs}}
        rules=a.get('rules',[]);need(isinstance(rules,list) and len(rules)<=40,'Too many constraints');rr=[]
        for r in rules:
            need(isinstance(r,dict),'Invalid rule');k=r.get('kind')
            if k=='legacy':rr.append({'kind':k,'id':text(r.get('id',''),80),'label':text(r.get('label',''),240)});continue
            need(k in RULES,'Unknown constraint kind');f=r.get('field');need(isinstance(f,str) and f in scope,'Rule field is missing or disabled: '+str(f))
            if k in ('signedBy','payInputTo'):need(scope[f]=='PubKeyHash' and not f.startswith('redeemer.'),'Signer/recipient must be an authenticated datum or fixed parameter PubKeyHash')
            elif k in ('before','after'):need(scope[f]=='POSIXTime' and not f.startswith('redeemer.'),'Deadline must be datum/parameter POSIXTime')
            else:need(scope[f]=='Integer','Integer rule requires Integer')
            nr={'kind':k,'field':f}
            if k=='minInt':
                v=text(r.get('minimum','0'),20);need(re.fullmatch(r'-?\d{1,18}',v),'Invalid minimum');nr['minimum']=str(int(v))
            rr.append(nr)
        blocks=a.get('blocks',default_blocks());need(isinstance(blocks,list) and len(blocks)<=len(BLOCKS) and all(isinstance(x,str) and x in BLOCKS for x in blocks) and len(set(blocks))==len(blocks),'Invalid or duplicate transaction block')
        out.append({'name':an,'index':i,'label':text(a.get('label',an)),'fields':fs,'rules':rr,'enabled':a.get('enabled') is True,'blocks':blocks})
    return {'schema':1,'name':name,'title':title,'industry':ind,'datumIndex':num(d.get('datumIndex',0)),'datumFields':datum,'parameters':params,'actions':out}

def action_status(a):
    reasons=[];rr=a['rules'];pay=[r['field'] for r in rr if r['kind']=='payInputTo'];signed={r['field'] for r in rr if r['kind']=='signedBy'}
    if not a['enabled']:reasons.append('Terminal-spend implementation not enabled')
    if any(r['kind']=='legacy' for r in rr):reasons.append('Unimplemented catalog constraint(s)')
    if len(pay)!=1 or (pay and pay[0] not in signed):reasons.append('Exactly one full-input payout and matching required signer are mandatory')
    if 'continuing' in a['blocks']:reasons.append('Continuing-state transitions require custom Haskell')
    return {'enabled':not reasons,'reasons':reasons}

def plans(d):
    out=[]
    required={'query','funding','script','redeemer','payout','signer','collateral','balance','review'}
    for a in d['actions']:
        status=action_status(a);missing=sorted(required-set(a['blocks']));problems=list(status['reasons'])
        if missing:problems.append('Missing required blocks: '+', '.join(missing))
        if any(r['kind'] in ('before','after') for r in a['rules']) and 'validity' not in a['blocks']:problems.append('Deadline rule requires validity slot conversion')
        if not a['blocks'] or a['blocks'][-2:]!=['balance','review']:problems.append('Finish with balance, then review')
        if 'datum' in a['blocks']:problems.append('Initial datum belongs to a lock/initialize action, not a terminal spend')
        for first,second in [('query','script'),('script','payout'),('query','signer')]:
            if first in a['blocks'] and second in a['blocks'] and a['blocks'].index(first)>a['blocks'].index(second):problems.append(first+' must precede '+second)
        out.append({'action':a['name'],'constructor':a['index'],'kind':'spend','blocks':[{'type':x,'label':BLOCKS[x]} for x in a['blocks']], 'requiredSigners':[r['field'] for r in a['rules'] if r['kind']=='signedBy'],'fullInputPayout':[r['field'] for r in a['rules'] if r['kind']=='payInputTo'],'validityRules':[r for r in a['rules'] if r['kind'] in ('before','after')],'redeemerFields':a['fields'],'status':'manual-review' if not problems else 'blocked','problems':problems,'automaticExecution':False})
    return {'schema':'coxy-transaction-plan/1','contract':d['name'],'network':'testnet','note':'Structured intent; supported terminal plans can resolve a selected live inline-datum UTxO. Custom settlement and validity slot conversion still require review. No arbitrary expression evaluation.','initialization':{'kind':'lock','blocks':['funding','datum','payout','balance','review'],'datumConstructor':d['datumIndex'],'datumFields':d['datumFields'],'status':'manual-review','note':'Do not fund unless all spending actions, tests and current artifact checks pass.'},'actions':out}

def schema(f):
    t=f['type'];v={'title':f['id']}
    if t in ('Integer','POSIXTime'):v['dataType']='integer'
    elif t=='Bool':v['anyOf']=[{'title':'False','dataType':'constructor','index':0,'fields':[]},{'title':'True','dataType':'constructor','index':1,'fields':[]}]
    else:v['dataType']='bytes'
    if t=='PubKeyHash':v.update(minLength=28,maxLength=28)
    elif t=='TokenName':v['maxLength']=32
    return v

def ctor(title,index,fields):return {'title':title,'dataType':'constructor','index':index,'fields':[schema(f) for f in fields]}

def blueprint(d):
    # Draft blueprint generated from our explicit constructor declarations, not compiler ABI.
    return {'preamble':{'title':d['title'],'description':'DRAFT source-derived schema; verify generated codec tests before use. Parameters are fixed at compilation.','version':'0.4.4','plutusVersion':'v2'},'validators':[{'title':d['name']+'.validator','datum':{'title':'DesignDatum','purpose':'spend','schema':ctor('DesignDatum',d['datumIndex'],d['datumFields'])},'redeemer':{'title':'DesignAction','purpose':'spend','schema':{'anyOf':[ctor(a['name'],a['index'],a['fields']) for a in d['actions']]}}}]}

def hs_type(t):return t if t in ('Integer','Bool') else 'L.'+t

def hs_lit(f,v=None):
    t=f['type'];v=v if v is not None else ('1000' if t=='POSIXTime' else '100' if t=='Integer' else 'true' if t=='Bool' else '11'*28 if t in ('PubKeyHash','CurrencySymbol') else '544f4b')
    if t=='Integer':return '('+str(int(v))+')'
    if t=='POSIXTime':return '(L.POSIXTime '+str(int(v))+')'
    if t=='Bool':return 'True' if v=='true' else 'False'
    x='(L.toBuiltin (BS.pack '+str(list(bytes.fromhex(v)))+'))'
    return x if t=='BuiltinByteString' else '(L.'+t+' '+x+')'

def expected(f):
    t=f['type']
    if t in ('Integer','POSIXTime'):return 'L.I '+('1000' if t=='POSIXTime' else '100')
    if t=='Bool':return 'L.Constr 1 []'
    return 'L.B (BS.pack '+str([17]*28 if t in ('PubKeyHash','CurrencySymbol') else [84,79,75])+')'

def rec(name,fields,prefix):
    return 'data '+name+' = '+name+(' { '+', '.join(prefix+f['id']+' :: '+hs_type(f['type']) for f in fields)+' }' if fields else '')

def generate(d):
    d=normalize(d);name=d['name'];mod='Design'+''.join(x.capitalize() for x in name.split('-'));params=d['parameters'];hasp=bool(params);active=any(action_status(a)['enabled'] for a in d['actions']);has_time=any(action_status(a)['enabled'] and any(r['kind'] in ('before','after') for r in a['rules']) for a in d['actions']);
    src=['{-# LANGUAGE NoImplicitPrelude #-}','{-# LANGUAGE TemplateHaskell #-}','{-# OPTIONS_GHC -fplugin=Plinth.Plugin #-}','{-# OPTIONS_GHC -fplugin-opt=Plinth.Plugin:target-version=1.0.0 #-}','-- Research scaffold: only explicitly enabled, supported terminal branches can accept.','module '+mod+' where','import qualified PlutusLedgerApi.V2 as L','import qualified PlutusTx as T','import PlutusTx.Prelude']
    if active:src+=['import qualified PlutusLedgerApi.V2.Contexts as C','import qualified PlutusLedgerApi.V1.Value as V','import qualified PlutusTx.List as List']
    if has_time:src+=['import qualified PlutusLedgerApi.V1.Interval as I']
    if hasp:
        src+=['import PlutusCore.Version (plcVersion100)']
        if any(TYPES[f['type']] in ('pkh','bytes') for f in params):src+=['import qualified Data.ByteString as BS']
        src+=[rec('DesignParams',params,'p_'),"T.makeLift ''DesignParams",'fixedParams :: DesignParams','fixedParams = DesignParams '+' '.join(hs_lit(f,f['value']) for f in params)]
    src += [rec('DesignDatum',d['datumFields'],'d_'),f"T.makeIsDataIndexed ''DesignDatum [('DesignDatum, {d['datumIndex']})]",'data DesignAction = '+'\n  | '.join(a['name']+(' '+' '.join(hs_type(f['type']) for f in a['fields']) if a['fields'] else '') for a in d['actions']),"T.makeIsDataIndexed ''DesignAction ["+', '.join("('"+a['name']+', '+str(a['index'])+')' for a in d['actions'])+']']
    if active:
        src += ['{-# INLINABLE isScriptInput #-}','isScriptInput :: L.TxInInfo -> Bool','isScriptInput i = case L.addressCredential (L.txOutAddress (L.txInInfoResolved i)) of','  L.ScriptCredential _ -> True','  _ -> False','{-# INLINABLE terminal #-}','terminal :: L.PubKeyHash -> L.ScriptContext -> Bool','terminal recipient ctx = case C.findOwnInput ctx of','  Nothing -> traceIfFalse "missing own input" False','  Just i ->','    let info = L.scriptContextTxInfo ctx','        own = L.txInInfoResolved i','    in traceIfFalse "script input" (isScriptInput i) &&','       traceIfFalse "one script input" (case List.filter isScriptInput (L.txInfoInputs info) of [_] -> True; _ -> False) &&','       traceIfFalse "no continuing output" (case C.getContinuingOutputs ctx of [] -> True; _ -> False) &&','       traceIfFalse "no mint" (L.txInfoMint info == mempty) &&','       traceIfFalse "full input payout" (V.geq (C.valuePaidTo info recipient) (L.txOutValue own))']
    # Use wildcard arguments when the generator has no enabled rule referring to them.
    ars=[a for a in d['actions'] if action_status(a)['enabled']];refs={r['field'] for a in ars for r in a['rules'] if 'field' in r}
    src+=['{-# INLINABLE validate #-}','validate :: '+('DesignParams -> ' if hasp else '')+'DesignDatum -> DesignAction -> L.ScriptContext -> Bool','validate '+(('params' if any(f.startswith('parameter.') for f in refs) else '_')+' ' if hasp else '')+('dat' if any(f.startswith('datum.') for f in refs) else '_')+' action '+('ctx' if active else '_')+' = case action of']
    def expr(f):
        p,n=f.split('.');return '(d_'+n+' dat)' if p=='datum' else '(p_'+n+' params)' if p=='parameter' else 'r_'+n
    for a in d['actions']:
        ok=action_status(a)['enabled'];used={r.get('field') for r in a['rules']} if ok else set();pat=a['name']+''.join(' '+('r_'+f['id'] if 'redeemer.'+f['id'] in used else '_') for f in a['fields'])
        if not ok:src+=['  '+pat+' -> traceIfFalse "design action blocked" False'];continue
        checks=[]
        for r in a['rules']:
            k=r['kind'];x=expr(r['field'])
            if k=='signedBy':e='C.txSignedBy (L.scriptContextTxInfo ctx) '+x
            elif k=='payInputTo':e='terminal '+x+' ctx'
            elif k in ('before','after'):e='I.contains (I.'+('to' if k=='before' else 'from')+' '+x+') (L.txInfoValidRange (L.scriptContextTxInfo ctx))'
            else:e=x+' >= ('+r['minimum']+')'
            checks.append('traceIfFalse "'+k+'" ('+e+')')
        src+=['  '+pat+' ->','    '+' &&\n    '.join(checks)]
    src+=['{-# INLINABLE untyped #-}','untyped :: '+('DesignParams -> ' if hasp else '')+'L.BuiltinData -> L.BuiltinData -> L.BuiltinData -> BuiltinUnit','untyped '+('params ' if hasp else '')+'d r c = check (validate '+('params ' if hasp else '')+'(L.unsafeFromBuiltinData d) (L.unsafeFromBuiltinData r) (L.unsafeFromBuiltinData c))','validator :: L.SerialisedScript','validator = L.serialiseCompiledCode '+('($$(T.compile [||untyped||]) `T.unsafeApplyCode` T.liftCode plcVersion100 fixedParams)' if hasp else '$$(T.compile [||untyped||])')]
    # Independent serialization fixtures and real synthetic transaction contexts.
    df=d['datumFields']
    test=['module Main where','import Test.Tasty (defaultMain, testGroup)','import Test.Tasty.HUnit (testCase, (@?=))','import qualified PlutusLedgerApi.V2 as L','import qualified PlutusLedgerApi.V1.Value as V','import qualified PlutusLedgerApi.V1.Interval as I','import qualified PlutusTx as T','import qualified PlutusTx.AssocMap as M','import qualified Data.ByteString as BS','import '+mod]
    test+=['sampleDatum :: DesignDatum','sampleDatum = DesignDatum' + ''.join(' '+hs_lit(f) for f in df),
      'sampleKey :: L.PubKeyHash','sampleKey = L.PubKeyHash (L.toBuiltin (BS.replicate 28 17))',
      'fixture :: L.PubKeyHash -> [L.PubKeyHash] -> L.POSIXTimeRange -> L.ScriptContext',
      'fixture recipient signers vr = L.ScriptContext info (L.Spending ref)',
      '  where',
      '    ref = L.TxOutRef (L.TxId (L.toBuiltin (BS.replicate 32 85))) 0',
      '    locked = V.singleton V.adaSymbol V.adaToken 10000000',
      '    addr = L.Address (L.ScriptCredential (L.ScriptHash (L.toBuiltin (BS.replicate 28 51)))) Nothing',
      '    scriptOut = L.TxOut addr locked (L.OutputDatum (L.Datum (T.toBuiltinData sampleDatum))) Nothing',
      '    payout = L.TxOut (L.Address (L.PubKeyCredential recipient) Nothing) locked L.NoOutputDatum Nothing',
      '    info = L.TxInfo { L.txInfoInputs = [L.TxInInfo ref scriptOut], L.txInfoReferenceInputs = [],',
      '      L.txInfoOutputs = [payout], L.txInfoFee = mempty, L.txInfoMint = mempty, L.txInfoDCert = [],',
      '      L.txInfoWdrl = M.empty, L.txInfoValidRange = vr, L.txInfoSignatories = signers,',
      '      L.txInfoRedeemers = M.empty, L.txInfoData = M.empty, L.txInfoId = L.TxId (L.toBuiltin (BS.replicate 32 102)) }',
      'modifyInfo :: (L.TxInfo -> L.TxInfo) -> L.ScriptContext -> L.ScriptContext',
      'modifyInfo f c = c { L.scriptContextTxInfo = f (L.scriptContextTxInfo c) }',
      'emptyCtx :: L.ScriptContext','emptyCtx = modifyInfo (\\i -> i { L.txInfoInputs = [] }) (fixture sampleKey [] (I.interval 1000 1000))',
      'main :: IO ()','main = defaultMain (testGroup "Generated codec and guard fixtures"',
      '  [ testCase "datum encoding" (T.toData sampleDatum @?= L.Constr '+str(d['datumIndex'])+' ['+', '.join(expected(f) for f in df)+'])',
      '  , testCase "datum roundtrip" (fmap T.toData (T.fromBuiltinData (T.toBuiltinData sampleDatum) :: Maybe DesignDatum) @?= Just (T.toData sampleDatum))']
    count=2;positive=[]
    for a in d['actions']:
        v='('+a['name']+''.join(' '+hs_lit(f) for f in a['fields'])+')';call='validate '+('fixedParams ' if hasp else '')+'sampleDatum '+v+' '
        test+=['  , testCase "'+a['name']+' encoding" (T.toData '+v+' @?= L.Constr '+str(a['index'])+' ['+', '.join(expected(f) for f in a['fields'])+'])','  , testCase "'+a['name']+' roundtrip" (fmap T.toData (T.fromBuiltinData (T.toBuiltinData '+v+') :: Maybe DesignAction) @?= Just (T.toData '+v+'))', '  , testCase "'+a['name']+' rejects missing own input" ('+call+'emptyCtx @?= False)'];count+=3
        if not action_status(a)['enabled']:
            test+=['  , testCase "'+a['name']+' rejects while disabled" ('+call+'(fixture sampleKey [sampleKey] (I.interval 1000 1000)) @?= False)'];count+=1;continue
        scope={**{'datum.'+f['id']:f for f in df},**{'parameter.'+f['id']:f for f in params},**{'redeemer.'+f['id']:f for f in a['fields']}}
        def fieldval(key):
            f=scope[key];return f.get('value', '1000' if f['type']=='POSIXTime' else '100')
        lo=max([0]+[int(fieldval(r['field'])) for r in a['rules'] if r['kind']=='after']);hi=min([10**18]+[int(fieldval(r['field'])) for r in a['rules'] if r['kind']=='before']);at=max(lo,min(1000,hi))
        if lo>hi or any(int(fieldval(r['field']))<int(r['minimum']) for r in a['rules'] if r['kind']=='minInt'):continue
        def lit(key):f=scope[key];return hs_lit(f,f.get('value'))
        recipient=lit(next(r['field'] for r in a['rules'] if r['kind']=='payInputTo'));signers='['+', '.join(lit(r['field']) for r in a['rules'] if r['kind']=='signedBy')+']';vr=f'(I.interval {at} {at})';ctx=f'(fixture {recipient} {signers} {vr})'
        test+=['  , testCase "'+a['name']+' accepts valid terminal fixture" ('+call+ctx+' @?= True)',
          '  , testCase "'+a['name']+' rejects unsigned" ('+call+f'(fixture {recipient} [] {vr}) @?= False)',
          '  , testCase "'+a['name']+' rejects missing payout" ('+call+'(modifyInfo (\\i -> i { L.txInfoOutputs = [] }) '+ctx+') @?= False)',
          '  , testCase "'+a['name']+' rejects second script input" ('+call+'(modifyInfo (\\i -> i { L.txInfoInputs = L.txInfoInputs i ++ L.txInfoInputs i }) '+ctx+') @?= False)'];count+=4;positive.append(a['name'])
    test+=['  ])']
    files={f'src/targets/{name}/{mod}.hs':'\n'.join(src)+'\n',f'app/{name}/Main.hs':f'module Main where\nimport Coxy.Lab (exportArtifacts)\nimport qualified {mod}\nmain :: IO ()\nmain = exportArtifacts [("{name}-validator", {mod}.validator)]\n',f'test/{name}/Main.hs':'\n'.join(test)+'\n'}
    return {'spec':d,'module':mod,'files':files,'blueprint':blueprint(d),'plans':plans(d),'actions':[{'name':a['name'],**action_status(a)} for a in d['actions']], 'testCount':count,'positiveFixtures':positive}

def list_specs(s):
    p=safe(s.state,'designer');p.mkdir(mode=0o700,exist_ok=True);out=[]
    for f in sorted(p.glob('*.json')):
        if not f.is_symlink() and ID.fullmatch(f.stem):
            try:r=load(s,f.stem);out.append({'id':r['id'],'title':r['spec']['title'],'name':r['spec']['name']})
            except (OSError,ValueError,KeyError):pass
    return {'projects':out}

def specpath(s,id):need(isinstance(id,str) and ID.fullmatch(id),'Invalid specification ID');return safe(s.state,'designer/'+id+'.json')
def load(s,id):
    p=specpath(s,id);need(p.is_file(),'Specification not found');r=read_json(p);return {**r,'revision':sha(enc(r))}
def save(s,d):
    with s.lock:
        s.idle();spec=normalize(d.get('spec'));id=d.get('id') or uuid.uuid4().hex;p=specpath(s,id)
        if p.exists():need(load(s,id)['revision']==d.get('revision'),'Specification revision conflict; reload')
        else:need(not d.get('revision'),'Specification not found')
        atomic(p,enc({'id':id,'spec':spec}));return load(s,id)

def register(s,d):
    with s.lock:
        s.idle();r=load(s,d.get('id'));need(r['revision']==d.get('revision'),'Save latest specification first');g=generate(r['spec']);name=g['spec']['name'];mod=g['module'];test=name+'-designer-tests'
        need(d.get('confirm')=='REGISTER TESTNET','Confirm research source registration');marker=safe(s.state,'designer-registered/'+name+'.json');need(not marker.exists(),'Designer target already registered');b=s.blocks();need(all(x not in b for x in ('library '+name,'executable compile-'+name,'test-suite '+test)),'Cabal target already registered; choose a new name')
        dirs=[safe(s.root,x+'/'+name) for x in ('src/targets','app','test')];need(not any(x.exists() for x in dirs),'Project directories already exist')
        targetfile=safe(s.root,'scripts/targets.txt');testfile=safe(s.root,'scripts/test-targets.txt');need(testfile.is_file(),'Missing test-targets.txt; repair existing CLI first')
        old={s.cabal:s.cabal.read_bytes(),targetfile:targetfile.read_bytes(),testfile:testfile.read_bytes()};backup=safe(s.state,'backups/'+uuid.uuid4().hex)
        for p,bb in old.items():atomic(safe(backup,p.name),bb)
        extra=f'\nlibrary {name}\n  import: onchain\n  hs-source-dirs: src/targets/{name}\n  exposed-modules: {mod}\n  build-depends: coxy-plutus-nix, bytestring\n\nexecutable compile-{name}\n  import: host\n  hs-source-dirs: app/{name}\n  main-is: Main.hs\n  build-depends: coxy-plutus-nix, coxy-plutus-nix:{name}, plutus-ledger-api\n\ntest-suite {test}\n  import: host\n  type: exitcode-stdio-1.0\n  hs-source-dirs: test/{name}\n  main-is: Main.hs\n  build-depends: coxy-plutus-nix:{name}, plutus-ledger-api, plutus-tx, bytestring, tasty, tasty-hunit\n'
        try:
            for p,v in g['files'].items():atomic(safe(s.root,p),v.encode())
            atomic(s.cabal,old[s.cabal].rstrip()+b'\n'+extra.encode());atomic(targetfile,old[targetfile].rstrip()+b'\n'+name.encode()+b'\n');atomic(testfile,old[testfile].rstrip()+b'\n'+test.encode()+b'\n');atomic(marker,enc({'spec':g['spec'],'test':test}))
        except Exception:
            import shutil
            if marker.is_file():marker.unlink()
            for p,v in old.items():atomic(p,v)
            for p in dirs:shutil.rmtree(p,ignore_errors=True)
            raise
        return {'name':name,'test':test,'files':list(g['files']),'backup':str(backup.relative_to(s.root)),'note':'Registered research source. Compile and run codec tests; disabled actions reject. Do not fund unreviewed scripts.'}

def export(s,id):
    g=generate(load(s,id)['spec']);buf=io.BytesIO()
    with zipfile.ZipFile(buf,'w',zipfile.ZIP_DEFLATED) as z:
        for p,v in g['files'].items():z.writestr(p,v)
        for p,v in [('contract-spec.json',g['spec']),('plutus.schema-draft.json',g['blueprint']),('transaction-plans.json',g['plans']),('action-status.json',g['actions'])]:z.writestr(p,enc(v))
        z.writestr('README.txt','TESTNET RESEARCH ONLY. Schema draft is not a compiler-verified ABI. Codec tests require GHC. Disabled actions reject; do not lock assets in disabled contracts. Transaction plans are manual construction specifications, not executable scripts. Register using the Designer workspace.\n')
    return buf.getvalue()

def to_builder(s,d):
    import builder
    r=load(s,d.get('id'));need(r['revision']==d.get('revision'),'Save latest specification first');g=generate(r['spec']);spec=g['spec'];ref=d.get('artifact');p,a=s.artifact(ref)
    need(a['target']==spec['name'] and a['role']=='validator' and a['stamp']==s.stamp(),'Choose a fresh export of this generated spending validator')
    for path,source in g['files'].items():need(safe(s.root,path).is_file() and safe(s.root,path).read_bytes()==source.encode(),'Generated source differs from this specification; use existing contract import instead')
    actions=[x for x in spec['actions'] if action_status(x)['enabled'] and next(y for y in g['plans']['actions'] if y['action']==x['name'])['status']=='manual-review'];need(len(actions)==len(spec['actions']),'Every selected action must be implemented and structurally complete before generating local runtime forms')
    def controls(fs,dest):return [{'id':'f'+str(i),'label':f['label'][:100],'type':TYPES[f['type']],'dest':dest,'slot':i,'help':f['type']+' — verify actual Haskell encoding'} for i,f in enumerate(fs)]
    aa=[{'id':'initialize','label':'Initialize (review first)','kind':'lock','datumIndex':spec['datumIndex'],'controls':controls(spec['datumFields'],'datum')}]+[{'id':'spend'+str(x['index']),'label':x['label'][:80],'kind':'spend','redeemerIndex':x['index'],'controls':controls(x['fields'],'redeemer')} for x in actions]
    # Keep builder limit, don't silently omit actions.
    need(len(aa)<=12,'Split this specification into smaller applications (max 12 actions including initialize)')
    return builder.save(s,{'draft':{'title':spec['title'][:100],'description':'Generated forms only. Review datum, payouts and transaction plan. No automatic settlement.','artifact':ref,'network':s.args.network,'layout':'two-column','reviewed':False,'actions':aa}})


def transaction_guard(s,target):
    if not isinstance(target,str) or not NAME.fullmatch(target):return None
    p=safe(s.state,'designer-registered/'+target+'.json')
    if not p.exists():return None
    r=read_json(p);g=generate(r['spec']);problem=[]
    if any(a['status']=='blocked' for a in g['plans']['actions']):problem.append('Selected designer actions or plans are blocked. Complete every selected action before funding or deploying.')
    for path,source in g['files'].items():
        f=safe(s.root,path)
        if not f.is_file() or f.read_bytes()!=source.encode():problem.append('Registered generated source or tests changed. Re-register a reviewed specification under a new target.');break
    if set(g['positiveFixtures']) != {a['name'] for a in g['spec']['actions']}:problem.append('Every selected action needs a satisfiable generated positive fixture; review sample values or choose a custom target.')
    stamp=s.stamp()
    latest=next((j for j in s.jobs() if j.get('op')=='test' and j.get('target') in (r['test'],'all')),None)
    if not latest or latest.get('status')!='pass' or latest.get('result',{}).get('stamp')!=stamp:problem.append('Latest relevant test run must pass for the current source revision.')
    return {'ok':not problem,'reasons':problem}

def imported(s,target):
    import builder
    need(isinstance(target,str) and any(t['name']==target for t in s.catalog()['targets']),'Choose a registered target')
    return {'target':target,'stamp':s.stamp(),'schemas':builder.source_hints(s,target),'artifacts':[a for a in s.artifacts() if a['target']==target and a['fresh']], 'note':'Read-only source hints. Select actual datum and redeemer constructors; nested or custom serialization requires manual detailed-schema JSON. No existing Haskell source is changed.'}

def import_forms(s,d):
    import builder
    with s.lock:
        s.idle();inv=imported(s,d.get('target'));need(d.get('stamp')==inv['stamp'],'Source changed; reload hints');ref=d.get('artifact');a=next((a for a in inv['artifacts'] if a['ref']==ref),None);need(a and a['role']=='validator','Choose a fresh spending validator')
        hints=inv['schemas'];di=d.get('datum');ri=d.get('redeemers');need(type(di) is int and 0<=di<len(hints) and isinstance(ri,list) and 1<=len(ri)<=11 and all(type(i) is int and 0<=i<len(hints) for i in ri) and len(set(ri))==len(ri),'Select one datum and 1–11 redeemer constructors')
        rs=[hints[i] for i in ri];need(len({r['type'] for r in rs})==1 and len({r['index'] for r in rs})==len(rs),'Choose unique constructors from one redeemer type')
        def act(h,kind,i):
            dest='datum' if kind=='lock' else 'redeemer';manual=any(f['type']=='json' for f in h['fields']);return {'id':i,'label':h['constructor'][:80],'kind':kind,dest+'Index':h['index'],'manualData':manual,'controls':[] if manual else [{'id':'f'+str(j),'label':f['label'][:100],'type':f['type'],'dest':dest,'slot':j,'help':f['haskellType'][:300]} for j,f in enumerate(h['fields'])]}
        aa=[act(hints[di],'lock','initialize')]+[act(h,'spend','spend'+str(j)) for j,h in enumerate(rs)]
        return builder.save(s,{'draft':{'title':inv['target']+' dApp','description':'Unreviewed imported source hints. Verify schema, role, payments and state transitions.','artifact':ref,'network':s.args.network,'layout':'two-column','reviewed':False,'actions':aa}})


def decode_primitive(f,v,validate):
    """Decode only the explicit primitive schema generated here; reject custom data."""
    validate(v);t=f['type']
    if t in ('Integer','POSIXTime'):
        need(set(v)=={'int'} and abs(v['int'])<=2**53-1,'Expected safe integer for '+f['id']);return v['int']
    if t=='Bool':
        need(set(v)=={'constructor','fields'} and v['constructor'] in (0,1) and not v['fields'],'Invalid Bool for '+f['id']);return bool(v['constructor'])
    need(set(v)=={'bytes'},'Expected bytes for '+f['id']);b=v['bytes'].lower()
    need(t!='PubKeyHash' or len(b)==56,'Invalid public key hash');need(t!='CurrencySymbol' or len(b) in (0,56),'Invalid currency symbol');need(t!='TokenName' or len(b)<=64,'Invalid token name');return b


def decode_record(fs,index,v,validate):
    validate(v);need(set(v)=={'constructor','fields'} and v['constructor']==index and len(v['fields'])==len(fs),'Datum/redeemer constructor or field count mismatch')
    return {f['id']:decode_primitive(f,x,validate) for f,x in zip(fs,v['fields'])}


def terminal_recipe(spec,action,datum,redeemer,output,validate,address_for,value_string):
    a=next((a for a in spec['actions'] if a['name']==action),None);need(a and action_status(a)['enabled'],'Choose a supported terminal action')
    dat=decode_record(spec['datumFields'],spec['datumIndex'],datum,validate);red=decode_record(a['fields'],a['index'],redeemer,validate)
    ps={f['id']:(int(f['value']) if f['type'] in ('Integer','POSIXTime') else f['value']=='true' if f['type']=='Bool' else f['value']) for f in spec['parameters']};scopes={'datum':dat,'parameter':ps,'redeemer':red}
    def get(f):p,n=f.split('.');return scopes[p][n]
    signers=list(dict.fromkeys(get(r['field']) for r in a['rules'] if r['kind']=='signedBy'))
    recipient=get(next(r['field'] for r in a['rules'] if r['kind']=='payInputTo'))
    for r in a['rules']:
        if r['kind']=='minInt':need(get(r['field'])>=int(r['minimum']),'Integer guard failed: '+r['field'])
    deadlines=[{'kind':r['kind'],'posixMilliseconds':get(r['field']),'field':r['field']} for r in a['rules'] if r['kind'] in ('before','after')]
    if deadlines:
        starts=[r['posixMilliseconds'] for r in deadlines if r['kind']=='after'];ends=[r['posixMilliseconds'] for r in deadlines if r['kind']=='before'];need(not starts or not ends or max(starts)<=min(ends),'Inconsistent time guards')
    v=output.get('value');need(isinstance(v,dict) and type(v.get('lovelace')) is int,'Unsupported node value format');assets={}
    for policy,names in v.items():
        if policy=='lovelace':continue
        need(isinstance(policy,str) and re.fullmatch('[a-fA-F0-9]{56}',policy) and isinstance(names,dict),'Unsupported native asset map')
        for token,n in names.items():
            need(isinstance(token,str) and re.fullmatch('(?:[a-fA-F0-9]{2}){0,32}',token) and type(n) is int and 0<n<=2**53-1,'Invalid native asset');key=policy.lower()+('.'+token.lower() if token else '');need(key not in assets,'Duplicate asset');assets[key]=n
    need(0<v['lovelace']<=2**53-1,'Unsupported lovelace quantity')
    payout={'address':address_for(recipient),'lovelace':v['lovelace'],'assets':assets};value_string(payout)
    return {'datum':datum,'redeemer':redeemer,'outputs':[payout],'signers':signers,'deadlineGuards':deadlines,'note':'Full consumed value paid to an enterprise testnet payment-key address. Fees must be funded separately. Set valid slots from the actual network time and evaluate; this is not a signed transaction.'}


def resolve_terminal(s,jid,d,utxo,addr,address_for,validate,value_string):
    script,a=s.artifact(d.get('artifact'));need(a['role']=='validator' and a['stamp']==s.stamp(),'Choose a fresh generated spending validator')
    p=safe(s.state,'designer-registered/'+a['target']+'.json');need(p.is_file(),'Terminal resolver only supports registered Designer contracts');record=read_json(p);r=load(s,d.get('id'));need(r['revision']==d.get('revision') and r['spec']==record['spec'],'Current saved specification does not match registered source; reload the registered design')
    gate=transaction_guard(s,a['target']);need(gate and gate['ok'],'; '.join(gate['reasons']) if gate else 'Unregistered design')
    if s.managed_preprod:need(s.node_status().get('ready'),'Preprod node is not ready')
    address=addr(s.cardano(jid,['address','build','--payment-script-file',script],net=True,cap=True,offline=True));ref=utxo(d.get('scriptInput'))
    file=safe(s.jobdir(jid),'selected-utxo.json');s.cardano(jid,['conway','query','utxo','--tx-in',ref,'--out-file',file],net=True);o=read_json(file).get(ref)
    need(isinstance(o,dict) and o.get('address')==address,'Selected UTxO is missing or is not at this script address');need(o.get('inlineDatum') is not None,'An inline datum is required')
    result=terminal_recipe(record['spec'],d.get('action'),o['inlineDatum'],d.get('redeemer'),o,validate,address_for,value_string)
    return {**result,'scriptInput':ref,'artifact':a['ref'],'scriptAddress':address,'message':'Resolved live input, exact payout and signer requirements. Review before constructing unsigned transaction.'}


def linked_blueprint(s,d):
    r=load(s,d.get('id'));need(r['revision']==d.get('revision'),'Save latest specification');g=generate(r['spec']);p,a=s.artifact(d.get('artifact'));need(a['target']==g['spec']['name'] and a['role']=='validator' and a['type']=='PlutusScriptV2' and a['stamp']==s.stamp(),'Fresh matching Plutus V2 export required')
    for path,source in g['files'].items():need(safe(s.root,path).is_file() and safe(s.root,path).read_bytes()==source.encode(),'Generated source does not match specification')
    env=read_json(p);code=env['cborHex'];actual=hashlib.blake2b(bytes([2])+bytes.fromhex(code),digest_size=28).hexdigest();need(actual==a['scriptHash'].lower(),'Script hash/CBOR mismatch; do not export linked schema')
    b=g['blueprint'];b['validators'][0].update(compiledCode=code,hash=actual);return b


def quick_claim():
    return {'name':'my-terminal-claim','title':'Time-locked full-value claim','industry':'','datumIndex':0,'datumFields':[{'id':'beneficiary','type':'PubKeyHash','label':'Beneficiary payment key hash'},{'id':'deadline','type':'POSIXTime','label':'Deadline (POSIX milliseconds)'}],'parameters':[],'actions':[{'name':'Claim','label':'Claim after deadline','index':0,'fields':[],'enabled':True,'rules':[{'kind':'signedBy','field':'datum.beneficiary'},{'kind':'payInputTo','field':'datum.beneficiary'},{'kind':'after','field':'datum.deadline'}],'blocks':default_blocks()}]}


def check_lock_datum(s,target,datum,validate):
    p=safe(s.state,'designer-registered/'+target+'.json')
    if not p.is_file():return
    sp=read_json(p)['spec'];dat=decode_record(sp['datumFields'],sp['datumIndex'],datum,validate)
    ps={f['id']:(int(f['value']) if f['type'] in ('Integer','POSIXTime') else f['value']) for f in sp['parameters']}
    def value(key):scope,n=key.split('.');return (dat if scope=='datum' else ps)[n]
    def possible(a):
        if not action_status(a)['enabled']:return False
        if any(r['kind']=='minInt' and not r['field'].startswith('redeemer.') and value(r['field'])<int(r['minimum']) for r in a['rules']):return False
        after=[value(r['field']) for r in a['rules'] if r['kind']=='after'];before=[value(r['field']) for r in a['rules'] if r['kind']=='before']
        return not after or not before or max(after)<=min(before)
    need(any(possible(a) for a in sp['actions']),'This datum makes every generated terminal action structurally unsatisfiable. Do not lock funds.')
