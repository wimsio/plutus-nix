"""Restricted developer console and read-only diagnostics from Studio job logs."""
import re
import server as m

ANSI = re.compile(r'\x1b\[[0-?]*[ -/]*[@-~]')
SUITE = re.compile(r'^\s*Test suite ([A-Za-z0-9_-]+):\s*(RUNNING|PASS|FAIL|SKIP|ERROR)(?:\b|\.)', re.I)
LOCATION = re.compile(r'^\s*((?:src|app|test|smoke)/[^:\n]+\.hs):(\d+)(?::(\d+)(?:-\d+)?)?:\s*(warning|error):\s*(.*)', re.I)
SPAN = re.compile(r'^\s*((?:src|app|test|smoke)/[^:\n]+\.hs):\((\d+),(\d+)\)-\(\d+,\d+\):\s*(warning|error):\s*(.*)', re.I)
TEST_LOCATION = re.compile(r'^\s*(test/[^:\n]+\.hs):(\d+):(\d+):\s*$')
GENERIC = re.compile(r'^\s*(?:fatal\s+)?(?:error|warning):|^\s*(?:\*\*\* Failed!|FAIL(?:\s|$)|.*:\s+FAIL(?:\s|$)|Failures:|[1-9][0-9]*\s+out of\s+[0-9]+\s+tests failed)', re.I)


def build_targets(s):
    return ['all'] + [
        'lib:' + (key.split()[1] if key != 'library' else 'coxy-plutus-nix') if key.startswith('library') else
        ('exe:' if key.startswith('executable ') else 'test:') + key.split()[1]
        for key in s.blocks() if key == 'library' or key.startswith(('library ', 'executable ', 'test-suite '))
    ]


def parse_command(s, text):
    # Strict tokens only. Do not accept shell syntax, paths, arbitrary flags, or unregistered targets.
    m.need(isinstance(text,str) and 0 < len(text) <= 300 and re.fullmatch(r'[a-zA-Z0-9:_=. -]+',text), 'Use a supported compiler command; shell syntax, paths and arbitrary arguments are not allowed')
    tokens = text.split()
    m.need(tokens, 'Enter a command')
    if tokens == ['doctor']:
        return {'op':'doctor','target':'all','jobs':2,'command':'doctor'}
    if tokens in (['cabal','update'], ['cabal','check']):
        return {'op':tokens[1],'target':'all','jobs':2,'command':' '.join(tokens)}
    m.need(len(tokens)>=2 and tokens[0] in ('cabal','export'), 'Supported: doctor, cabal update/check/build/test, export TARGET')
    if tokens[0]=='export':
        m.need(len(tokens)>=2 and tokens[1] in [x['name'] for x in s.catalog()['targets']], 'Choose a registered contract exporter')
        op,target,rest='compile',tokens[1],tokens[2:]
    else:
        op=tokens[1];m.need(op in ('build','test'), 'Unsupported Cabal command')
        rest=tokens[2:];target='all'
        if rest and not rest[0].startswith('-'):target,rest=rest[0],rest[1:]
        if op=='test':
            target=target.removeprefix('test:');m.need(target=='all' or target in [x['name'] for x in s.catalog()['tests']], 'Choose a registered test suite')
        else:m.need(target in build_targets(s), 'Choose all or a registered lib:, exe: or test: target')
    jobs=2; seen=False;i=0;direct=False
    while i<len(rest):
        t=rest[i];i+=1
        if t=='-j' and i<len(rest):t='-j'+rest[i];i+=1
        if re.fullmatch(r'-j[0-9]{1,2}',t):
            m.need(not seen,'Specify parallel jobs only once');jobs=m.integer(int(t[2:]),1,16);seen=True
        elif op=='test' and t=='--test-show-details=direct' and not direct:direct=True
        else:raise m.Problem('Unsupported option: '+t)
    canonical=('export '+target if op=='compile' else 'cabal '+op+' '+target)+(' --test-show-details=direct' if op=='test' else '')+' -j'+str(jobs)
    return {'op':op,'target':target,'jobs':jobs,'command':canonical}


def report(s,jid):
    j=s.record(jid);p=m.safe(s.jobdir(jid),'output.log');m.need(p.is_file(),'No log was recorded for this operation')
    # The compiler log is bounded by the existing server. No filesystem traversal or Cabal cache access.
    with p.open('rb') as f:raw=f.read(m.MAX_LOG)
    text=ANSI.sub('',raw.decode('utf-8',errors='replace')).replace('\r\n','\n').replace('\r','\n')
    tests=[x['name'] for x in s.catalog()['tests']];files=set(s.catalog()['files']);states={};issues=[];suite=None;active=set();current=None
    for lineno,line in enumerate(text.splitlines(),1):
        if line.startswith('Setup step: '):
            active.clear();suite=None
        a=SUITE.match(line)
        if a and a[1] in tests:
            name=a[1];status={'RUNNING':'running','PASS':'pass','FAIL':'fail','SKIP':'skipped','ERROR':'fail'}[a[2].upper()]
            states[name]={'name':name,'status':status,'line':lineno}
            if status=='running':active.add(name)
            else:active.discard(name)
            suite=next(iter(active)) if len(active)==1 else None
        # Cabal's final summary also names failed suites after a failed assertion or crash.
        f=re.match(r'^\s*Test suite ([\w-]+) failed\.?\s*$',line,re.I)
        if f and f[1] in tests:states[f[1]]={'name':f[1],'status':'fail','line':lineno}
        f=re.match(r'^\s*Failed to test (?:test:)?([\w-]+)(?:\s|\.|$)',line,re.I)
        if f and f[1] in tests:states[f[1]]={'name':f[1],'status':'fail','line':lineno}
        loc=LOCATION.match(line) or SPAN.match(line)
        testloc=TEST_LOCATION.match(line) if j.get('op') in ('test','node-setup-all') else None
        if loc or testloc or GENERIC.search(line):
            if len(issues)>=250:current=None;continue
            if loc:
                path=loc[1];severity=loc[4].lower();title=line.strip();source={'path':path,'line':int(loc[2]),'column':int(loc[3] or 1)} if path in files else None
            elif testloc:
                path=testloc[1];severity='error';title=line.strip();source={'path':path,'line':int(testloc[2]),'column':int(testloc[3])} if path in files else None
            else:
                severity='warning' if re.match(r'^\s*warning:',line,re.I) else 'error';title=line.strip();source=None
            current={'severity':severity,'title':title[:600],'detail':line[:1000],'logLine':lineno,'suite':suite,'source':source};issues.append(current)
        elif current and line.strip() and len(current['detail'])<5000 and not a and not re.match(r'^\s*(?:Configuring|Preprocessing|Building|Running|Linking|Setup step:|\$ )',line):
            # Keep compiler diagnostic continuations, assertion expected/actual, and QuickCheck counterexamples.
            if line[:1].isspace() or re.search(r'expected|actual|but got|counterexample|seed|reproduce|falsifiable',line,re.I):current['detail']+=( '\n'+line)[:5000-len(current['detail'])]
            else:current=None
        else:current=None
    is_test=j.get('op') in ('test','node-setup-all') or bool(states)
    selected=j.get('target','all'); suites=[]
    if is_test:
        for name in tests:
            if j.get('op')=='test' and selected not in ('','all',name):continue
            item=states.get(name,{'name':name,'status':'not-reported','line':None}).copy()
            if item['status']=='running' and j.get('status')!='running':item['status']='not-reported'
            suites.append(item)
    # A failed command may have no recognizable Cabal suite line. Do not guess a failed assertion.
    return {'job':j,'suites':suites,'issues':issues,'failedSuites':[x['name'] for x in suites if x['status']=='fail'],'logBytes':len(raw),'possiblyTruncated':p.stat().st_size>=m.MAX_LOG,'issueLimit':len(issues)>=250,'testRun':is_test,'noSuiteResults':is_test and not states}
