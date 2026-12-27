"""Paired, scripted editing sessions on repository programs."""
from measure import start, source, heap, undo, redo, sync_playwright
import json, hashlib, shutil, time, traceback, os
from pathlib import Path

bs='Backspace'
# Source file, cursor motion from the end, initial replacement, correction,
# and subsequent text for the slow changes.
gap=int(os.environ['GAP'])
cases={os.environ['CASE']:('',0,[],[],'')}
def program(name):
    import re
    n=int(re.search(r'\d+',name)[0])
    if name.startswith('chain'):
        from measure import program as small
        return small(n)
    lines=[]
    for i in range(n//2):
        prev=f'b{i-1}' if i else '0'
        terms=[f'(if a{i} > {k} then a{i} * {k+2} - {prev} else {prev} + {k})' for k in range(6)]
        lines += [f'let a{i} = 1 in', f'let b{i} = ' + ' + '.join(terms)+' in']
    return '\n'.join(lines+[f'b{n//2-1} + 5'])
def load_case(p,name):
    left=0
    data=program(name)
    p.mouse.click(320,426)  # Modular Editors has a left outline
    p.wait_for_timeout(200)
    p.keyboard.press('Control+a')
    p.wait_for_timeout(180)
    p.evaluate('text=>navigator.clipboard.writeText(text)',data)
    p.keyboard.press('Control+v')
    p.wait_for_timeout(6000)
    for _ in range(left):
        p.keyboard.press('ArrowLeft')
        p.wait_for_timeout(130)
    p.wait_for_timeout(550)
    s=source(p)
    print('OPEN',name,len(data),len(s),repr(s[-80:]),p.evaluate("__trace.filter(x=>x.name==='stat').slice(-2)"))
    assert len(s)>0.75*len(data) and 'Exception during' not in p.locator('body').inner_text()[:240]
    return s

def digest(s):
    return hashlib.sha256(s.encode()).hexdigest()

def cpu():
    # Cumulative CPU seconds summed over Chrome threads for each live PID.
    return {(x['type'],x['id']):x['cpuTime'] for x in browser_cdp.send('SystemInfo.getProcessInfo')['processInfo']}

def step(p,kind,keys):
    p.evaluate('__parts.length=0;__trace.length=0; __checks.length=0; __delays.length=0; __work.length=0')
    pre=cpu()
    for i,key in enumerate(keys):
        if i: p.wait_for_timeout(gap)
        p.keyboard.press(key)
    p.wait_for_function("""()=>__trace.some(x=>x.name==='refresh'&&x.frame&&x.t>=__trace.filter(y=>y.name==='key').at(-1).t)""",timeout=90000)
    # Leave a full debounce interval after completion to catch a stray refresh.
    ev=p.wait_for_function("""()=>{
        if(!__trace.every(x=>x.name==='key'||x.name==='fast'||x.frame))return false;
        if(performance.now()-__trace.at(-1).frame<300)return false;
        return __trace.slice();
    }""",timeout=90000).json_value()
    post=cpu()
    deltas={k:1000*(v-pre.get(k,0.0)) for k,v in post.items()}
    t=[x['t'] for x in ev if x['name']=='key']
    edits=[x for x in ev if x['name']=='edit']
    refresh=[x for x in ev if x['name']=='refresh']
    end=refresh[-1]
    stats=[x for x in ev[:ev.index(end)] if x['name']=='stat']
    assert len(stats)>=2,(kind,ev)
    assert len(t)==len(keys) and [x['args'][0] for x in edits]==[{undo:1,redo:2}.get(k,0) for k in keys],(kind,keys,ev)
    early=[r for r in refresh if r['t']<t[-1]]
    w=p.evaluate('__work.slice()')
    s=source(p)
    return dict(parts=p.evaluate('__parts.slice()'),cpu=sum(deltas.values()),renderer=sum(v for (k,_),v in deltas.items() if k=='renderer'),
                lost=len(pre.keys()-post.keys()),delays=p.evaluate('__delays.slice()'),
                early=len(early),repeat=len(refresh)-1-len(early),
                early_runs=sum(0 for x in early),
                early_checks=sum(ms for when,ms in w if when<t[-1]),kind=kind,keys=keys,sha=digest(s),tail=s[-60:],events=ev,
                hit=stats[-1]['args'][0],fast=any(x['name']=='fast' for x in ev),
                diag=end['args'][:4],checks=p.evaluate('__checks.slice()'),
                requests=sum(x['args'][4] for x in refresh),
                evaluated=sum(x['args'][5] for x in refresh),
                refreshes=len(refresh),paths=[x['args'][0] for x in stats],span=t[-1]-t[0],
                frames=[x['frame']-k for x,k in zip(edits,t)],
                settled=end['frame']-t[-1],elapsed=end['frame']-t[0])

def session(b,policy,name,trial):
    cap=0
    ctx,p=start(b,cap,'225')
    p.evaluate("""v=>{
       window.__ds=v==='DefStatics';
       window.__mode37=v==='Standing'?2:v==='Prefix'?1:0;
       window.__profile=true;
       window.__memo37=!['DefStatics','monolithic'].includes(v);
       window.__nested=['Nested','Combined','Prefix','Standing','TraceCombined'].includes(v);
       window.__prune=['Prune','Combined','Prefix','Standing','TraceCombined'].includes(v);
       window.__parts=[];
       window.__miss37=(lane,wrapper,binder,id,elapsed,probe,skip)=>__parts.push({lane,wrapper,binder,id,elapsed,probe,skip});
       window.__done=(t,isDS)=>{__mk(t);__stat(Number(isDS))};
    }""",policy)
    try:
        cdp=ctx.new_cdp_session(p)
        s=load_case(p,name)
        initial=p.evaluate('[__checks.slice(),__trace.filter(x=>x.name==="refresh").slice(-1)]')
        before=heap(cdp)
        assert s==program(name),(len(s),len(program(name)))
        rows=[]
        def run(kind,keys):
            r=step(p,kind,keys)
            rows.append(r)
            if trial==0: print("STEP",name,cap,kind,repr(r['tail'][-32:]),r['paths'],r['diag'],round(r['settled']))
            return r['sha']
        # Check the address and all untouched text after every action.
        def checked(kind,keys,expected):
            assert run(kind,keys)==digest(expected), (kind,source(p)[:55],source(p)[-55:])
            print('OK',policy,kind,rows[-1]['diag'],round(rows[-1]['elapsed']))
        checked('last',['2'],s+'2')
        checked('last',['3'],s+'23')
        checked('last undo',[undo],s+'2')
        checked('last redo',[redo],s+'23')
        checked('last',['4'],s+'234')
        suffix=s+'234'
        with open('tail.jsonl','a') as out:
            print(json.dumps(dict(name=name,trial=trial,policy=policy,chars=len(s),rows=rows,before=before,original=digest(s))),file=out)
        p.keyboard.press('Control+Home')
        p.wait_for_timeout(450)
        for _ in range(len('let a0 = 1')):p.keyboard.press('ArrowRight')
        p.wait_for_timeout(800)
        first=lambda k:suffix.replace('a0 = 1 in','a0 = '+k+' in',1)
        p.evaluate("globalThis.__cost37={}")
        cdp.send('Profiler.enable')
        cdp.send('Profiler.setSamplingInterval',{'interval':2000})
        cdp.send('Profiler.start')
        checked('first',['2'],first('12'))
        prof=cdp.send('Profiler.stop')['profile']
        Path(policy+'.cpuprofile').write_text(json.dumps(prof))
        r=rows[-1]
        print('COST',policy,p.evaluate("window.__cost37"))
        print('PROFILE',policy,sum(r['checks']),r['evaluated'],r['requests'],[(k,len(a),round(sum(e['elapsed'] for e in a),2)) for k in [1,2,3,4] for a in [[e for e in r['parts'] if e['lane']==k]]])
        for n in sorted(prof['nodes'],key=lambda n:-n.get('hitCount',0))[:12]:print('SELF',policy,n.get('hitCount',0),n['callFrame']['functionName'],n['callFrame']['lineNumber'])
        assert all(int(policy=='DefStatics') in r['paths'] for r in rows)
        p.wait_for_timeout(1050)
        assert 'Exception during' not in p.locator('body').inner_text()[:240]
        return dict(initial=initial,name=name,gap=gap,chars=len(s),cap=cap,policy=policy,trial=trial,original=digest(s),rows=rows,before=before,after=heap(cdp))
    except Exception:
        print('FAULT',name,policy,trial); traceback.print_exc()
        p.screenshot(path=f'probe-{name}.png')
        raise
    finally:
        ctx.close()

js=Path("site/hazel.js")
src=js.read_text()
marker="XD(a,b){var\nc=a===b?1:0;if(c)return c;try{var\ne=0===fv(a,b)?1:0;return e}"
assert src.count(marker)==1
wrapper="""XD(a,b){
var out=globalThis.__cost37;
if(!out || a===b)return compare37original(a,b);
var t=performance.now(),result=compare37original(a,b),dt=performance.now()-t;
var key=Array.isArray(a)?("fields"+(a.length-1)):"other";
var row=out[key]||(out[key]=[0,0,0]);row[0]++;row[1]+=dt;row[2]+=result;
return result}
function compare37original"""
js.chmod(0o644)
js.write_text(src.replace(marker,wrapper+marker[2:]))
Path("rows.jsonl").write_text("")
with sync_playwright() as pw:
    b=pw.chromium.launch(executable_path=shutil.which('google-chrome'),args=['--js-flags=--stack-size=4096','--disable-background-timer-throttling','--disable-renderer-backgrounding'])
    browser_cdp=b.new_browser_cdp_session()
    print('CPU sources',sorted({k for k,pid in cpu()}))
    failed=set()
    mismatches=[]
    policies=['DefStatics','Combined','Prefix','Standing']
    for trial in range(1):
        for idx,name in enumerate(cases):
            if name in failed or name!=os.environ.get('CASE',name): continue
            try:
                prev=None
                off=(trial+idx+[25,65,140,260].index(gap))%len(policies)
                for policy in policies[off:]+policies[:off]:
                    result=session(b,policy,name,trial)
                    with open('rows.jsonl','a') as out: print(json.dumps(result),file=out)
                    print('SUMMARY',name,trial,policy,round(sum(r['elapsed'] for r in result['rows'])),[r['hit'] for r in result['rows']])
                    check=(result['original'],[(r['sha'],r['diag']) for r in result['rows']])
                    if prev is not None and prev!=check: mismatches.append((name,trial,policy))
                    prev=check
            except Exception:
                traceback.print_exc()
                failed.add(name)
    b.close()
    assert not failed and not mismatches,(failed,mismatches)
