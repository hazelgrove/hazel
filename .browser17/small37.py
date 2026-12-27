"""Paired, scripted editing sessions on repository programs."""
from measure import start, source, heap, undo, redo, sync_playwright
import json, hashlib, shutil, time, traceback, os
from pathlib import Path

bs='Backspace'
# Source file, cursor motion from the end, initial replacement, correction,
# and subsequent text for the slow changes.
gap=int(os.environ['GAP'])
cases={
 'eval': ('bench/eval-bench.hz',1,[bs,*'12345'],[bs,bs,*'67'],'891234'),
 'dot': ('hazel-programs/docs/b2t2/example-programs-dot-product.hz',0,list('value'),[bs]*5,'abcxyz'),
 'group': ('hazel-programs/docs/b2t2/example-programs-groupbyretentive.hz',2,[bs]*4+list('age'),[bs]*3+list('quiz1'),'234567'),
 'chain': ('',0,[bs,*'12345'],[bs,bs,*'67'],'891234'),
 'adts': ('hazel-programs/docs/reference/adts.hz',0,list('response'),[bs]*8+list('true'),'abcxyz'),
}
def load_case(p,name):
    path,left,_,_,_=cases[name]
    if name=='chain':
        from measure import program
        data=program(100)
    else:
        data=Path(path).read_text().strip()
    if data.endswith('¿'): data=data[:-1]+'?'
    if name in ('probes','colors'): data+='\n;\n¿'
    p.mouse.click(320,426)  # Modular Editors has a left outline
    p.wait_for_timeout(200)
    p.keyboard.press('Control+a')
    p.wait_for_timeout(180)
    p.evaluate('text=>navigator.clipboard.writeText(text)',data)
    p.keyboard.press('Control+v')
    p.wait_for_timeout(4400)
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
    p.evaluate('__assembly.length=0;__parts.length=0;__trace.length=0; __checks.length=0; __delays.length=0; __work.length=0')
    pre=cpu()
    for i,key in enumerate(keys):
        if i: p.wait_for_timeout(gap)
        p.keyboard.press(key)
    p.wait_for_function("""()=>__trace.some(x=>x.name==='refresh'&&x.frame&&x.t>=__trace.filter(y=>y.name==='key').at(-1).t)""",timeout=23000)
    # Leave a full debounce interval after completion to catch a stray refresh.
    ev=p.wait_for_function("""()=>{
        if(!__trace.every(x=>x.name==='key'||x.name==='fast'||x.frame))return false;
        if(performance.now()-__trace.at(-1).frame<300)return false;
        return __trace.slice();
    }""",timeout=20000).json_value()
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
    return dict(assembly=p.evaluate('__assembly.slice()'),parts=p.evaluate('__parts.slice()'),cpu=sum(deltas.values()),renderer=sum(v for (k,_),v in deltas.items() if k=='renderer'),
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
       window.__mode37=({Rebuild:1,Patch:4,Standing:2,Queue:5})[v]||0;
       window.__assembly=[];
       window.__assemble37=(lane,n,dirty,ms)=>__assembly.push({lane,n,dirty,ms});
       window.__audit37=false;
       window.__profile=v.startsWith('Trace');
       window.__memo37=!['DefStatics','monolithic'].includes(v);
       window.__nested=['Nested','Rebuild','Patch','Standing','TraceCombined'].includes(v);
       window.__prune=['Prune','Rebuild','Patch','Standing','TraceCombined'].includes(v);
       window.__parts=[];
       window.__miss37=(lane,wrapper,binder,id,elapsed,probe,skip)=>__parts.push({lane,wrapper,binder,id,elapsed,probe,skip});
       window.__done=(t,isDS)=>{__mk(t);__stat(Number(isDS))};
    }""",policy)
    try:
        cdp=ctx.new_cdp_session(p)
        s=load_case(p,name)
        initial=p.evaluate('[__checks.slice(),__trace.filter(x=>x.name==="refresh").slice(-1)]')
        before=heap(cdp)
        _,_,typing,correction,letters=cases[name]
        rows=[]
        def run(kind,keys):
            r=step(p,kind,keys)
            rows.append(r)
            if trial==0: print("STEP",name,cap,kind,repr(r['tail'][-32:]),r['paths'],r['diag'],round(r['settled']))
            return r['sha']
        a=run('burst',typing)
        base=run('correction',correction)
        assert a!=base
        assert run('pending',[letters[-1],undo])==base
        # Five settled changes exceed the three-version cache.
        stack=[base]
        for key in letters[:5]:
            v=run('edit',[key])
            assert v!=stack[-1]
            stack.append(v)
        for i in [4,3,2,1]:
            assert run('deep undo',[undo])==stack[i]
        assert run('redo',[redo])==stack[2]
        fork=run('branch',[letters[-1]])
        assert fork not in stack
        assert run('branch undo',[undo])==stack[2]
        assert run('branch redo',[redo])==fork
        assert run('branch undo',[undo])==stack[2]
        assert run('new branch',[letters[0]]) not in [fork,stack[2]]
        assert all(int(policy=='DefStatics') in r['paths'] for r in rows)
        p.wait_for_timeout(1050)
        assert 'Exception during' not in p.locator('body').inner_text()[:240]
        return dict(initial=initial,name=name,gap=gap,chars=len(s),cap=cap,policy=policy,trial=trial,original=digest(s),rows=rows,before=before,after=heap(cdp))
    except Exception:
        print('FAULT',name,cap,trial,repr(source(p)[-80:]),p.evaluate('__trace.slice(-4)'))
        p.screenshot(path=f'probe-{name}.png')
        raise
    finally:
        ctx.close()

Path("rows.jsonl").write_text("")
with sync_playwright() as pw:
    b=pw.chromium.launch(executable_path=shutil.which('google-chrome'),args=['--disable-background-timer-throttling','--disable-renderer-backgrounding'])
    browser_cdp=b.new_browser_cdp_session()
    print('CPU sources',sorted({k for k,pid in cpu()}))
    failed=set()
    mismatches=[]
    policies=['DefStatics','Rebuild','Patch','Standing']
    for trial in range(len(policies)):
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
