"""Paired, scripted editing sessions on repository programs."""
from measure import start, source, heap, undo, redo, sync_playwright
import json, hashlib, shutil, time, traceback, os
from pathlib import Path

bs='Backspace'
# Source file, cursor motion from the end, initial replacement, correction,
# and subsequent text for the slow changes.
cases={
 'eval': ('bench/eval-bench.hz',1,[bs,*'12345'],[bs,bs,*'67'],'891234'),
 'dot': ('hazel-programs/docs/b2t2/example-programs-dot-product.hz',0,list('value'),[bs]*5,'abcxyz'),
 'group': ('hazel-programs/docs/b2t2/example-programs-groupbyretentive.hz',2,[bs]*4+list('age'),[bs]*3+list('quiz1'),'234567'),
 'adts': ('hazel-programs/docs/reference/adts.hz',0,list('response'),[bs]*8+list('true'),'abcxyz'),
}
def load_case(p,name):
    path,left,_,_,_=cases[name]
    data=Path(path).read_text().strip()
    p.mouse.click(127,408)
    p.wait_for_timeout(200)
    p.keyboard.press('Control+a')
    p.wait_for_timeout(180)
    p.evaluate('text=>navigator.clipboard.writeText(text)',data)
    p.keyboard.press('Control+v')
    p.wait_for_timeout(1900)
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

def step(p,kind,keys):
    p.evaluate('__trace.length=0; __checks.length=0')
    for i,key in enumerate(keys):
        if i: p.wait_for_timeout(65)
        p.keyboard.press(key)
    p.wait_for_function("""()=>__trace.some(x=>x.name==='refresh'&&x.frame&&x.t>=__trace.filter(y=>y.name==='key').at(-1).t)""",timeout=4500)
    # Leave a full debounce interval after completion to catch a stray refresh.
    ev=p.wait_for_function("""()=>{
        if(!__trace.every(x=>x.name==='key'||x.name==='fast'||x.frame))return false;
        if(performance.now()-__trace.at(-1).frame<300)return false;
        return __trace.slice();
    }""",timeout=8000).json_value()
    t=[x['t'] for x in ev if x['name']=='key']
    edits=[x for x in ev if x['name']=='edit']
    refresh=[x for x in ev if x['name']=='refresh']
    end=refresh[-1]
    stats=[x for x in ev[:ev.index(end)] if x['name']=='stat']
    assert len(stats)>=2,(kind,ev)
    assert len(t)==len(keys) and [x['args'][0] for x in edits]==[{undo:1,redo:2}.get(k,0) for k in keys],(kind,keys,ev)
    s=source(p)
    return dict(kind=kind,keys=keys,sha=digest(s),tail=s[-60:],events=ev,
                hit=stats[-1]['args'][0],fast=any(x['name']=='fast' for x in ev),
                diag=end['args'][:4],checks=p.evaluate('__checks.slice()'),
                requests=sum(x['args'][4] for x in refresh),
                evaluated=sum(x['args'][5] for x in refresh),
                refreshes=len(refresh),paths=[x['args'][0] for x in stats],span=t[-1]-t[0],
                frames=[x['frame']-k for x,k in zip(edits,t)],
                settled=end['frame']-t[-1],elapsed=end['frame']-t[0])

def session(b,cap,name,trial):
    ctx,p=start(b,cap)
    try:
        cdp=ctx.new_cdp_session(p)
        s=load_case(p,name)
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
        p.wait_for_timeout(1050)
        assert 'Exception during' not in p.locator('body').inner_text()[:240]
        return dict(name=name,cap=cap,trial=trial,original=digest(s),rows=rows,before=before,after=heap(cdp))
    except Exception:
        print('FAULT',name,cap,trial,repr(source(p)[-80:]),p.evaluate('__trace.slice(-4)'))
        p.screenshot(path=f'probe-{name}.png')
        raise
    finally:
        ctx.close()

Path("rows.jsonl").write_text("")
with sync_playwright() as pw:
    b=pw.chromium.launch(executable_path=shutil.which('google-chrome'),args=['--disable-background-timer-throttling','--disable-renderer-backgrounding'])
    failed=set()
    for trial in range(4):
        for idx,name in enumerate(cases):
            if name in failed or name!=os.environ.get('CASE',name): continue
            try:
                prev=None
                order=[[0,-3,-4],[-4,-3,0],[-3,0,-4],[-4,0,-3]]
                for cap in order[(trial+idx)%4]:
                    result=session(b,cap,name,trial)
                    with open('rows.jsonl','a') as out: print(json.dumps(result),file=out)
                    print('SUMMARY',name,trial,cap,round(sum(r['elapsed'] for r in result['rows'])),[r['hit'] for r in result['rows']])
                    check=(result['original'],[(r['sha'],r['diag']) for r in result['rows']])
                    if prev is not None: assert prev==check,(prev,check)
                    prev=check
            except Exception:
                traceback.print_exc()
                failed.add(name)
    b.close()
    assert not failed,failed
