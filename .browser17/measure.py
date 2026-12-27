"""Browser-only, instrumented release. All inputs arrive through Chrome."""
from playwright.sync_api import sync_playwright
import json, hashlib, shutil, statistics, time
from pathlib import Path

origin = 'http://127.0.0.1:8123'
init = """
window.__definitions=CAP===-4;
window.__checks=[];
window.__mk=t=>__checks.push(performance.now()-t);
window.__paired=(window.__definitions || CAP===-3 || CAP===-1);
window.__capacity=window.__definitions ? -3 : CAP===3 ? -3 : CAP;
window.__fast=window.__capacity<0;
window.__fastRestore=()=>stamp('fast');
window.__trace=[];
function stamp(name, ...args) {
    const t=performance.now();
    const ev={name,t,args};
    __trace.push(ev);
    if (name==='edit'||name==='stat'||name==='refresh') {
        requestAnimationFrame(()=>requestAnimationFrame(()=>{ev.frame=performance.now()}));
    }
}
window.__refresh=(...v)=>stamp('refresh',...v);
window.__stat=(...v)=>stamp('stat',...v);
window.__edit=k=>stamp('edit',k);
addEventListener('keydown',e=>{
    if(!['Shift','Control','Meta','Alt'].includes(e.key)) stamp('key',e.key)
},true);
"""
def program(n):
    return ''.join(f'let a{i} = 1 in\nlet b{i} = '+('a0' if not i else f'a{i} + b{i-1}')+' in\n' for i in range(n//2))+f'b{n//2-1} + 5'

# The adaptive policy uses measured intervals between edits, not the
# driver's target cadence. Only the delay hook changes the timer in Hazel.
policy_js="""
;(()=>{
window.__delays=[];
window.__work=[];
let lastSchedule=-Infinity, recentGap=0, recentCost=0, work=0;
const record=window.__mk, finish=window.__refresh;
window.__mk=t=>{
    const now=performance.now();
    work+=now-t;
    __work.push([now,now-t]);
    record(t);
};
window.__refresh=(...args)=>{
    if(work>0) recentCost=0.75*recentCost+0.25*work;
    work=0;
    finish(...args);
};
window.__nextDelay=()=>{
    const now=performance.now(), gap=now-lastSchedule;
    lastSchedule=now;
    recentGap=gap<225 ? (recentGap ? 0.6*recentGap+0.4*gap : gap) : 0;
    const adaptive=Math.min(225,Math.round(Math.max(85,1.4*recentGap)+Math.min(65,recentCost)));
    const ms=POLICY==='adaptive' ? adaptive : Number(POLICY);
    __delays.push([now,ms,recentGap,recentCost]);
    work=0;
    return ms;
};
})();
"""
def start(b,cap,policy='225'):
    ctx=b.new_context(viewport={'width':1366,'height':850},permissions=['clipboard-read','clipboard-write'])
    ctx.add_init_script(init.replace('CAP',str(cap))+policy_js.replace('POLICY',json.dumps(policy)))
    page=ctx.new_page()
    page.on('pageerror',lambda err:print('ERROR',str(err)[:320]))
    page.goto(origin,wait_until='domcontentloaded')
    try:
        page.wait_for_selector('.code-container',timeout=30000)
    except Exception:
        page.screenshot(path='probe.png')
        print('FAULT',page.evaluate("document.body.innerText.slice(0,600)"))
        raise
    page.wait_for_timeout(1200)
    return ctx,page

def source(p):
    return p.evaluate("typeof __readEditor === 'function' ? __readEditor() : ''")
def paste(p,n):
    p.mouse.click(127,408)
    p.wait_for_timeout(200)
    p.keyboard.press('Control+a')
    p.wait_for_timeout(180)
    p.evaluate('text=>navigator.clipboard.writeText(text)',program(n))
    p.keyboard.press('Control+v')
    p.wait_for_timeout(1800)
    if 'let a0' not in source(p):
        print("FAULT initial paste",source(p)[:60],p.evaluate("document.activeElement.outerHTML.slice(0,150)"))
        p.mouse.click(111,409)
        p.wait_for_timeout(300)
        p.keyboard.press('Control+a')
        p.wait_for_timeout(300)
        p.keyboard.press('Control+v')
        p.wait_for_timeout(1800)

def heap(cdp):
    for _ in range(2):
        cdp.send('HeapProfiler.collectGarbage')
    usage = cdp.send('Runtime.getHeapUsage')
    return {'MiB':usage['usedSize']/1048576, 'backing':usage.get('backingStorageSize',0)/1048576,
            'nodes':cdp.send('Memory.getDOMCounters')['nodes']}

def action(p,key):
    p.evaluate('__trace.length=0')
    p.keyboard.press(key)
    p.wait_for_function("""()=>__trace.some(x=>x.name==='edit' && x.frame)
        && __trace.some(x=>x.name==='stat' && x.frame)""",timeout=10000)
    p.wait_for_timeout(310)
    p.wait_for_function("()=>__trace.every(x=>x.name==='key'||x.name==='fast'||x.frame)")
    ev = p.evaluate('__trace')
    start = next(x['t'] for x in ev if x['name']=='key')
    edit = [x for x in ev if x['name']=='edit']
    done = [x for x in ev if x['name']=='stat']
    assert len(edit)==1 and edit[0]['args'][0]=={'Control+z':1,'Control+Shift+z':2}.get(key,0), (key,ev)
    text = source(p)
    return dict(key=key, fast=any(x['name']=='fast' for x in ev), first=edit[0]['frame']-start, settled=done[-1]['frame']-start,
                stat=done[-1]['t']-start, hit=done[-1]['args'][0], events=ev,
                diagnostics=[x['args'][1:] for x in done], count=len(done),
                sha=hashlib.sha256(text.encode()).hexdigest()[:16])

undo='Control+z'
redo='Control+Shift+z'
def trace(b,cap,n,trial,keys):
    ctx,p=start(b,cap)
    try:
        cdp=ctx.new_cdp_session(p)
        paste(p,n)
        p.wait_for_function("()=>typeof __readEditor==='function' && __readEditor().includes('b'+("+str(n//2-1)+"))",timeout=30000)
        p.wait_for_timeout(700)
        assert 'Exception during' not in p.locator('body').inner_text()[:250]
        original=source(p)
        print('loaded',n,len(original),repr(original[-40:]))
        assert original.count('let ')==n and original.rstrip().endswith('+ 5'), original[-50:]
        before=heap(cdp)
        result=[]
        stack=[hashlib.sha256(original.encode()).hexdigest()[:16]]
        future=[]
        for key in keys:
            row=action(p,key)
            if key==undo:
                future.append(stack.pop())
            elif key==redo:
                stack.append(future.pop())
            else:
                assert row['sha'] != stack[-1], row
                stack.append(row['sha'])
                future.clear()
            assert row['sha']==stack[-1],(row,stack)
            result.append(row)
        p.wait_for_timeout(1250)
        after=heap(cdp)
        return dict(cap=cap,n=n,trial=trial,rows=result,before=before,after=after)
    except Exception:
        print("FAULT",cap,n,trial,p.evaluate('__trace.slice(-6)'),source(p)[-60:])
        p.screenshot(path='probe.png')
        raise
    finally:
        ctx.close()

if __name__ == '__main__':
    with sync_playwright() as pw:
        for n,stack_kib in [(100,None),(400,None),(1000,4096)]:
            opts=['--disable-background-timer-throttling','--disable-renderer-backgrounding']
            if stack_kib:
                opts.append(f'--js-flags=--stack-size={stack_kib}')
            b=pw.chromium.launch(executable_path=shutil.which('google-chrome'),args=opts)
            try:
                for trial,order in enumerate([[-3,3,0],[0,3,-3],[-3,0,3],[3,0,-3]]):
                    previous=None
                    for cap in order:
                        keys=['1',undo,redo,undo,'2','3',undo,undo,redo,redo,undo,undo,'4',undo]
                        run=trace(b,cap,n,trial,keys)
                        run['stack']=stack_kib
                        with open('rows.jsonl','a') as out:
                            print(json.dumps(run),file=out)
                        check=[(r['sha'],r['diagnostics']) for r in run['rows']]
                        if previous:
                            assert previous==check,(previous,check)
                        previous=check
                        print('SUMMARY',n,trial,cap,round(run['before']['MiB'],2),round(run['after']['MiB'],2),
                              ''.join(str(r['hit']) for r in run['rows']),
                              [(k,*[round(statistics.median(r[col] for r in run['rows'] if r['key']==k),1)
                                      for col in ['first','stat','settled']]) for k in [undo,redo]])
                if n==100:
                    miss=trace(b,-1,n,4,['6',undo,redo])
                    print('EVICTED',json.dumps(miss))
                    assert all(not r['fast'] and not r['hit'] and r['stat']>=225 for r in miss['rows'])
            except Exception:
                import traceback
                traceback.print_exc()
                print("FAILED SIZE",n)
                Path('probe.png').rename(f'probe{n}.png')
            finally:
                b.close()
        for line in Path('rows.jsonl').read_text().splitlines():
            run=json.loads(line)
            for r in run['rows']:
                expected=run['cap']!=0 and r['key'] in [undo,redo]
                assert r['fast']==expected and bool(r['hit'])==expected, r
                outcomes=[x['args'][0] for x in r['events'] if x['name']=='stat']
                assert outcomes==([3 if run['cap']==-3 else 0,2] if expected else [0,0]),(run['n'],run['cap'],r)
                assert r['count']==2 and (r['stat']<225 if expected else r['stat']>=225), r
        assert Path('rows.jsonl').exists() and len(Path('rows.jsonl').read_text().splitlines())==36
