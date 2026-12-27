"""Browser-only, instrumented release. All inputs arrive through Chrome."""
from playwright.sync_api import sync_playwright
import json, hashlib, shutil, statistics, time
from pathlib import Path

origin = 'http://127.0.0.1:8123'
init = """
window.__capacity=CAP;
window.__trace=[];
function stamp(name, ...args) {
    const t=performance.now();
    const ev={name,t,args};
    __trace.push(ev);
    if (name==='edit'||name==='stat') {
        requestAnimationFrame(()=>requestAnimationFrame(()=>{ev.frame=performance.now()}));
    }
}
window.__stat=(...v)=>stamp('stat',...v);
window.__edit=k=>stamp('edit',k);
addEventListener('keydown',e=>{
    if(!['Shift','Control','Meta','Alt'].includes(e.key)) stamp('key',e.key)
},true);
"""
def program(n):
    return ''.join(f'let a{i} = 1 in\nlet b{i} = '+('a0' if not i else f'if a{i} > 0 then b{i-1} else b{i-1}')+' in\n' for i in range(n//2))+f'b{n//2-1} + 5'

def start(b,cap):
    ctx=b.new_context(viewport={'width':1366,'height':850},permissions=['clipboard-read','clipboard-write'])
    ctx.add_init_script(init.replace('CAP',str(cap)))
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

def probe(b):
    ctx,p=start(b,3)
    print('ready',p.evaluate('[document.activeElement.tagName,document.body.innerText.slice(0,200),__trace.slice(-3)]'))
    try:
        paste(p,100)
        print('loaded',len(source(p)),source(p)[:65],source(p)[-55:],p.evaluate('__trace.slice(-6)'))
        for k in ['1','Control+z','Control+Shift+z','Control+z','2','3','Control+z','Control+z']:
            p.evaluate('__trace.length=0')
            p.keyboard.press(k)
            p.wait_for_timeout(520)
            t=source(p)
            print('probe',k,len(t),repr(t[-24:]),p.evaluate('__trace.slice(-6)'))
    finally:
        p.screenshot(path='probe.png')
        ctx.close()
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
    p.wait_for_timeout(280)
    ev = p.evaluate('__trace')
    start = next(x['t'] for x in ev if x['name']=='key')
    edit = [x for x in ev if x['name']=='edit']
    done = [x for x in ev if x['name']=='stat']
    assert len(edit)==1 and edit[0]['args'][0]=={'Control+z':1,'Control+Shift+z':2}.get(key,0), (key,ev)
    text = source(p)
    return dict(key=key, first=edit[0]['frame']-start, settled=done[-1]['frame']-start,
                stat=done[-1]['t']-start, hit=max(x['args'][0] for x in done), events=ev,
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
        original=source(p)
        print('loaded',n,len(original),repr(original[-40:]))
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

with sync_playwright() as pw:
    b=pw.chromium.launch(executable_path=shutil.which('google-chrome'),args=['--disable-background-timer-throttling','--disable-renderer-backgrounding'])
    probe(b)
    for n in [100,1000]:
        for trial in range(4):
            previous=None
            for cap in ([0,3] if trial%2==0 else [3,0]):
                keys=['1',undo,redo,undo,'2','3',undo,undo,redo,redo,undo,undo,'4',undo]
                run=trace(b,cap,n,trial,keys)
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
    b.close()
