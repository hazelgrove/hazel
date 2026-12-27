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
    return ''.join(f'let a{i} = 1 in\nlet b{i} = '+('a0' if not i else f'if a{i} > 0 then b{i-1} else b{i-1}')+' in\n' for i in range(n//2))+f'b{n//2-1} + 0'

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
    p.keyboard.press('Control+a')
    p.wait_for_timeout(180)
    p.evaluate('text=>navigator.clipboard.writeText(text)',program(n))
    p.keyboard.press('Control+v')
    p.wait_for_timeout(1350)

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
with sync_playwright() as pw:
    b=pw.chromium.launch(executable_path=shutil.which('google-chrome'),args=['--disable-background-timer-throttling','--disable-renderer-backgrounding'])
    probe(b)
    b.close()
