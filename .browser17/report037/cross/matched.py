"""Check the same visible program, keeping the hidden answer at Fresh."""
import measure
measure.origin='http://127.0.0.1:8386'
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
        text=small(n)
        if shape in ('near','end'): return text
        if shape=='later': return text.replace('b5 = a5 + b4 in','b5 = a5 + a0 in')
        base=text.replace('b1 = a1 + b0 in','b1 = a1 in')
        lhs=f'a{n//2-1} = '
        def reader(rhs): return base.replace(lhs+'1 in',lhs+rhs+' in')
        if shape.startswith('rename'): return base.replace(f'a{shape[6:]} = 1 in',f'a{shape[6:]} = a + 1 in').replace('a0 = 1 in','a = 1.5 in').replace('b0 = a0 in','a0 = 1 in')
        if shape=='one': return reader('b0 + 1')
        prev=f'b{n//2-2}'
        result=reader('b0 + '+prev)
        if shape=='shadow': return result.replace(prev,'a0')
        assert shape=='two'
        return result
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
    p.evaluate("window.__trace=[];window.__checks=[];window.__nestedCalls=[];window.__cells37=[]")
    p.evaluate("window.__pastePath37=[]")
    p.keyboard.press('Control+v')
    p.wait_for_function("()=>__trace.some(x=>x.name==='refresh'&&x.frame)",timeout=120000)
    p.wait_for_timeout(320)
    for _ in range(left):
        p.keyboard.press('ArrowLeft')
        p.wait_for_timeout(130)
    p.wait_for_timeout(50)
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
    p.evaluate('window.__nestedCalls=[];window.__cells37=[];window.__phases37=[];window.__hits37=0;window.__why37={};window.__cuts37=0;window.__tailsHit37=0;window.__idStats37={changed:0,shared:0,parent:0,preserved:0,identity:0,fallback:0};window.__parseChecks37=[];window.__checkSyntax37=null;window.__assertions37=[];window.__audit37=window.__verify37?{}:null')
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
    return dict(nested=p.evaluate('__nestedCalls'),cells=p.evaluate('__cells37'),phases=p.evaluate('__phases37'),identity=p.evaluate('__idStats37'),tails=p.evaluate('__tailsHit37'),cuts=p.evaluate('__cuts37'),reasons=p.evaluate('window.__why37'),reuses=p.evaluate('__hits37'),parts=p.evaluate('__parts.slice()'),cpu=sum(deltas.values()),renderer=sum(v for (k,_),v in deltas.items() if k=='renderer'),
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
       window.__method37='Fresh';
       window.__hiddenDS37=true;
       window.__userDS37=v.includes('UserDS');
       window.__stable37=v.includes('Stable');
       window.__skip37=v.includes('Skip');window.__partial37=v.includes('Partial');
       window.__assertions37=[];window.__identity37=v.includes('Identity');
       window.__idStats37={changed:0,shared:0,parent:0,preserved:0,identity:0,fallback:0};
       window.__tails37=v.includes('Tail')?new Map():null;
       window.__cut37=v.includes('Cut');
       window.__audit37=null;
       window.__chain37=v.includes('Chain');
       window.__precise37=v.includes('Reuse');
       window.__slots37=v.includes('Slots');
       window.__hits37=0;
       v=v.split('-')[0];
       window.__ds=true;
       window.__cold37=v==='Cold';
       window.__mode37=v==='Standing'?2:v==='Prefix'?1:0;
       window.__profile=true;
       window.__memo37=!!window.__mode37;
       window.__nested=['Nested','Combined','Prefix','Standing','TraceCombined'].includes(v);
       window.__prune=['Prune','Combined','Prefix','Standing','TraceCombined'].includes(v);
       window.__parts=[];
       window.__miss37=(lane,wrapper,binder,id,elapsed,probe,skip)=>__parts.push({lane,wrapper,binder,id,elapsed,probe,skip});
       window.__done=(t,isDS)=>{__mk(t);__stat(Number(isDS))};
    }""",policy)
    try:
        p.on('console',lambda msg: print('CONSOLE',msg.text[:600]) if msg.type=='error' else None)
        p.evaluate("""addEventListener('error',evt=>console.error('uncaught',String(evt.error).slice(0,350),evt.error?.stack?.slice(0,350)))""")
        cdp=ctx.new_cdp_session(p)
        p.evaluate("v=>{window.__verify37=v;window.__audit37=v?{}:null}",trial==0)
        s=load_case(p,name)
        initial=p.evaluate("({checks:__checks,events:__trace,nested:__nestedCalls,cells:__cells37})")
        print("INITIAL",policy,initial["cells"],initial["nested"])
        if not trial:
            initial['audit']=p.evaluate("Object.fromEntries(Object.entries(__audit37).map(([k,f])=>[k,f()]))")
            initial['snapshot']=p.evaluate("__assertions37.every(f=>f())")
            print("INITIALCHECK",initial['audit'], initial['snapshot'])
            assert initial['snapshot']
        initial['path']=p.evaluate("__pastePath37")
        assert initial['path']==['selected','linear'],initial['path']
        ev=initial['events']
        initial['elapsed']=[x['frame'] for x in ev if x['name']=='refresh'][-1]-next(x['t'] for x in ev if x['name']=='key')
        assert len(initial['nested'])>=2
        before=heap(cdp)
        assert s==program(name),(len(s),len(program(name)))
        rows=[]
        def run(kind,keys):
            r=step(p,kind,keys)
            assert [c['pass'] for c in r['nested']]==[1,2]
            if policy!='DefStatics' and not trial:
                r['parseChecks']=p.evaluate("window.__parseChecks37.map(f=>f())")
                print('CHECK',kind,r['identity'],r['parseChecks'])
                assert all(all(x.values()) for x in r['parseChecks']),r['parseChecks']
                assert p.evaluate("(!__checkSyntax37 || __checkSyntax37()) && __assertions37.every(f=>f())"),'parser output changed'
                r['audit']=p.evaluate("Object.fromEntries(Object.entries(__audit37).map(([k,f])=>[k,f()]))")
                print('AUDIT',policy,kind,r['nested'],r['cuts'],r['evaluated'],r['audit'])
            print('COST',r['cells'][-1],r['phases'][-1],r['evaluated'],r['reuses'])
            rows.append(r)
            if trial==0: print("STEP",name,cap,kind,repr(r['tail'][-32:]),r['paths'],r['diag'],round(r['settled']))
            return r['sha']
        # Check the address and all untouched text after every action.
        def checked(kind,keys,expected):
            assert run(kind,keys)==digest(expected), (kind,source(p)[:55],source(p)[-55:])
            print('OK',policy,kind,rows[-1]['diag'],round(rows[-1]['elapsed']))
        if shape=='end':
            p.keyboard.press('Control+End')
            p.wait_for_timeout(500)
            for key,tail in [('2','2'),('3','23'),(undo,'2'),(redo,'23'),('4','234')]:
                checked('end',[key],s+tail)
        elif shape.startswith('rename'):
            p.keyboard.press('Control+Home')
            p.wait_for_timeout(450)
            p.keyboard.press('ArrowDown')
            for _ in range(6):p.keyboard.press('ArrowRight')
            p.wait_for_timeout(900)
            inner=s.replace('a0 = 1 in','a = 1 in')
            renamed=s.replace('a0 = 1 in','a2x = 1 in')
            checked('inner',['Backspace'],inner)
            checked('outer',[undo],s)
            checked('inner',[redo],inner)
            checked('rename',['x'],renamed.replace('a2x','ax'))
            checked('inner',[undo],inner)
            checked('rename',[redo],renamed.replace('a2x','ax'))
        else:
            p.keyboard.press('Control+Home')
            p.wait_for_timeout(450)
            for _ in range(len('let a0 = 1')):p.keyboard.press('ArrowRight')
            p.wait_for_timeout(800)
            first=lambda k:s.replace('a0 = 1 in','a0 = '+k+' in',1)
            for digit in ['2','3','4']:
                checked('preserve',[digit],first('1234'[:int(digit)]))
            p.evaluate("navigator.clipboard.writeText('.5')")
            checked('float',['Control+v'],first('1234.5'))
            checked('int',[undo],first('1234'))
            for cycle in range(1):
                checked('float',[redo],first('1234.5'))
                checked('int',[undo],first('1234'))
        for r in rows: print('RESULT',policy,r['kind'],round(sum(r['checks']),2),r['evaluated'],r['reuses'],r['tails'],round(r['settled']))
        assert all(1 in r['paths'] for r in rows)
        p.wait_for_timeout(1050)
        assert 'Exception during' not in p.locator('body').inner_text()[:240]
        return dict(shape=shape,level=level,initial=initial,name=name,gap=gap,chars=len(s),cap=cap,policy=policy,trial=trial,original=digest(s),rows=rows,before=before,after=heap(cdp))
    except Exception:
        print('FAULT',name,policy,trial); traceback.print_exc()
        # Preserve the original exception even for a blocked renderer.
        raise
    finally:
        ctx.close()

# Isolate changes in the exact production JS artifact of run 52132792769.
# Only the generated integer chain is supported by this write-replay probe.
js=Path('site/hazel.js')
src=js.read_text()
def patch(old,new):
    global src
    assert src.count(old)==1,old
    src=src.replace(old,new)

# Changed step objects always signal. Do not weaken the equality test on inputs.
patch('XD(a,b){var','XD(a,b){if(a!==b && a && a.step37)return 0;var')
patch('o=[0,0];function\nC(a,b,c){','''o=[0,0],slots37=[],memo37=[],zSeed37=null;function
C(a,b,c){''')
# Track whether the output map was built exclusively by extending the input.
patch('mp(a,d,c){return ah(a,c,function(a,b){return L(eD,b,d,a)})}', '''
mp(a,d,c){
  var result=ah(a,c,function(a,b){return L(eD,b,d,a)});
  var log=globalThis.__writes37;
  if(log && c!==result)log.set(result,[c,a,d]);
  return result
}''')
step_start=src.index('q=bVR([0,iD,0,m,i,n,f,g,p[1],p[2],k])')
end=src.index('}if(aF(aTb[1],2))',step_start)
patch(src[step_start:end],'''args37=[0,iD,0,m,i,n,f,g,p[1],p[2]],old37=memo37[c],q;
if(c===0)zSeed37=[0,i,j,f,g];
var why37=globalThis.__why37||{},valid37=false;
if(old37){
  // Fixed numeric chain only: check the incoming context and local syntax.
  var key37=args37.slice(),prev37=old37.args.slice();
  if(globalThis.__chain37){key37[4]=zSeed37;prev37[4]=old37.seed}
  valid37=XD(key37,prev37);
  if(!valid37)for(var f37=1;f37<key37.length;f37++){
    if(!XD(key37[f37],prev37[f37])){
      why37[f37]=(why37[f37]||0)+1;break
    }
  }
}
if(globalThis.__precise37 && valid37){
  var map37=k;
  for(var op37 of old37.ops)map37=mp(op37[0],op37[1],map37);
  q=[0,old37.binding,map37];
  globalThis.__hits37++;
}else{
  var log37=new Map();
  if(globalThis.__precise37)globalThis.__writes37=log37;
  try{q=bVR(args37.concat([k]))}finally{globalThis.__writes37=null}
  var ops37=[],cur37=q[2];
  while(cur37!==k && log37.has(cur37)){
    var link37=log37.get(cur37);log37.delete(cur37);
    ops37.push([link37[1],link37[2]]);cur37=link37[0]
  }
  memo37[c]=globalThis.__precise37 && cur37===k && ops37.length ?
    {args:args37,seed:zSeed37,binding:q[1],ops:ops37.reverse()}:null;
  if(!memo37[c])why37.noLog=(why37.noLog||0)+1;
}
var r=q[2],s=q[1],t=0;
if(globalThis.__slots37){
  // One reusable cons cell per position. Only the immediate walk consumes it.
  if(!slots37.length){
    var tail37=0;
    for(var idx37=bO-1;idx37>=0;idx37--)tail37=slots37[idx37]=[0,0,tail37];
    o[1]=tail37
  }
  slots37[c][1]=[0,s,r];
}else{
  t=[0,[0,s,r],l];if(aF(c,bO-1|0))o[1]=ai(t)
}
var step37=[0,[0,s[6],n,f,g,r],t];step37.step37=true;return step37''')

# When the first literal changes but the binding scope agrees, Keep the previous
# dependency output and refresh the map handed to the final expression.
patch('step37.step37=true;return step37','''step37.step37=true;
if(memo37[c])memo37[c].out=step37;
if(globalThis.__cut37 && c===0 && bO>1 && old37 && memo37[c] &&
   XD(old37.seed,zSeed37) && XD(old37.binding[6],s[6]) &&
   XD(old37.args[5],n) && XD(old37.args[8],p[1])){
  var final37=slots37[bO-1][1], merged37=final37[2];
  for(var entry37 of old37.ops){
    for(var ids37=entry37[0];ids37;ids37=ids37[2]){
      merged37=ve(ids37[1],merged37)
    }
  }
  for(var entry37 of memo37[c].ops)merged37=mp(entry37[0],entry37[1],merged37);
  slots37[bO-1][1]=[0,final37[1],merged37];
  globalThis.__cuts37++;
  memo37[c].out=old37.out;
  return old37.out
}
return step37''')
# Cache just the immediate tail of each top-level spine. The changed
# literal can be replaced directly on both the final and finished maps.
patch('bN=u,bM=0;for(;;){var','''tailKey37=EX[1]+"/"+aL(0,X(u)),cache37=globalThis.__tails37,
prevTail37=cache37&&cache37.get(tailKey37),source37=globalThis.__source37,
same37=prevTail37 && source37 && source37===prevTail37.source && globalThis.__idStats37.preserved,
fast37=prevTail37 && (prevTail37.body===ko?(globalThis.__idStats37.identity++,true):same37?(globalThis.__idStats37.key=(globalThis.__idStats37.key||0)+1,true):(globalThis.__idStats37.fallback++,XD(prevTail37.body,ko))),
bN=u,bM=0;
if(same37 && globalThis.__audit37)globalThis.__assertions37.push(function(){return !!XD(prevTail37.body,ko)});
for(;;){var''')
patch('bN=iz;bM=iC}}var','''bN=iz;bM=iC;if(fast37)break}}var''')
patch('bO=aT.length-1,pp=', 'bO=fast37?prevTail37.size:aT.length-1,pp=')
patch('if(y)return r(y[1][2],aV,aT);','''if(y)return r(y[1][2],aV,aT);
if(fast37)throw Error("missing schedule");''')
patch('globalThis.__cuts37++;','''globalThis.__cuts37++;
  slots37[0].delta37=[old37.ops,memo37[c].ops];''')
patch('bRe(z,a);$d(b,','''slots37[0].delta37=null;bRe(z,a);$d(b,''')
patch('ct=c1i(bc[6],[0,t],[0,Y],n,[0,E],0,cs,ko,cr),cu=ct[1]', '''ct=(function(){
  var delta=bb&&bb.delta37,answer;
  if(fast37 && delta && XD(prevTail37.ana,t)){
    var dst=prevTail37.answer[3];
    for(var pair of delta[0])for(var ids=pair[0];ids;ids=ids[2])dst=ve(ids[1],dst);
    for(var pair of delta[1])dst=mp(pair[0],pair[1],dst);
    answer=[0,prevTail37.answer[1],prevTail37.answer[2],dst];
    globalThis.__tailsHit37++
  }else answer=c1i(bc[6],[0,t],[0,Y],n,[0,E],0,cs,ko,cr);
  if(cache37 && bb)cache37.set(tailKey37,{source:source37,body:ko,size:bO,ana:t,answer});
  return answer
})(),cu=ct[1]''')


# Evaluate a run of let expressions using an explicit continuation stack.
# Keep each let's original finishing code and run it in reverse nesting order.
patch('c1i(s,b,c,bP,e,f,g,u,i){var','''c1i(s,b,c,bP,e,f,g,u,i){
  var todo=[],result=visit37(s,b,c,bP,e,f,g,u,i);
  while(result.next37){
    todo.push(result.finish37);
    result=visit37(...result.next37)
  }
  while(todo.length)result=todo.pop()(result);
  return result
}function
visit37(s,b,c,bP,e,f,g,u,i){var''')
lo37=src.index('ct=(function(){\n  var delta=bb')
hi37=src.index('return kz;case\n17:',lo37)
body37=src[lo37:hi37]
finish37=body37.split('})(),cu=ct[1]',1)[1]
prefix37=body37.split('}else answer=c1i(',1)[0].split('ct=(function(){',1)[1].strip()
patch(body37+'return kz;', '''finishBody37=function(ct){
  if(cache37 && bb)cache37.set(tailKey37,{source:source37,body:ko,size:bO,ana:t,answer:ct});
  var cu=ct[1]'''+finish37+'''return kz;};
  '''+prefix37+'''
    return finishBody37(answer)
  }
  return {next37:[bc[6],[0,t],[0,Y],n,[0,E],0,cs,ko,cr],finish37:finishBody37};''')


# Specialize only the flat integer chain. Keep the semantic completion
# snapshot for editor consumers, without translating the entire body again.
patch("b7F(a){return Sc(a[2][1],a[1])[1]}var", """
b7F(a){return Sc(a[2][1],a[1])[1]}
function localTerm37(editor){
  var t=performance.now();
  try{return parseFocused37(editor)}
  finally{
    var stats=globalThis.__idStats37;
    if(stats){
      stats.parserMs=(stats.parserMs||0)+performance.now()-t;
      stats.requests=(stats.requests||0)+1
    }
  }
}
function parseFocused37(editor){
  var z=editor[2][1],old=globalThis.__parsed37,stats=globalThis.__idStats37;
  globalThis.__local37=null;
  if(!globalThis.__partial37 || !stats || !old)return b7F(editor);
  var path=z[2][2],prior=old.parent;
  if(!path || !prior || path[2] || prior[2] || old.term[1][0]!==16)return b7F(editor);
  var frame=path[1],before=prior[1],right=frame[2][2];
  if(!right || right!==before[2][2] || !XD(frame[1],before[1]) ||
     !XD(frame[2][1],before[2][1]) || frame[2][1])return b7F(editor);
  // Parse the focused group as an expression, excluding every parent.
  var focus=[0,z[1],[0,z[2][1],0],z[3],z[4]];
  var rhs=Sc(focus,5)[1],root=old.term;
  if(rhs[1][0]!==root[1][2][1][0])return b7F(editor);
  var value=[0,[16,root[1][1],rhs,root[1][3]],root[2]];
  var rec={zip:z,term:value,snapshot:null};
  globalThis.__local37=rec;
  stats.partial=(stats.partial||0)+1;
  if(globalThis.__audit37 && globalThis.__parseChecks37){
    globalThis.__parseChecks37.push(function(){
      var full=p(c_a(z),editor[1]);
      return {syntax:!!XD(value,full[1][1]),snapshot:!rec.snapshot||!!XD(rec.snapshot,full[2])}
    });
  }
  return value
}
function localCompletion37(z,sort){
  var t=performance.now();
  try{return snapshot37(z,sort)}
  finally{
    var stats=globalThis.__idStats37;
    if(stats && EX[1]===1)stats.snapshotMs=(stats.snapshotMs||0)+performance.now()-t
  }
}
function snapshot37(z,sort){
  var rec=globalThis.__local37,stats=globalThis.__idStats37;
  if(!rec || rec.zip!==z || EX[1]!==1)return p(c_a(z),sort);
  var d=aUT(z),seg=azd(0,0,0,0,eM(sort,6)?6:5,d)[1];
  rec.snapshot=[0,d,seg];
  stats.completion=(stats.completion||0)+1;
  return [0,[0,rec.term],rec.snapshot]
}
var""")
patch("j=p(c_a(g),d),k=j[1]", "j=localCompletion37(g,d),k=j[1]")
# For this generated chain only: one literal changes per action. The first
# definition is small. Require unchanged binder/ID, a changed RHS, a long
# shared right suffix and an unchanged parent path. Never infer a hit from
# the binding ID alone. Cross-check the original parsed body off the clock.
patch('b=b7F(a[8]),d=fK.__nested?1:0,h=dsE[1];','''zip37=a[8][2][1],raw37=localTerm37(a[8]),term37=raw37;
if(globalThis.__identity37 && globalThis.__idStats37 && raw37[1][0]===16){
  var old37=globalThis.__parsed37,right37=zip37[2][1][2],parent37=zip37[2][2],stats37=globalThis.__idStats37;
  var rhs37=raw37[1][2],body37=raw37[1][3];
  if(old37 && old37.raw===raw37){term37=old37.term;stats37.repeat=(stats37.repeat||0)+1}
  else if(old37 && XD(old37.term[2],raw37[2]) && XD(old37.term[1][1],raw37[1][1]) &&
      !XD(old37.term[1][2],rhs37)){
    stats37.changed++;
    // The cursor sits inside the RHS of the outer let. The sibling
    // sequence after that tile is in the parent's zipper frame.
    var frame37=parent37&&parent37[1], prior37=old37.parent&&old37.parent[1];
    var aa37=frame37&&frame37[2][2],bb37=prior37&&prior37[2][2];
    stats37.frame=!!frame37;
    stats37.prior=!!prior37;
    stats37.outer=!!(parent37&&old37.parent&&parent37[2]===old37.parent[2]);
    stats37.right=!!aa37;
    stats37.tile=!!(frame37&&prior37&&XD(frame37[1],prior37[1]));
    stats37.sibling=!!(aa37&&bb37&&aa37[1]===bb37[1]);
    for(var walk37=0;walk37<16&&aa37&&bb37&&aa37!==bb37;walk37++){
      if(!XD(aa37[1],bb37[1]))break;
      aa37=aa37[2];bb37=bb37[2]
    }
    if(aa37 && aa37===bb37)stats37.shared++;
    if(stats37.outer && stats37.tile && XD(frame37[2][1],prior37[2][1]))stats37.parent++;
    if(aa37 && aa37===bb37 && stats37.parent){
      var probe37=aa37;
      for(var idx37=0;idx37<16&&probe37;idx37++)probe37=probe37[2];
      if(probe37){
        term37=[0,[16,raw37[1][1],rhs37,old37.term[1][3]],raw37[2]];
        stats37.preserved++;
        if(globalThis.__audit37){
          var original37=raw37,kept37=term37;
          globalThis.__checkSyntax37=function(){return !!XD(original37,kept37)}
        }
      }
    }
  }
  globalThis.__parsed37={term:term37,raw:raw37,right:right37,parent:parent37}
  globalThis.__source37=parent37 && !parent37[2] && parent37[1][2][2]
}

var b=term37,d=fK.__nested?1:0,h=dsE[1];''')
# Count calls that enter the full expression translator on a long segment.
patch('bZH(a,b){var', '''bZH(a,b){
  var probe=b,stats=globalThis.__idStats37;
  for(var walk=0;walk<30&&probe;walk++)probe=probe[2];
  if(stats && probe)stats.longTerms=(stats.longTerms||0)+1;
  var''')
# Profile only the regular editor calls. The after-frame reference checker
# never enters this caller. Preserve the completion segment in the ablation.
patch("f=i?i[1]:aUT(d),g=c9$(e,u,f),k=g[1],n=p(j,g[2]),c=b0e(o,By(d),n),q=By(d);", """
t037=performance.now(),f=i?i[1]:aUT(d),t137=performance.now(),
local37=globalThis.__local37,
skip37=globalThis.__skip37 && local37 && local37.zip===d,
g=skip37?[0,bZN(e,f)[1],local37.term]:c9$(e,u,f),
t237=performance.now(),k=g[1],n=p(j,g[2]),t337=performance.now(),
c=(function(){
  var val;globalThis.__config37=o;globalThis.__pass37=0;
  globalThis.__inHidden37=globalThis.__lane37===2;
  try{
    if(globalThis.__lane37===1 && globalThis.__mode37){
      // Use the same completion snapshot (f,k), semantic term n and wrapping
      // as ordinary DefStatics. Only the call producing the answer changes.
      val=ayn(1,function(){return bZ$(o,l,h,m,[0,By(d)],n)})
    }else val=b0e(o,By(d),n)
  }finally{globalThis.__inHidden37=false}
  if(globalThis.__audit37 && globalThis.__lane37){
    saveAudit37(o,d,n,val,globalThis.__lane37);
    if(globalThis.__lane37===1)globalThis.__assertions37.push(function(){
      var full=p(c_a(d),e);
      return !!XD(n,p(j,full[1][1])) && !!XD([0,f,k],full[2])
    });
  }
  return val
})(),q=By(d),t437=performance.now();
if(globalThis.__phases37)globalThis.__phases37.push({
  source:t137-t037,semantic:t237-t137,stitch:t337-t237,
  result:t437-t337,skipped:!!skip37,same:n===g[2],
  analyzed:aU0[1],summed:c_w[1],...globalThis.__workDS37});
if(skip37&&globalThis.__audit37)globalThis.__assertions37.push(function(){
  var fresh=c9$(e,u,f);
  return XD(k,fresh[1])&&XD(n,p(j,fresh[2]))
});
""")
patch("aU0[1]=0;c_w[1]=0;", """aU0[1]=0;c_w[1]=0;
globalThis.__workDS37={visited:0};var head37=performance.now();""")
patch("V=b?b[1][1]:U,z=bZ_(", "V=b?b[1][1]:U,start37=performance.now(),z=bZ_(")
patch("n=z[1],W=z[2],Y=r(O,b,", "end37=performance.now(),n=z[1],W=z[2],Y=r(O,b,")
patch("A=bZ7(f,0,_,Y,n,W),B=A[2]", "A=bZ7(f,0,_,Y,n,W),finish37=performance.now(),B=A[2]")
patch("J=B}return[0,n,d,f,J,q,i,o,", """J=B}
Object.assign(globalThis.__workDS37,{prepare:start37-head37,chain:end37-start37,assemble:finish37-end37});
return[0,n,d,f,J,q,i,o,""")
patch("o=a,B=b,k=c,A=d,m=e,s=f,z=g,I=h;for(;;){if(!B)", """o=a,B=b,k=c,A=d,m=e,s=f,z=g,I=h;
for(;;){if(B&&globalThis.__workDS37)globalThis.__workDS37.visited++;if(!B)""")

# d=1 hidden, d=0 visible. Let the DS cell run outside any memo lane.
patch("var b=term37,d=fK.__nested?1:0,h=dsE[1];",
      "var b=term37,d=(fK.__nested||fK.__stable37)?1:0,h=dsE[1];")
patch("c=amF(d,aK),e=b[2],f=b[1];function",
      "ds37=fK.__ds||(d?fK.__hiddenDS37:fK.__userDS37),c=amF(d,aK),e=b[2],f=b[1];function")
patch("[0,fK.__ds?1:0]", "[0,ds37?1:0]")
patch("a=0;return ayn(a,h)},aa);",'''a=0;
globalThis.__face37=null;var startCell37=performance.now(),answerCell37;
globalThis.__lane37=d?2:1;
var cold37=!d && globalThis.__cold37,prev37=beP[1];
if(cold37)beP[1]=0;
try{answerCell37=ayn(ds37?0:a,h)}finally{
 if(cold37)beP[1]=prev37;
 globalThis.__lane37=0
}
if(fK.__cells37 && $===2)fK.__cells37.push({hidden:d,ds:!!ds37,detail:globalThis.__face37,start:startCell37,end:performance.now(),ms:performance.now()-startCell37});
return answerCell37},aa);''')
patch('if(i)c_O(c_M(a,g,m));return m','''if(i)c_O(c_M(a,g,m));
if(globalThis.__audit37 && EX[1]===1 && a[1])saveAudit37(a,g,l,m,1);
return m''')
patch('function\nb0e(a,b,c){', '''function saveAudit37(a,g,l,m,lane37){
  globalThis.__audit37[lane37]=function(){
    var history=beP[1],ref37;
    try{beP[1]=0;ref37=ayn(0,function(){return b0e(a,By(g),l)})}
    finally{beP[1]=history}
    function diag37(ans){
      var out=[];
      for(var kind of [4,5])for(var ids=ans[kind];ids;ids=ids[2]){
        var rec=bi(ids[1],ans[3]);
        if(!rec)throw Error("missing diagnostic");
        var item=rec[1],v=item[1],tag=item[0];
        var marks=tag===0?v[5]:ajW(item);
        var warnings=tag===3?v[9]:tag===4?v[7]:tag===1||tag===2?v[12]:0;
        out.push([0,kind,ids[1],tag,marks,warnings])
      }
      return out
    }
    function compare37(x,y){
      var todo=[[x,y,'']],seen=new WeakMap(),count=0;
      while(todo.length){
        var [u,v,path]=todo.pop();count++;
        if(u===v)continue;
        if(!Array.isArray(u)||!Array.isArray(v)||u.length!==v.length){
          if(XD(u,v))continue;
          return {ok:false,path:path.slice(-100),x:String(Array.isArray(u)?'len'+u.length:u).slice(0,60),y:String(Array.isArray(v)?'len'+v.length:v).slice(0,60)}
        }
        if(seen.get(u)===v)continue;seen.set(u,v);
        for(var ii=u.length-1;ii>=0;ii--)todo.push([u[ii],v[ii],path+'.'+ii])
      }
      return {ok:true,count}
    }
    var actual=diag37(m),expected=diag37(ref37);
    var first=globalThis.__parsed37.term[1][2],info=wI(X(first),m[3]),typ=info&&info[1][6];
    if(!globalThis.__types37)globalThis.__types37={};
    var initial=globalThis.__types37[lane37]||(globalThis.__types37[lane37]=typ);
    function warning37(ds){
      return ds.filter(x=>x[1]===5).map(x=>[x[3],JSON.stringify(x[5]).slice(0,100)])
    }
    var base37=compare37(actual.map(x=>x.slice(0,5)),expected.map(x=>x.slice(0,5)));
    return {withoutPayload:base37,warningPayloads:[warning37(actual),warning37(expected)],hasType:!!info,sameType:!!XD(typ,initial),diag:compare37(actual,expected),elab:compare37(m[2],ref37[2]),n:actual.length,expected:expected.length,root:m[2][1][0]}
  }
}
function
b0e(a,b,c){''')
# Run the same DefStatics editor and wrapper for every policy. Intercept
# only the root of the generated chain in the hidden answer binding.
patch('var todo=[],result=visit37(s,b,c,bP,e,f,g,u,i);','''
  var win=globalThis,parsed=win.__parsed37,method=win.__method37;
  if(win.__inHidden37 && parsed && !win.__inside37 && u[1][0]===16 &&
     r(H,X(u),X(parsed.term))){
    var pass=++win.__pass37,start=performance.now(),out,stats={method,pass},oldCounts=[aU0[1],c_w[1]];
    win.__inside37=true;
    try{
      if(method==='NestedDS'){
        var caches=win.__innerDS37||(win.__innerDS37=[]),prev=caches[pass],probes=e?e[1]:bD;
        if(prev && (!XD(prev.ctx,s)||!XD(prev.probes,probes)||!XD(prev.expected,b)))prev=null;
        var visits=win.__workDS37.visited;
        var chain=bZ_(win.__config37,probes,function(){return 0},0,1,
                      prev?prev.items:0,0,0,s,bZ0(u));
        var built=bZ7(probes,0,0,prev?[0,[0,prev.summary,prev.map]]:0,chain[1],chain[2]);
        var root=wI(X(u),built[2]);
        if(!root || !built[1] || !built[1][1][6])throw Error('missing nested answer');
        caches[pass]={ctx:s,probes,expected:b,items:chain[1],summary:built[1],map:built[2]};
        // DefStatics checks each let with a synthetic hole for the body.
        // The enclosing binding needs the final expression's inferred type.
        var cursor=chain[1];
        while(cursor[2])cursor=cursor[2];
        var last=cursor[1],terminal=wI(last[1],built[2])[1];
        var info=root[1].slice(),expected=b?b[1]:kM;
        info[6]=terminal[6];info[5]=expected;info[13]=RP(s,expected,info[6]);
        var combined=mp(ea(u),[1,info],azC(i,built[2]));
        out=[0,info,built[1][1][6][1],combined];
        stats.visited=win.__workDS37.visited-visits;
        stats.analyzed=aU0[1]-oldCounts[0];stats.warm=!!prev;
        aU0[1]=oldCounts[0];c_w[1]=oldCounts[1]
      }else if(method==='Prefix'||method==='Standing'){
        out=ayn(pass===1?1:3,function(){return c1i(s,b,c,bP,e,f,g,u,i)})
      }else out=c1i(s,b,c,bP,e,f,g,u,i);
      stats.ms=performance.now()-start;
      if(win.__nestedCalls)win.__nestedCalls.push(stats);
      return out
    } finally{win.__inside37=false}
  }
  var todo=[],result=visit37(s,b,c,bP,e,f,g,u,i);''')
level=int(os.environ['LEVEL'])
patch('kgN=[0,0],kgO=[0,0]',f'kgN=[0,{level}],kgO=[0,{level}]')
if not os.environ['SHAPES'].startswith('rename'):
    patch("h=m}var\np=fW(k,0);a4s(function(a,b){","""h=m}
if(k===400)(globalThis.__chunkBounds??=[]).push(h.slice(1).map(x=>x.slice(1)));
var p=fW(k,0);a4s(function(a,b){""")
    patch('hCK(a){var','hCK(a){if(globalThis.__ranChunks)__ranChunks.push(a[3].length-1);var')

# Original lookup stays available as an oracle outside the measured checker.
    patch('Bg(a,b){return gs(a[2],function(a){if(0===a[0])', '''
Bg(a,b){
  var frame=scope37;
  if(!frame)return list37(a,b);
  if(a[2]!==frame.ctx[2]){
    // A recursion probe extends the context by the pattern being checked.
    if(!a[2] || a[2][2]!==frame.ctx[2] || a[2][1][0]!==0 ||
       a[2][1][1][1]===b)throw Error('unsupported temporary scope');

  }
  var result=read37(frame,b);
  frame.deps.set(b,result);
  return result
}
var scope37=null;
function route37(key){
  var h=2166136261;
  for(var i=0;i<key.length;i++)h=Math.imul(h^key.charCodeAt(i),16777619);
  return h
}
function insert37(node,key,handle,h,d){
  if(d===9){
    var leaf=new Map(node);leaf.set(key,handle);return leaf
  }
  var copy=node?node.slice():[null,null],bit=h>>>d&1;
  copy[bit]=insert37(copy[bit],key,handle,h,d+1);
  return copy
}
function read37(frame,key){
  var node=frame.root,h=route37(key);
  for(var i=0;i<9&&node;i++)node=node[h>>>i&1];
  var cell=node&&node.get(key);
  var result=cell?[0,a$f(cell,aRc)]:list37(frame.seed,key);
  if(!globalThis.__verify37)return result;
  var ref=list37(frame.ctx,key);
  if(!XD(ref,result))throw Error('trie disagrees with lookup '+key);
  if(globalThis.__tr){
    __tr.reads++;
    if(cell)__tr.hits++;else __tr.misses++;
  }
  return result
}
function list37(a,b){return gs(a[2],function(a){if(0===a[0])''')
    patch('slots37=[],memo37=[],zSeed37=null;', '''slots37=[],memo37=[],zSeed37=null,roots37=[],handles37=[],site37=f;''')
    patch('if(old37){\n  // Fixed', '''var frame37={ctx:i,root:c?roots37[c-1]:null,seed:zSeed37[1],deps:new Map(),other:0};
if(old37){
  // Fixed''')
    patch('valid37=XD(key37,prev37);','''key37[4]=zSeed37;prev37[4]=old37.seed;
  valid37=!old37.other && XD(key37,prev37);
  if(valid37)for(var pair37 of old37.deps){
    if(!XD(read37(frame37,pair37[0]),pair37[1])){valid37=false;break}
  }''')
    patch('q=[0,old37.binding,map37];','''var saved37=old37.binding.slice();
  saved37[6]=aji(i,old37.binding[6][2][1]);
  q=[0,saved37,map37];''')
    patch('try{q=bVR(args37.concat([k]))}finally{globalThis.__writes37=null}', '''
  if(globalThis.__tr)__tr.checks.push(c);
  var prior37=scope37;scope37=frame37;
  try{q=bVR(args37.concat([k]))}finally{scope37=prior37;globalThis.__writes37=null}
  if(globalThis.__tr)__tr.other+=frame37.other;''')
    patch('{args:args37,seed:zSeed37,binding:q[1],ops:', '{deps:frame37.deps,other:frame37.other,args:args37,seed:zSeed37,binding:q[1],ops:')
    patch('var r=q[2],s=q[1],t=0;', '''var r=q[2],s=q[1],t=0;
var xs37=s[6][2];
if(xs37[2]!==i[2] || xs37[1][0]!==0)throw Error('expected simple nonrecursive binder '+c);
var value37=xs37[1][1],keyName37=value37[1];
if(!handles37[c])handles37[c]=bRd(awU(site37,"var37-"+c),value37);
else bRe(handles37[c],value37);
roots37[c]=insert37(frame37.root,keyName37,handles37[c],route37(keyName37),0);''')

    patch('handles37=[],site37=f;', 'handles37=[],site37=f,updates37=new Map();')
    patch('slots37[0].delta37=null;', 'updates37.clear();slots37[0].delta37=null;')
    patch('i=d[1];var\nh=a$f(N(A,c)', '''i=d[1];
// Fixed spelling, unique flat binders. The next step observes only the
// unchanged spine and seed. Current variable values arrive via named cells.
if(c && memo37[c]){
  for(var pair37 of updates37)if(pair37[0]<c){
    // Only overlay a changed binding if this position still sees that binder.
    var key37=pair37[1][1][1],node37=roots37[c-1],hash37=route37(key37);
    for(var j37=0;j37<9&&node37;j37++)node37=node37[hash37>>>j37&1];
    if(node37&&node37.get(key37)===handles37[pair37[0]])i=aji(i,pair37[1])
  }
}
if(globalThis.__tr)(__tr.visits??=[]).push(c);
var h=a$f(N(A,c)''')
    patch('else bRe(handles37[c],value37);','''else {
  if(old37.binding[6][2][1][1][1]!==keyName37)throw Error("changed spelling");
  updates37.set(c,xs37[1]);
  bRe(handles37[c],value37);
}''')
    patch('if(globalThis.__cut37 && c===0 && bO>1 && old37 && memo37[c] &&','if(globalThis.__cut37 && c<bO-1 && bO>1 && old37 && memo37[c] &&')
    patch('XD(old37.binding[6],s[6])','!frame37.other')
    patch('slots37[0].delta37=[old37.ops,memo37[c].ops];','''var delta37=slots37[0].delta37??=[[],[]];
  delta37[0].push(...old37.ops);delta37[1].push(...memo37[c].ops);''')
    patch('roots37[c]=insert37(','''if(globalThis.labels37)labels37.set(bQ3(handles37[c][1]),[group37,'binding',c]);
roots37[c]=insert37(''')
patch('c$C(a,b){var','''c$C(a,b){
    if(b[1][2] && !b[3] && !b[1][4]){
      globalThis.__pastePath37.push("selected");
      b=yl(YV(0,0,b))
    }
    var''')
patch('dU=J[1];c4("FastParse paste ("','dU=J[1];globalThis.__pastePath37.push("linear");c4("FastParse paste ("')
# Subdivide the graph checker while timing the whole visible cell for every policy.
patch('j=Yp(ayo,d,[0,i],a,aD(c,Ya(k)),f),g=j[1],l=j[2],m=aS4(g),n=bbV(g);',"""
beginFace37=performance.now(),j=Yp(ayo,d,[0,i],a,aD(c,Ya(k)),f),
afterFace37=performance.now(),g=j[1],l=j[2],m=aS4(g),n=bbV(g);
if(globalThis.__lane37===1)globalThis.__face37={check:afterFace37-beginFace37,diagnostics:performance.now()-afterFace37};""")
patch('return[0,f,h,g,m,n,0,beR(a,g,i,0,0),bD]',"""var elabStart37=performance.now(),elabFace37=beR(a,g,i,0,0);
if(globalThis.__lane37===1)globalThis.__face37.elaboration=performance.now()-elabStart37;
return[0,f,h,g,m,n,0,elabFace37,bD]""")
import re
for fun in ['bZ$','ayo','bVS','c1i','aS4','bbV','beR','c9$','b0e','Kd','aAE','aVD','djn','djw','c$_','bfk','dbg','aTk','c0p','c$7','c$8','jm','dh0','b4r']:
 sig=re.search(r'function\s+'+re.escape(fun)+r'\(([^()]*)\)\{',src)
 assert sig,fun
 args=sig.group(1)
 patch(sig.group(),sig.group()+'''
 if(globalThis.__lane37!==1 || !globalThis.__gap37)return orig37FUN(ARGS);
 var g37=globalThis.__gap37,t37=performance.now(),rec37=["FUN",t37,0,EX[1]];
 g37.push(rec37);
 try{return orig37FUN(ARGS)}finally{rec37[2]=performance.now()-t37}
}function orig37FUN(ARGS){'''.replace('FUN',fun).replace('ARGS',args))
src=src.replace('globalThis.__face37=null;var startCell37','globalThis.__gap37=[];globalThis.__face37=null;var startCell37').replace('detail:globalThis.__face37','gap:globalThis.__gap37,detail:globalThis.__face37')
patch("l=0===aa[0]?aN:[1,aR(aa[1])],am=n6(l,",'''beginRequest37=performance.now(),l=0===aa[0]?aN:[1,aR(aa[1])],endRequest37=performance.now(),am=n6(l,''')
patch("p(ab,[0,[0,G,eo(d[2])],ad,ac]);return bWc",'''var sent37=performance.now();p(ab,[0,[0,G,eo(d[2])],ad,ac]);
if(globalThis.__lane37===1)globalThis.__gap37.push([dhV[1]?'whole':'pieces',beginRequest37,sent37-beginRequest37,dhV[1]?String(dhV[1][1]):0],['queue',sent37,performance.now()-sent37,0]);return bWc''')
patch('an=n6(lS(w,am),function(a){','''beginStream37=performance.now(),an=n6(lS(w,am),function(a){''')
patch('D=n6(lS(l,an),function(a){','''endStream37=performance.now(),D=n6(lS(l,an),function(a){''')
patch('if(0===v[0]){var\nac=v[1];if(aK)', '''if(globalThis.__lane37===1)globalThis.__gap37.push(["request",beginRequest37,endRequest37-beginRequest37,0],["pending",endRequest37,beginStream37-endRequest37,0],["stream",beginStream37,endStream37-beginStream37,0],["dynamics",endStream37,performance.now()-endStream37,0]);
if(0===v[0]){var
ac=v[1];if(aK)''')
# Keep the real fallback, including encoding, queueing and the result UI.
# Restrict the intervention to the visible cell.
patch("var\ny=c_I(g[1]);if(y)", "var\ny=globalThis.__lane37===1?0:c_I(g[1]);if(y)")
patch("if(globalThis.__phases37)globalThis.__phases37.push({", """if(globalThis.__lane37===1)globalThis.__gap37.push(['matched',t337,t437-t337,0]);
if(globalThis.__phases37)globalThis.__phases37.push({""")
js.chmod(0o644)
js.write_text(src)
Path("rows.jsonl").write_text("")
with sync_playwright() as pw:
    b=pw.chromium.launch(executable_path=shutil.which('google-chrome'),args=['--js-flags=--stack-size=16000','--disable-background-timer-throttling','--disable-renderer-backgrounding'])
    browser_cdp=b.new_browser_cdp_session()
    print('CPU sources',sorted({k for k,pid in cpu()}))
    failed=set()
    mismatches=[]
    assert len({sh.startswith("rename") for sh in os.environ["SHAPES"].split()})==1
    for shape in os.environ["SHAPES"].split():
     suffix='-ReuseSlotsIdentityStable' if shape.startswith('rename') else '-ReuseSlotsCutTailIdentityPartialStable'
     policies=[m+suffix for m in os.environ["MODES"].split(",")]
     for trial in map(int,os.environ["TRIALS"].split(",")):
        for idx,name in enumerate(cases):
            if not name.startswith('chain'): continue
            prev=None
            for policy in (policies if trial!=2 else policies[::-1]):
                try:
                    print("CASE",shape,trial,policy)
                    for phase in ('start','end'):
                        power=[Path(x).read_text().strip() for x in ('/sys/class/power_supply/AC/online','/sys/firmware/acpi/platform_profile')]
                        print('POWER',phase,trial,policy,power,b.version)
                        assert power==['1','balanced']
                        if phase=='start': result=session(b,policy,name,trial)
                    with open('rows.jsonl','a') as out: print(json.dumps(result),file=out)
                    print('SUMMARY',name,trial,policy,round(sum(r['elapsed'] for r in result['rows'])))
                    check=(result['original'],[(r['sha'],r['diag']) for r in result['rows']])
                    if prev is not None and prev!=check: mismatches.append((name,trial,policy))
                    prev=check
                    if not trial:
                        for row in [result['initial']]+result['rows']:
                            assert all(c['hasType'] for c in row['audit'].values())
                            assert set(row['audit'])=={'1','2'} and [c['pass'] for c in row['nested']]==[1,2]
                            for cell in row['audit'].values():
                                assert cell['elab']['ok'] and cell['root']==16,cell
                                if not cell['diag']['ok']:print('DIAGNOSTIC MISMATCH',shape,policy,cell)
                except Exception:
                    traceback.print_exc()
                    failed.add((name,shape,policy,trial))
                    if os.environ.get("FAST_FAIL"): raise
    b.close()
    assert not failed and not mismatches,(failed,mismatches)
