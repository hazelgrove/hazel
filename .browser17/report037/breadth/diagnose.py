"""Diagnostic-only phase and traffic counters, separate from ranking runs."""
from pathlib import Path
p=Path('cross')
s=(p/'lean37.py').read_text()
orig=(p/'matched.py').read_text()
def block(a,b):return orig[orig.index(a):orig.index(b,orig.index(a))]
s=s.replace('# d=1 hidden',block('patch("aU0[1]=0;', '# d=1 hidden')+'# d=1 hidden')
s=s.replace('js.chmod(0o644)',block('# Subdivide the graph','import re\nfor fun')+"""
patch('countBefore37=globalThis.__clocks37', '''profile37=globalThis.__diag37=globalThis.__lane37===1?{steps:0,inputs:0,walk:0,put:0,spine:0,fast:0,frames:0,finish:0}:null,countBefore37=globalThis.__clocks37''')
patch('t437=performance.now();','''t437=performance.now();
if(globalThis.__diag37){globalThis.__snapshotWork37={...globalThis.__workDS37};globalThis.__traffic37=globalThis.__diag37;globalThis.__diag37=null}''')
patch('verified:globalThis.__hash37?.verified','traffic:globalThis.__traffic37,dsWork:globalThis.__snapshotWork37,verified:globalThis.__hash37?.verified')
patch('tailKey37=EX[1]', 'spineStart37=performance.now(),tailKey37=EX[1]')
patch('if(y)return r(y[1][2],aV,aT);','''if(y){
 var prof=globalThis.__diag37;
 if(prof){prof.fast+=fast37?1:0;prof.inputs+=aT.length-1;prof.spine+=performance.now()-spineStart37}
 return r(y[1][2],aV,aT)}''')
patch('C(a,b,c){if(aF(c,0))var','C(a,b,c){if(globalThis.__diag37)globalThis.__diag37.steps++;if(aF(c,0))var')
patch('slots37[0].delta37=null;bRe(z,a);','slots37[0].delta37=null;var tPut=performance.now(),prof=globalThis.__diag37;bRe(z,a);')
patch('D(0);return o[1]', '''var tWalk=performance.now();D(0);
if(prof){prof.put+=tWalk-tPut;prof.walk+=performance.now()-tWalk}
return o[1]''')
patch('  while(todo.length)result=todo.pop()(result);','''  if(todo.length&&globalThis.__diag37){
 var p=globalThis.__diag37,w=performance.now();p.frames+=todo.length;
 while(todo.length)result=todo.pop()(result);
 p.finish+=performance.now()-w
 }else while(todo.length)result=todo.pop()(result);''')
js.chmod(0o644)""")
(p/'diagnostic.py').write_text(s)
(p/'diagnostic.sh').write_text((p/'matched.sh').read_text().replace('matched.py','diagnostic.py'))
