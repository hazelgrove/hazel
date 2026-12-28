"""Two separate dependency omissions on one sparse trace. No timing."""
from pathlib import Path
p=Path('cross')
s=(p/'replay37.py').read_text().replace('8419','8420')
s=s.replace('js.chmod(0o644)',"""patch('ag=c_u(T[8],aX);','ag=c_u(globalThis.__omit37==="Ordinary"?((p)=>{let t=0;for(;p;p=p[2])if(p[1]!=="b0")t=[0,p[1],t];return t})(T[8]):T[8],aX);')
patch('if(activeReads37)activeReads37(b);','if(activeReads37&&(globalThis.__omit37!=="Adapton"||b!=="b0"))activeReads37(b);')
patch('for(const m of order)run(m,true);','''for(const m of order)run(m,true);
    for(const name of ["Ordinary","Adapton"]){
      win.__omit37=name;
      try{run(name,true)}finally{win.__omit37=null}
    }''')
patch('if(!check.diag.ok||!check.elab.ok||rec.contexts.input||rec.contexts.missing)','if((!check.diag.ok&&!win.__omit37)||!check.elab.ok||rec.contexts.input||rec.contexts.missing)')
patch('results.push({method,audit,actions})','results.push({method,audit,actions,mutation:win.__omit37||null})')
js.chmod(0o644)""")
(p/'mutate37.py').write_text(s)
(p/'mutate37.sh').write_text((p/'replay37.sh').read_text().replace('replay37.py','mutate37.py').replace('8419','8420'))
