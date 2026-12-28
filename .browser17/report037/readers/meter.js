// Audit only. Charge no timing claims to this instrumented build.
// Install after the visible result returns and disarm before validation.
const meters37=new WeakSet();
let activeRead37=null;
function watchContext37(result){
  activeRead37=null;
  let total=0;
  const all=new Set(),heads=new Set(),sites=new Map();
  let test=null;
  L(n5,function(id,item,acc){
    if(item[0]!==1)return acc;
    const info=item[1];total++;test=info;
    if(!meters37.has(info)){
      const field=info[4];
      Object.defineProperty(info,4,{enumerable:true,configurable:true,get(){
        if(activeRead37)activeRead37(info,field);
        return field
      }});
      meters37.add(info)
    }
    return acc
  },result[3],0);
  let accesses=0;
  activeRead37=function record37(info,field){
    accesses++;all.add(info);heads.add(field[2]);
    const trace=new Error().stack.split('\n').slice(3,6);
    const label=globalThis.__lane37+' '+trace.map(line=>line.replace(/.*hazel\.js:/,'').replace(/\).*/,'').trim()).join('/');
    const group=sites.get(label)||{n:0,infos:new Set()};
    group.n++;group.infos.add(info);sites.set(label,group)
  };
  globalThis.__takeMeter37=()=>{
    const n=accesses,distinct=all.size,contexts=heads.size;
    const groups=Array.from(sites,([k,v])=>[k,v.n,v.infos.size]);
    // Positive control after recording the observation.
    if(!test)throw Error('no expression records');
    void test[4];activeRead37=null;
    if(accesses!==n+1)throw Error('missing getter');
    return {total,n,distinct,contexts,groups}
  }
}
