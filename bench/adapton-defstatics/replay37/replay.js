var lastItems37,sites37=null,sums37=null,visits37=0;
function contexts37(live,reference,keys){
  const positions=new Map(),out={input:0,expressions:0,stale:0,missing:0};
  // Cache projections by scope head. Each distinct list prefix is processed once.
  const memo=new Map([[0,keys.map(()=>0)]]);
  function projection(ctx){
    let head=ctx[2],p=head,todo=[];
    while(!memo.has(p)){todo.push(p);p=p[2]}
    let values=memo.get(p);
    while(todo.length){
      p=todo.pop();
      if(p[1][0]===0){
        const v=p[1][1],k=keys.indexOf(v[1]);
        if(k>=0){values=values.slice();values[k]=[0,v]}
      }
      memo.set(p,values)
    }
    return values
  }
  function same(u,v){const x=projection(u),y=projection(v);return x.every((value,j)=>XD(value,y[j]))}
  let l=live[1],r0=reference[1];
  while(l&&r0){
    const left=l[1],right=r0[1];
    if(!XD(left[1],right[1]))throw Error("unaligned items");
    positions.set(JSON.stringify(left[1]),positions.size);
    if(!same(left[3],right[3]))out.input++;
    l=l[2];r0=r0[2]
  }
  if(l||r0)throw Error("unequal item counts");
  L(n5,function(id,entry,acc){
    if(entry[0]===1){
      out.expressions++;
      const other=bi(id,reference[4]);
      if(!other||other[1][0]!==1)out.missing++;
      else if(!same(entry[1][4],other[1][1][4]))out.stale++
    }
    return acc
  },live[4],0);
  function locate(id){
    const rank=positions.get(JSON.stringify(id));
    if(rank===undefined)throw Error("unknown site "+JSON.stringify(id));
    return rank
  }
  out.count=positions.size;out.sites=sites37.map(locate);out.sums=sums37.map(locate);
  return out
}
globalThis.__replay37=function(repeats){
  const win=globalThis,original=beP[1],results=[];
  function run(method,audit){
    const actions=[];
    beP[1]=0;sessionItems37=null;
    win.__fast37=true;win.__verify37=audit;
    win.__shared37=method==='Adapton';
    for(const [settings,probes,node,editor] of win.__saved37){
      if(method==='Fresh')beP[1]=0;
      sites37=audit?[]:null;sums37=audit?[]:null;visits37=0;
      win.__lane37=1;win.__audit37=null;
      const start=performance.now();
      if(!sessionItems37&&win.__shared37){
        fm[1]=cS9(0);G2[1]=cS$(0);aaM[1]=[0];Nx[1]=0
      }
      const ans=b0e(settings,probes,node);
      const elapsed=performance.now()-start;
      win.__lane37=0;
      const item=lastItems37,rec={ms:elapsed,bodies:aU0[1],summed:c_w[1],visits:visits37,work:win.__workDS37};
      if(audit){
        const calls=sites37,aggregates=sums37;sites37=sums37=null;
        win.__audit37={};saveAudit37(settings,editor,node,ans,1);
        const check=win.__audit37[1]();
        win.__audit37=null;
        sites37=calls;sums37=aggregates;
        rec.check={diag:check.diag,elab:check.elab,n:check.n,expected:check.expected};
        rec.contexts=contexts37(item,lastItems37,['a','a0','ax','b0','a1','absent']);
        sites37=sums37=null;
        if(!check.diag.ok||!check.elab.ok||rec.contexts.input||rec.contexts.missing)
          throw Error(method+" state "+actions.length+" "+JSON.stringify([rec.check,rec.contexts.input,rec.contexts.missing]))
      }
      actions.push(rec)
    }
    results.push({method,audit,actions})
  }
  const order=['Fresh','Ordinary','Adapton'];
  try{
    for(const m of order)run(m,true);
    const permutations=[[0,1,2],[2,1,0],[1,2,0],[0,2,1],[2,0,1],[1,0,2]];
    for(let i=0;i<repeats;i++)for(const j of permutations[i%6])run(order[j],false);
    return results
  }finally{beP[1]=original;win.__shared37=false;win.__lane37=0;win.__audit37=null;win.__verify37=false;sites37=sums37=null}
};
