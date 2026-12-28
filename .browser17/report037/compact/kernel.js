// Fixed top-level let spine, no prefix edits. Only tail is an input to repair.
function prepareCompact37(initial){
  if(!initial.complete)throw Error('untracked initial write');
  const nodes=[];
  let base=initial.full[3];
  function hollow(term){
    const head=term[1].slice();head[3]=null;
    const t=term.slice();t[1]=head;return t
  }
  for(const v of initial.lets){
    if(v[1][1][0]!==16||v[2][1][0]!==16)throw Error('not flat');
    const info=v.slice();
    info[1]=hollow(v[1]);info[2]=hollow(v[2]);
    nodes.push(info);
    base=mp(ea(info[1]),[1,info],base)
  }
  for(const [ids] of initial.ops)for(let p=ids;p;p=p[2])base=ve(p[1],base);
  const args=initial.args.slice();args[7]=null;
  const body=initial.body[1],signature=[body[6],body[8],body[9]];
  const before=globalThis.__diag37;
  try{globalThis.__diag37=null;diagnosticRoot37(base)}finally{globalThis.__diag37=before}
  return {base,nodes,args,signature}
}
function repairCompact37(plan,tail){
  const args=plan.args.slice();args[7]=tail;
  const oldLog=globalThis.__writes37,writes=new Map();
  let body;
  try{
    globalThis.__writes37=writes;
    body=ayn(1,()=>visit37(...args))
  }finally{globalThis.__writes37=oldLog}
  if(body.next37)return {fallback:'nested tail'};
  const info=body[1];
  const same=[6,8,9].map((k,j)=>!!XD(plan.signature[j],info[k]));if(!same.every(Boolean))return {fallback:'body signature',same};
  const ops=[];
  let map=body[3];
  while(map!==args[8]){
    const next=writes.get(map);
    if(!next)return {fallback:'untracked write'};
    ops.push(next);map=next[0]
  }
  map=plan.base;
  for(const [,ids,item] of ops.reverse())map=mp(ids,item,map);
  const stats={built:0,shared:0,cons:0,emit:0},prior=globalThis.__diag37;
  let diagnostics;
  try{globalThis.__diag37=stats;diagnostics=diagnosticRoot37(map)}
  finally{globalThis.__diag37=prior}
  return {nodes:plan.nodes,tail,elab:body[2],map,diagnostics,stats,ops:ops.length}
}
// Explicit conversion at the existing boundary. Never use hollow nodes as full answers.
function expandCompact37(answer){
  function fill(term,t){
    const v=term.slice();v[1]=term[1].slice();v[1][3]=t;return v
  }
  let {tail,elab,map}=answer;
  for(const item of answer.nodes){
    const info=item.slice();
    info[1]=tail=fill(item[1],tail);info[2]=elab=fill(item[2],elab);
    map=mp(ea(tail),[1,info],map)
  }
  return {tail,elab,map}
}
function probeCompact37(cur){
 if(cur.audit)return cur.audit;
 const plan=globalThis.__planCompact37??=prepareCompact37(cur);
 const result=repairCompact37(plan,cur.args[7]);
 if(result.fallback)return cur.audit={fallback:result.fallback};
 const full=expandCompact37(result);
 const valid={src:!!XD(full.tail,cur.src),elab:!!XD(full.elab,cur.full[2]),
    errors:!!XD(result.diagnostics[0],aS4(cur.full[3])),warnings:!!XD(result.diagnostics[1],bbV(cur.full[3]))};
 const compareMap=(a,b)=>L(n5,function(id,item,n){
   const found=bi(id,b);
   if(!found||!XD(item,found[1]))return n;
   return n+1
 },a,0);
 const count=t=>L(n5,function(id,item,n){return n+1},t,0);
 const expected=count(cur.full[3]),actual=count(full.map),matched=compareMap(cur.full[3],full.map);
 if(!globalThis.__oldCompact37)globalThis.__oldCompact37={result,cur};
 const old=globalThis.__oldCompact37,restored=expandCompact37(old.result);
 valid.history=!!XD(restored.elab,old.cur.full[2])&&!!XD(restored.tail,old.cur.src);
 return cur.audit={valid,expected,actual,matched,expanded:result.nodes.length,stats:result.stats,ops:result.ops}
}
