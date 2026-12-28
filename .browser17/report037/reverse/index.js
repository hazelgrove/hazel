// One immutable reverse index per returned map, for the fixed rename trace.
const byMap37=new WeakMap();
function occurrences37(index,id){
  const set=bi(id,index.byBinder);
  return set?r(gt[2],id,set[1]):p(gt[3],id)
}
function updateIndex37(map,session){
  const previous=session.reverse;
  let byBinder=previous?.byBinder||bD,byUse=previous?.byUse||bD,visits=0;
  const checks=[];
  function replace(id,item){
    visits++;
    const old=bi(id,byUse);
    if(old){
      const group=bi(old[1],byBinder)[1],remaining=r(gt[4],id,group);
      byBinder=remaining?L(eD,old[1],remaining,byBinder):ve(old[1],byBinder);
      byUse=ve(id,byUse)
    }
    if(!item||item[0]!==1)return;
    const exp=item[1],head=exp[1][1];
    if(head[0]!==15)return;
    const resolved=resolve37(globalThis.__version37,exp[4],head[1]);
    if(!resolved||r(H,resolved[1][2],iw))return;
    const binder=resolved[1][2],group=bi(binder,byBinder);
    byBinder=L(eD,binder,r(gt[2],id,group?group[1]:0),byBinder);
    byUse=L(eD,id,binder,byUse)
  }
  if(!previous)L(n5,function(id,item,x){replace(id,item);return x},map,0);
  else for(const id of globalThis.__dirtyIds37){
    const entry=bi(id,map);
    replace(id,entry?entry[1]:null)
  }
  const now={byBinder,byUse,visits,checks,binders:session.binders.slice()};
  session.reverse=now;byMap37.set(map,now)
}
function auditIndex37(map,reference){
  const index=byMap37.get(map);
  if(!index)return null;
  function ids(tree,out=[]){
    if(tree){ids(tree[1],out);out.push(tree[2]);ids(tree[3],out)}
    return out
  }
  const checks=index.binders.map(id=>[id,occurrences37(index,id)]).concat(index.checks);
  const matched=checks.map(([id,got])=>{
    const expected=ids(c0d(reference,id)),actual=ids(got);
    return [actual.length,expected.length,actual.length===expected.length&&actual.every((x,i)=>!!r(H,x,expected[i]))]
  });
  return {visits:index.visits,calls:index.checks.length,matched}
}
