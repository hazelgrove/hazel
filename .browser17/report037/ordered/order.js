// For flat generated items only. One leaf per definition. A leaf owns the
// error IDs of its recorded writes, in the original within-item map order.
function orderRoot37(g,summary){
  const meter=globalThis.__diag37,updates=globalThis.__updatesByOwner37;
  if(!updates||!updates.size)return summary;
  const first=updates.values().next().value,state=first.state;
  if(meter)Object.assign(meter,{owners:0,entries:0,joins:0,copied:0});
  function replace(tree,lo,hi,i,list){
    if(hi-lo===1)return list?{list}:null;
    const mid=(lo+hi)>>1;
    let left=tree?.left,right=tree?.right;
    if(i<mid)left=replace(left,lo,mid,i,list);
    else right=replace(right,mid,hi,i,list);
    if(left===tree?.left&&right===tree?.right)return tree;
    if(meter)meter.joins++;
    return left||right?{left,right}:null
  }
  function emit(tree,tail){
    if(!tree)return tail;
    if(tree.tail===tail)return tree.result;
    let v=tail;
    if(tree.list){
      const a=[];
      for(let ids=tree.list;ids;ids=ids[2])a.push(ids[1]);
      for(let i=a.length-1;i>=0;i--){v=[0,a[i],v];if(meter)meter.copied++}
    }else v=emit(tree.left,emit(tree.right,tail));
    tree.tail=tail;tree.result=v;return v
  }
  for(const [index,{state:s,ops}] of updates){
    if(s!==state||!ops)throw Error('incomplete ownership');
    if(meter)meter.owners++;
    let local=bD;
    for(const [ids] of ops)for(let cursor=ids;cursor;cursor=cursor[2]){
      const id=cursor[1],entry=bi(id,g);
      if(meter)meter.entries++;
      if(entry&&ayb(entry[1])&&r(H,id,ajV(entry[1])))local=L(eD,id,entry[1],local)
    }
    const errors=L(n5,function(id,entry,acc){return [0,id,acc]},local,0);
    state.tree=replace(state.tree,0,state.size,index,errors)
  }
  return [emit(state.tree,0),summary[1]]
}
