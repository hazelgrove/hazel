// Fixed lexical positions. A name indexes an immutable tree of binder positions.
// Each context head records the number of declarations visible at that point.
const ranks37=new WeakMap();
function setBinding37(tree,lo,hi,pos,value){
  if(hi-lo===1)return value?{last:value}:null;
  const mid=(lo+hi)>>1;
  let l=tree?.l,r=tree?.r;
  if(pos<mid)l=setBinding37(l,lo,mid,pos,value);
  else r=setBinding37(r,mid,hi,pos,value);
  return l||r?{l,r,last:r?.last||l.last}:null
}
function predecessor37(tree,lo,hi,limit){
  if(!tree||lo>=limit)return null;
  if(hi<=limit)return tree.last;
  const mid=(lo+hi)>>1;
  return predecessor37(tree.r,mid,hi,limit)||predecessor37(tree.l,lo,mid,limit)
}
function named37(index,key){
  const hash=route37(key);
  for(let d=0;d<9&&index;d++)index=index[hash>>>d&1];
  return index?.get(key)
}
function bind37(version,pos,oldName,value){
  const name=value[1],size=version.size;
  let top=version.top;
  function change(key,v){
    const next=setBinding37(named37(top,key),0,size,pos,v);
    top=insert37(top,key,next,route37(key),0)
  }
  if(oldName!=null&&oldName!==name)change(oldName,null);
  change(name,value);
  return {top,size,seed:version.seed}
}
function resolve37(version,ctx,key){
  const limit=ranks37.get(ctx[2]);
  if(limit===undefined){
    if(ctx[2]===version.seed[2])return list37(version.seed,key);
    throw Error('unknown context head')
  }
  const found=predecessor37(named37(version.top,key),0,version.size,limit);
  return found?[0,found]:list37(version.seed,key)
}
