// Fixed readers at 6 and 198 have the same two possible sources of a.
const visible=predecessor37(named37(version.top,'a'),0,count,6)||0;
const stats=scopeCounts.graph={runs:[0,0],joins:0};
state.stats=stats;
if(!state.root){
  const prefix=aRa("report37-projection");
  state.cell=bRd(awU(prefix,"visible"),visible);
  const leaves=selected.map((item,index)=>{
    const reads=!!gs(item[8],k=>k==='a'?[0,k]:0);
    return bRf(awU(prefix,"reader"+index),function(_arg){
      state.stats.runs[index]++;
      const v=reads?a$f(state.cell,aRc):0;
      const ctx=v?aji(version.seed,[0,v]):version.seed;
      return c_B(a,[0,live37[3]],ctx,item[2])
    },0)
  });
  state.root=bRf(awU(prefix,"root"),function(_arg){
    state.stats.joins++;
    return [0,aw0(leaves[0]),aw0(leaves[1])]
  },0)
}else bRe(state.cell,visible);
const priorCount=aU0[1];
try{
  const answer=aw0(state.root);
  stats.diff=selected.map((item,i)=>[1,5,6,7,8,9].filter(k=>!XD(item[k],answer[i+1][k])));
}finally{aU0[1]=priorCount}
