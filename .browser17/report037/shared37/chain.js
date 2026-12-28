// Restricted to fixed flat chains, unchanged settings, no probes or modules.
// Preserve the DefStatics item list and map-delta contract for bZ7.
var activeReads37=null,sessionItems37=null;
function sharedItems37(settings,probes,unused,modules,keep,prev,dirty,types,seed,nodes){
  if(modules||dirty||types)throw Error("unsupported chain");
  let state=sessionItems37;
  const fresh=!state||!prev;
  if(fresh)state=sessionItems37={items:[],inputs:[],signals:new Map(),prefix:aRa("shared-items37")};
  const items=state.items,inputs=state.inputs;
  const stats=globalThis.__workDS37={submitted:0,scanned:0,joins:0,bodies:0,lookups:0,signals:0,materialized:0};
  let changes=0,cursor=0,ctx=seed;
  function advance(stop){
    while(cursor<stop){
      let it=items[cursor];
      if(ctx!==it[3]){
        it=it.slice();it[3]=ctx;it[10]=cWA(ctx,it[7]);items[cursor]=it
      }
      ctx=it[10];cursor++
    }
  }
  function observe(name){
    let sig=state.signals.get(name);
    if(!sig){
      sig={cell:bRd(awU(state.prefix,"lookup-"+name),0),revision:0};
      state.signals.set(name,sig)
    }
    a$f(sig.cell,aRc);stats.lookups++
  }
  function body(pos){
    stats.bodies++;
    const node=a$f(inputs[pos],aRc),old=items[pos];
    advance(pos);
    let it;
    activeReads37=observe;
    try{it=c_B(settings,[0,probes],ctx,node)}finally{activeReads37=null}
    if(old){
      const delta=c_t(old[7],it[7]);
      for(let p=delta?delta[1]:0;p;p=p[2]){
        const name=p[1];
        const sig=state.signals.get(name);
        if(sig){bRe(sig.cell,++sig.revision);stats.signals++}
      }
      if(!delta&&ctx===old[3])it[10]=old[10]
    }
    changes=[0,[0,it[1],[0,old?old[4]:bD,[0,it[4]]]],changes];
    items[pos]=it;
    return 0
  }
  state.body=body;state.stats=stats;
  let size=0;
  for(let p=nodes;p;p=p[2]){
    const node=p[1],pos=size++;
    if(fresh)inputs.push(bRd(awU(state.prefix,"node-"+pos),node));
    else if(!items[pos]||!lIR(items[pos][2],node)||!r(H,items[pos][1],X(node))){
      if(!items[pos]||!r(H,items[pos][1],X(node)))throw Error("item identity changed "+pos);
      bRe(inputs[pos],node);stats.submitted++
    }
  }
  stats.scanned=size;
  if(size!==inputs.length)throw Error("layout changed");
  if(fresh){
    function tree(lo,hi){
      if(hi-lo===1)return bRf(awU(state.prefix,"leaf-"+lo),function(pos){return state.body(pos)},lo);
      const mid=(lo+hi)>>1,left=tree(lo,mid),right=tree(mid,hi);
      return bRf(awU(state.prefix,"join-"+mid),function(_unit){
        state.stats.joins++;aw0(left);aw0(right);return 0
      },0)
    }
    state.root=tree(0,size)
  }
  aw0(state.root);
  advance(size);
  let list=0;
  for(let k=size-1;k>=0;k--)list=[0,items[k],list];
  stats.materialized=size;
  return [0,list,changes]
}
