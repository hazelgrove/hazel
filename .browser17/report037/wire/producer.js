// The compact producer has no access to a complete answer on the edit path.
function staticWire37(plan){
  const mode=c0o(0,bD),indices=new Map(),shells=[0];
  for(const info of plan.nodes){
    const term=info[2],head=term[1].slice();
    head[3]=0;
    indices.set(term,shells.length);
    shells.push([0,head,term[2]]);
  }
  const entries=L(n5,function(id,item,out){
    const got=bVm(mode,item);
    if(!got)return out;
    const v=got[1],index=indices.get(v[1]);
    return [0,[0,id,index||0,index?0:v[1],v[2],v[3]],out]
  },plan.base,0);
  return {mode,bytes:cnh([0,shells,entries],0)}
}
function dynamicWire37(mode,answer){
  let entries=0,count=0;
  for(const id of answer.keys){
    const found=bi(id,answer.map);
    if(!found)throw Error('missing terminal ID');
    const got=bVm(mode,found[1]);
    if(got){entries=[0,[0,id,got[1]],entries];count++}
  }
  return {bytes:cnh([0,answer.elab,entries],0),count}
}
function auditWire37(plan,result,cur){
  const first=!globalThis.__compactWorker37;
  const prefix=plan.payload??=staticWire37(plan);
  const delta=dynamicWire37(prefix.mode,result);
  // The independent full payload is oracle traffic, sent separately.
  const ref=c0p(0,bD,cur.full[3]);
  const expected=cnh([0,cur.full[2],p(xZ,ref[1])],0);
  const worker=globalThis.__compactWorker37??=new Worker('/worker.js');
  globalThis.__compactPending37=new Promise((resolve,reject)=>{
    const timeout=setTimeout(()=>reject(Error('no worker answer')),30000);
    worker.onmessage=e=>{
      if(!e.data?.compact37)return;
      clearTimeout(timeout);
      if(!e.data.ok)reject(Error(e.data.msg));else resolve(e.data)
    };
    worker.onerror=e=>reject(Error(e.message));
    worker.postMessage({compact37:true,base:first?prefix.bytes:null,delta:delta.bytes});
    worker.postMessage({compact37:true,verify:expected})
  });
  return {prefix:first?prefix.bytes.length:0,delta:delta.bytes.length,control:expected.length,
          entries:delta.count,reads:result.keys.size}
}
