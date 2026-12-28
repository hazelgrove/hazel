// Dedicated validation worker. After setup a version is an immutable prefix
// plus one complete replacement of the terminal expression and its entries.
let cache37=null,current37=null,initial37=null,initialRef37=null;
function receive37(m){
  if(m.base){
    if(cache37)throw Error('prefix changed');
    const [,shells,pairs]=W$(m.base,0),index=new Map();
    for(let p=pairs;p;p=p[2]){
      const [,id,i,v,uses,probe]=p[1],key=JSON.stringify(id);
      if(index.has(key)||i>=shells.length)throw Error('bad static key');
      index.set(key,{i,v,uses,probe})
    }
    cache37={shells,index}
  }
  if(!cache37)throw Error('no initial prefix');
  const delta=W$(m.delta,0),items=new Map();
  for(let p=delta[2];p;p=p[2]){
    const [,id,value]=p[1],key=JSON.stringify(id);
    if(items.has(key)||cache37.index.has(key))throw Error('overlap');
    items.set(key,value)
  }
  return {prefix:cache37,tail:delta[1],items}
}
// The verifier is the only consumer here which asks for the old flat format.
function validate37(version,expected){
  const {shells,index}=version.prefix,terms=[0];
  let root=version.tail;
  for(let i=1;i<shells.length;i++){
    const shell=shells[i],head=shell[1].slice();head[3]=root;
    root=[0,head,shell[2]];terms.push(root)
  }
  if(!a2(root,expected[1]))throw Error('elaboration mismatch');
  const seen=new Set();
  for(let p=expected[2];p;p=p[2]){
    const [,id,v]=p[1],key=JSON.stringify(id),node=index.get(key);
    if(seen.has(key))throw Error('duplicate reference key');
    seen.add(key);
    const entry=node?[0,node.i?terms[node.i]:node.v,node.uses,node.probe]:version.items.get(key);
    if(!entry||!a2(entry,v))throw Error('binding mismatch')
  }
  if(seen.size!==index.size+version.items.size)throw Error('key count mismatch');
  return {n:seen.size,expanded:terms.length-1}
}
self.addEventListener('message',event=>{
 const m=event.data;
 if(!m?.compact37)return;
 event.stopImmediatePropagation();
 try{
   if(!m.verify){
     current37=receive37(m);
     initial37??=current37;
     return
   }
   const expected=W$(m.verify,0);
   initialRef37??=expected;
   const metrics=validate37(current37,expected);
   validate37(initial37,initialRef37);
   self.postMessage({compact37:true,ok:true,...metrics,changed:current37.items.size,
     initial:initial37===current37,shared:initial37.prefix===current37.prefix});
   current37=null
 }catch(err){self.postMessage({compact37:true,ok:false,msg:String(err)})}
},true);
