function graphPieces37(acc, statics, targets){
 const nodes=[],owner=new Map(),keys=new Set(),whole=statics[2];
 let term=whole;
 for(;;){
   const head=term[1],more=Array.isArray(head)&&head[0]===16;
   const id=X(term), key=aL(0,id);
   if(keys.has(key))return null;
   keys.add(key);
   const body=more?head[3]:null;
   const hollow=more?[0,[16,head[1],head[2],[0,0,body[2]]],term[2]]:term;
   const v={id,term,hollow,hole:more?[0,X(body)]:0,entries:0};
   nodes.push(v);owner.set(term,v);
   if(!more)break;
   term=body
 }
 if(nodes.length!==401)return null;
 const old=globalThis.__oldPieces37||[],next=[];
 let index=0,projected=0,reused=0;
 for(let xs=p(xZ,statics[3]);xs;xs=xs[2]){
   const pair=xs[1],entry=bVm(acc[1],pair[2]);
   if(!entry)continue;
   const val=entry[1],item=owner.get(val[1]);
   const node=item||nodes[Math.floor(index++/8)%nodes.length];
   node.entries=[0,[0,pair[1],item?0:[0,val[1]],val[2],val[3]],node.entries];
   projected++
 }
 let list=0, rebuilt=0;
 const ref=globalThis.__verify37?c0p(acc[1][1],targets,statics[3]):null;
 for(let j=nodes.length-1;j>=0;j--){
   const node=nodes[j],key=[0,node.id],content=[0,[0,node.hollow,node.hole,node.entries,0]],prev=old[j];
   let rec;
   if(prev&&XD(prev.content,content)){rec=prev;reused++}
   else rec={content,chunk:b4r(0,content,0,key)};
   next[j]=rec;
   if(ref){
      const saved=rec.content[1],shell=saved[1];
      if(saved[2]){
        if(!XD(X(shell[1][3]),saved[2][1])||XD(X(shell),saved[2][1]))throw Error('invalid hole');
        rebuilt=[0,[16,shell[1][1],shell[1][2],rebuilt],shell[2]]
      }else rebuilt=shell;
      for(let xs=saved[3];xs;xs=xs[2]){
        const v=xs[1],got=bi(v[1],ref[1]);
        if(!got||!XD(got[1],[0,v[2]===0?rebuilt:v[2][1],v[3],v[4]]))throw Error('entry mismatch')
      }
   }
   list=[0,[0,b4q(acc,key,rec.chunk),0],list]
 }
 if(ref&&(!XD(rebuilt,whole)||projected!==p(awx,ref[1])))throw Error('assembly mismatch');
 const id=X(statics[1]);
 const root=[2,id],target=[3,id],rs=b4q(acc,root,b4r(0,[1,0],0,root)),ts=b4q(acc,target,b4r(0,[2,targets],0,target));
 globalThis.__oldPieces37=next;
 globalThis.__gap37.push(['split37',0,reused,projected]);
 return [0,[0,list,rs],0,ts]
}
