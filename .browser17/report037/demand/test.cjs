// Exercise the actual JS summary code with synthetic CD-shaped maps.
// No browser or graph. Include multiple errors, warnings and non-primary IDs.
const assert = require('node:assert/strict');
const fs = require('node:fs');
const vm = require('node:vm');
const ctx = {ayb:v=>v.error, aST:v=>v.warning, r:(f,a,b)=>f(a,b), H:(a,b)=>a===b, ajV:v=>v.primary};
vm.runInNewContext(fs.readFileSync(__dirname+'/root.js','utf8'),ctx);
function rebuild(n,f) {
  if (!n) return 0;
  const [_,l,id,v,r,h]=n;
  return [0,l,id,f(id,v),r,h];
}
function tree(lo,hi) {
  if(lo===hi)return 0;
  const k=lo+((hi-lo)>>1),l=tree(lo,k),r=tree(k+1,hi);
  return [0,l,k,{primary:k,error:k%5===0,warning:k%7===0},r,1+Math.max(l[5]||0,r[5]||0)];
}
function update(t,key) {
  if(key===t[2])return rebuild(t,(k,v)=>({primary:v.primary===k?k+1:k,error:!v.error,warning:!v.warning}));
  const copy=t.slice(),side=key<t[2]?1:4;
  copy[side]=update(t[side],key);
  return copy;
}
function oracle(t,out=[[],[]]) {
  if(t){
    oracle(t[4],out);
    const v=t[3];
    if(v.primary===t[2]){
      if(v.error)out[0].push(t[2]);
      if(v.warning)out[1].push(t[2]);
    }
    oracle(t[1],out);
  }
  return out;
}
function flatten(pair){
  return Array.from(pair,x=>{const out=[];for(;x;x=x[2])out.push(x[1]);return out});
}
function ask(t){
  ctx.__diag37={built:0,shared:0,cons:0,emit:0};
  const result=ctx.diagnosticRoot37(t);
  assert.deepEqual(flatten(result),oracle(t));
  return result;
}
ask(0);
let t=tree(1,1025);
const initial=ask(t),old=t;
assert.equal(ctx.__diag37.built,1024);
for(let i=0;i<256;i++){
  t=update(t,1+(i*251)%1024);
  const ans=ask(t);
  assert(ctx.__diag37.built<=11);
  const clean=ask(t);
  assert.equal(clean[0],ans[0]);assert.equal(clean[1],ans[1]);
  assert.deepEqual(ctx.__diag37,{built:0,shared:1,cons:0,emit:0});
}
assert.deepEqual(flatten(initial),oracle(old));ask(old);
console.log('256 updates and clean demands, old version and empty map passed');
// A late change in the emitted list can force the entire prefix to be copied.
function dense(t){
  if(!t)return 0;
  return [0,dense(t[1]),t[2],{primary:t[2],error:true,warning:false},dense(t[4]),t[5]];
}
const all=dense(tree(1,1025));ask(all);
ask(update(all,1));
assert.equal(ctx.__diag37.cons,1023);
console.log('dense change to smallest ID',ctx.__diag37);
