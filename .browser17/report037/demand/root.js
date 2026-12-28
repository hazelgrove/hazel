// The compiled CD map is immutable [tag,left,id,info,right,height].
// Keep an ordered sparse tree for each kind. Do not flatten the info map.
var diagCache37=new WeakMap(), emptySummary37=[0,0];
function diagnosticRoot37(map){
  var counts=globalThis.__diag37;
  function branch(left,id,right){
    if(!id && (!left||!right))return left||right;
    return {left,id,right};
  }
  function build(t){
    if(!t)return emptySummary37;
    var hit=diagCache37.get(t);
    if(hit){if(counts)counts.shared++;return hit}
    if(t.length!==6||t[0]!==0)throw Error("unexpected info map");
    if(counts)counts.built++;
    var l=build(t[1]),rgt=build(t[4]),id=t[2],item=t[3];
    var error=ayb(item)&&r(H,id,ajV(item));
    var warning=aST(item)&&r(H,id,ajV(item));
    var value=[branch(l[0],error?id:0,rgt[0]),branch(l[1],warning?id:0,rgt[1])];
    diagCache37.set(t,value);
    return value;
  }
  // Map.fold visits ascending keys and each diagnostic is prepended.
  // Reuse only a list whose continuation is physically unchanged.
  function emit(t,tail){
    if(!t)return tail;
    if(t.tail===tail)return t.list;
    if(counts)counts.emit++;
    var acc=emit(t.left,tail);
    if(t.id){acc=[0,t.id,acc];if(counts)counts.cons++}
    t.tail=tail;
    return t.list=emit(t.right,acc);
  }
  var tree=build(map);
  return [emit(tree[0],0),emit(tree[1],0)];
}
