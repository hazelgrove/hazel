import assert from "node:assert/strict";
import test from "node:test";
import {readFileSync} from "node:fs";
import {runInNewContext} from "node:vm";
// Exercise the bulk primitives with independent fixture grants.
const positions = {width:3,accept:10000,format:Float32Array,kind:"xyz"};
const colors = {width:3,format:Float32Array,kind:"xyz",accept:100};
const targets = {width:1,kind:"ids",accept:{textLimit:1024}};
const indices = {width:3,ref:0,format:Uint32Array,kind:"indices"};

const mesh = (limit,vertices,faces) => [
  {limit,batch:65536,columns:vertices},
  {limit:2*limit,relative:{table:0,factor:2},columns:faces}
];
const stream = () => ({columns:{kind:"model",stream:true,limit:2,
  schema:mesh(300000,{positions,colors},{indices,targets})}});
const markers = {columns:{kind:"shape",limit:128,
  schema:mesh(512,{positions:{...positions,kind:"local_xyz"}},
    {indices:{...indices,format:Uint16Array,kind:"local_indices"}})}};
const outline = {columns:{kind:"path",limit:1,
  schema:[{min:3,limit:2048,columns:{positions:{...positions,kind:"path_xyz"}}}]}};

const source = readFileSync(new URL("../../language/dynamics/HazelJit.re", import.meta.url),"utf8")
  .match(/module Runtime = \{\s*let source = \{\|([\s\S]*?)\|\};/)[1];
const list = xs => xs.reduceRight((t,h) => ({h,t}), null);
const layout = {positions:["x","y","z"],colors:["red","green","blue"],
  indices:["a","b","c_index"],targets:"owner"};
const vertices = [0,1,2].map(x => ({x,y:0,z:0,red:0.2158605,green:1.65,blue:0.007}));
const part = (a,owner="B1",rows=vertices) => [list(rows),list([{owner,a,b:a+1,c_index:a+2}])];

function fixture() {
  // These tests exercise validation and rollback. Scheduler delays must
  // not preempt the invalid row. graphics.test.mjs tests timeouts.
  const runtime = runInNewContext(source,{performance:{now:()=>0}});
  const {bind,call,host} = runtime.b;
  let result, action;
  const save = data => { result=data; };
  const devices = {Upload:stream(), Markers:markers, Outline:outline,
    Collector:{target:{model:save,shape:save,path:save},
      methods:{model:["model"],shape:["shape"],path:["path"]}}};
  const execute = runtime.bindSurface(()=>action,Object.assign(
    effects=>effects.forEach(f=>f()),{bindings:()=>devices}));
  const invoke = (name,method,args) => bind([host(name),h=>call([h,method,args])]);
  const collect = (cmd,kind) => bind([cmd,columns=>invoke("Collector",kind,columns)]);
  return {
    append:(args,plan=layout)=>invoke("Upload","append",[plan,...args]),
    finish:collect(invoke("Upload","finish",[]),"model"),
    marker:args=>collect(invoke("Markers","pack",[layout,...args]),"shape"),
    outline:rows=>collect(invoke("Outline","pack",[layout,list(rows)]),"path"),
    run(...commands) {
      action=commands.reduceRight((tail,cmd)=>bind([cmd,()=>tail]));
      execute(0);
      return result;
    }
  };
}

test("mesh ranges and owners survive appends and failed transactions", () => {
  const {run,append,finish}=fixture();
  assert.throws(()=>run(finish),/incomplete/);
  run(append(part(0)));
  assert.throws(()=>run(append(part(3)),append(part(3))),/field/);
  assert.throws(()=>run(append(part(3)),finish,finish),/closed/);
  run(append(part(3,"N42")),append(part(6,"B2")));
  const body=run(finish);
  assert.deepEqual([...body.targets],["B1","N42","B2"]);
  assert.deepEqual([...body.indices],[0,1,2,3,4,5,6,7,8]);
  assert.equal(body.positions.length,27);
  assert.equal(body.colors[1],Math.fround(1.65));
  assert.throws(()=>run(append(part(9))),/closed/);
});

test("an editable projection orders components but cannot widen a grant or select inherited data", () => {
  const {run,append,finish}=fixture();
  for (const positions of [["x"],["x","y",null],["x","y","length"]]) {
    assert.throws(()=>run(append(part(0),{...layout,positions})),/bulk/);
  }
  const inherited=vertices.map(v=>Object.create(v));
  assert.throws(()=>run(append(part(0,"B",inherited))),/field/);
  run(append(part(0),{...layout,positions:["z","y","x"],indices:["a","c_index","b"]}));
  const data=run(finish);
  assert.deepEqual([...data.positions],[0,0,0,0,0,1,0,0,2]);
  assert.deepEqual([...data.indices],[0,2,1]);
});

test("invalid batches are rejected before native geometry is published", () => {
  const {run,append,marker,outline}=fixture();
  for (const args of [part(-1),part(1),part(0,""),part(0,{},vertices),
    part(0,"B",vertices.map(v=>({...v,red:NaN}))),[list(vertices),null]]) {
    assert.throws(()=>run(append(args)),/bulk/);
  }
  assert.throws(()=>run(append(part(0)),append(part(3)),append(part(6))),/capacity/);
  assert.throws(()=>run(marker(part(0,"",Array(513).fill(vertices[0])))),/row count/);
  assert.throws(()=>run(marker(part(0,"",vertices.map(v=>({...v,x:Infinity}))))),/field/);
  assert.throws(()=>run(outline(vertices.slice(1))),/missing/);
  assert.throws(()=>run(outline(Array(2049).fill(vertices[0]))),/row count/);
  assert.equal(run(outline(vertices)).positions.length,9);
  const local=run(marker(part(0,"")));
  assert.ok(local.indices instanceof Uint16Array);
  assert.equal(local.targets,undefined);
});
