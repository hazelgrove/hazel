import test from "node:test";
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {runInNewContext} from "node:vm";

// Exercise the same runtime literal that HazelJit emits, in an isolated realm.
const source = readFileSync(new URL("../../language/dynamics/HazelJit.re", import.meta.url), "utf8")
  .match(/module Runtime = \{\s*let source = \{\|([\s\S]*?)\|\};/)[1];

function fixture(devices, clock = performance) {
  const runtime = runInNewContext(source, {performance:clock});
  const batches = [];
  const install = (f, name) => runtime.bindSurface(f, Object.assign(
    effects => devices ? effects.forEach(f => f()) : batches.push(effects),
    {bindings: () => devices ? devices.get(name) ?? null : undefined}
  ));
  return {batches, runtime, install, ...runtime.b};
}

test("only a host can bind a callback and it cannot be reinstalled by a program", () => {
  const {runtime, install, bind, host, call, pure} = fixture();
  assert.throws(() => runtime.bindSurface(pure, {}), /unavailable graphics/);
  assert.throws(() => runtime.stageJS(call([{}, "install", []])), /unsupported graphics/);
  const respond = install(() => bind([host("Graphics"), h => call([h,"install",[]])]));
  const before = [runtime.fuel, runtime.deadline, runtime.depth];
  assert.throws(() => respond(0), /unsupported graphics/);
  assert.deepEqual([runtime.fuel, runtime.deadline, runtime.depth], before);
});

// Deliberately use a device unrelated to Three. The JIT must not know which
// objects, writable fields and unit-returning methods a host will publish.
function player() {
  const log = [];
  const devices = new Map();
  const {runtime, install, host, bind, pure, call} = fixture(devices);
  const {field, set} = runtime.b;
  const callbacks = [];
  for (const name of ["first","second"]) {
    const target = {speed:1, min:1, max:4, play(song) { log.push([name,song,this.speed]); }};
    const positive = n => Number.isFinite(n) && n > 0;
    const resource = {target, fields:{speed:positive,min:positive,max:positive},
      methods:{play:[x => typeof x === "string"]},
      valid:p => (p.min ?? target.min) <= (p.max ?? target.max)};
    devices.set(name, {Player:resource});
    callbacks.push(install(action => action,name));
  }
  function withPlayer(f) { return bind([host("Player"), f]); }
  const speed = n => withPlayer(h => set([field([h,"speed"]),n]));
  const play = song => withPlayer(h => call([h,"play",song]));
  const seq = (a,b) => bind([a,() => b]);
  const current = name => devices.get(name).Player.target;
  return {runtime,log,devices,callbacks,current,withPlayer,speed,play,seq,host,pure,call,field,set};
}

test("each callback stages checked writes and calls against its own devices", () => {
  const {log,callbacks:[a,b],current,speed,play,seq,pure} = player();
  assert.equal(a(seq(speed(2),seq(play("one"),pure(7)))),7);
  b(play("two"));
  assert.deepEqual(log,[["first","one",2],["second","two",1]]);
  assert.equal(current("first").speed,2);
  assert.equal(current("second").speed,1);
});

test("a later invalid call or setting rolls back the whole batch", () => {
  const {log,callbacks:[run],current,withPlayer,speed,play,seq,host,call,set,field} = player();
  for (const bad of [host("window"),host("__proto__"),speed(Infinity),speed("1"),play(3),
      withPlayer(h=>call([h,"constructor",[]])),withPlayer(h=>call([h,"play",["x",1]])),
      withPlayer(h=>set([field([h,"__proto__"]),2])),withPlayer(h=>set([field([h,"min"]),5]))]) {
    assert.throws(()=>run(seq(speed(2),seq(play("one"),bad))), /graphics|host/);
    assert.equal(current("first").speed,1);
    assert.deepEqual(log,[]);
  }
});

test("host objects and fields expire at the callback boundary", () => {
  const {runtime,devices,callbacks:[a,b],withPlayer,pure,speed,call,field,set} = player();
  const old = a(withPlayer(pure));
  const cell = a(withPlayer(h => pure(field([h,"speed"]))));
  for (const run of [a,b]) {
    assert.throws(()=>run(call([old,"play","late"])),/unsupported/);
    assert.throws(()=>run(set([cell,3])),/host field/);
  }
  assert.throws(()=>runtime.stageJS(speed(5)),/unknown graphics host/);
  devices.delete("first");
  assert.equal(a(speed(5)),undefined);
});

function surfaces() {
  const {install, bind, host, call, pure, batches} = fixture();
  const op = (name, args) => bind([host("Graphics"), h => call([h,name,args])]);
  const seq = (a,b) => bind([a, () => b]);
  const mount = () => install(action => action);
  return {a:mount(), b:mount(), op, bind, pure, batches, seq};
}

test("local slots are private to one installation and revert on failure", () => {
  const {a,b,op,seq,batches} = surfaces();
  const read = op("readSlot", ["focus","default"]);
  const write = value => op("writeSlot", ["focus",value]);
  assert.equal(a(seq(write("leaf"), read)), "leaf");
  assert.equal(b(read), "default");
  assert.throws(() => a(seq(write("root"), seq(op("select","root"), op("check",false)))), /invariant/);
  assert.equal(a(read), "leaf");
  assert.equal(batches.length, 0);
  a(seq(write(null), op("select","root")));
  assert.equal(a(read), null);
  assert.equal(batches[0][0].id, "root");
});

test("index lookup is local, bounded and scoped to the current callback", () => {
  const {a,b,op,seq,bind,pure} = surfaces();
  const batch = (...keys) => ["byId",keys.reduceRight((t,id) => ({h:{id,value:id+"!"},t}), null)];
  const size = op("indexSize","byId");
  const find = op("indexFind","byId");
  const add = (...ids) => op("indexAdd",batch(...ids));
  const init = op("newIndex",batch("base"));
  assert.equal(a(seq(init,size)),1);
  assert.throws(() => b(size), /unknown graphics index/);
  assert.equal(a(seq(add("child"),bind([find,lookup=>pure(lookup("child").h)]))),"child!");
  assert.equal(a(bind([find,lookup=>pure(lookup("missing"))])),null);
  assert.throws(()=>a(find)("child"), /expired/);
  const values = op("indexValues","byId");
  const at = i => bind([values,v=>pure(v.at(i))]);
  assert.equal(a(at(1)),"child!");
  assert.throws(()=>a(values).at(0), /expired/);
  assert.throws(()=>a(at(-1)), /offset/);
  assert.throws(()=>a(seq(add("transient"),at(3))), /offset/);
  assert.equal(a(values).count,2);
  assert.equal(a(seq(add("permanent"),at(2))),"permanent!");
  a(seq(init,add("child")));
  assert.throws(()=>a(add("new","child")), /duplicate/);
  assert.equal(a(size),2);
  assert.throws(()=>a(seq(init,op("check",false))), /invariant/);
  assert.equal(a(size),2);
  assert.throws(()=>a(op("newIndex",batch(...Array.from({length:16385},(_,i)=>String(i))))), /capacity/);
  assert.equal(a(size),2);
  assert.equal(a(seq(init,size)),1);
});

test("host conversions use JavaScript syntax without coercing references", () => {
  const {js_number, js_string} = fixture().runtime.b;
  assert.equal(js_string(-0), "0");
  assert.equal(js_string(0.00000001), "1e-8");
  assert.equal(js_number("0xff"), 255);
  assert.ok(Number.isNaN(js_number("3.2px")));
  assert.throws(() => js_string({}), /expected a number/);
  assert.throws(() => js_number([]), /expected a string/);
});

test("callback data uses the compiler's escaping for reserved tuple labels", () => {
  const {install, pure} = fixture();
  const send = install(pure);
  const value = {length:42, "$l":9, ["__proto__"]:5, "01":2, c:"a component"};
  const row = send({c:"Rows", v:{h:value,t:null}}).v.h;
  assert.equal(row.length,5);
  assert.deepEqual([...row.$l], ["$length","$$l","$__proto__","$01","c"]);
  assert.deepEqual([...row], [42,9,5,2,"a component"]);
  assert.equal(row.$length,42);
  assert.equal(row.$__proto__,5);
  assert.equal(row.$$l,9);
  assert.equal(send(row),row);
  assert.throws(() => send({method:()=>1}), /callback data/);
});
test("construct and get stage only granted resources and subobjects", () => {
  const events = [];
  class Shelf {
    constructor(name) {
      events.push("new " + name);
      this.items = {put: item => events.push(item.count)};
    }
  }
  class Book {}
  const bindings = {
    Shelf:{factory:{ctor:Shelf, args:[x => typeof x === "string"], limit:1, grant:{
      reads:{items:{methods:{put:["book"]}}}
    }}},
    Book:{factory:{ctor:Book, args:[], limit:1, grant:{kind:"book", fields:{count:Number.isInteger}}}},
    Dummy:{target:{}}
  };
  const {install,host,construct,bind,field,get,set,call,pure} = fixture(new Map([["library",bindings]]));
  const send = install(cmd => cmd, "library");
  const make = (name,args) => bind([host(name), ctor => construct([ctor,args])]);
  const shelf = f => bind([make("Shelf","books"), h => bind([get(field([h,"items"])), f])]);
  const put = (items,book) => call([items,"put",book]);
  const book = make("Book",[]);
  const build = shelf(items => bind([book, b =>
    bind([set([field([b,"count"]),3]), () => put(items,b)])]));
  send(build);
  assert.deepEqual(events, ["new books",3]);
  const expired = send(book);
  const oldItems = send(shelf(pure));
  events.length = 0;
  for (const invalid of [
    make("Dummy",[]), make("Shelf",3), make("Book",["unexpected"]),
    bind([book, () => book]),
    bind([book, b => get(field([b,"constructor"]))]),
    bind([book, b => put(oldItems,b)]),
    bind([book, b => set([field([b,"count"]),Infinity])]),
    shelf(items => put(items, expired)),
    shelf(items => put(items, {kind:"book",count:2})),
    shelf(items => put(items,items)),
    bind([build, () => host("window")])
  ]) assert.throws(() => send(invalid), /graphics|host/);
  assert.deepEqual(events, []);
});

test("continuations require a driver grant and a tagged follow-up event", () => {
  const devices = new Map([["ordinary",{}],["phased",{continuations:true}]]);
  const {install,pure,runtime} = fixture(devices);
  const reply = {c:"Continue",v:{c:"Step"}};
  assert.equal(install(() => pure(reply), "ordinary")(0), reply);
  const tuple = runtime.tup(["Continue",1], ["c","v"]);
  assert.equal(install(() => pure(tuple), "phased")(0), tuple);
  const invalid = install(() => pure({c:"Continue",v:tuple}),"phased");
  assert.throws(() => invalid(0), /expected surface event/);
});

test("each committed phase can observe the preceding phase's effects and slots", () => {
  const log = [];
  const devices = new Map([["audio",{
    continuations:true,
    Queue:{target:{append:s=>log.push(s)}, methods:{append:[s=>typeof s === "string"]}}
  }]]);
  const {install,pure,bind,call,host} = fixture(devices);
  const local = (op,args) => bind([host("Graphics"),h=>call([h,op,args])]);
  const respond = install(event => {
    if (event.c === "Read") {
      assert.deepEqual(log,["song"]);
      return local("readSlot",["track",0]);
    }
    if (event.c === "Play") return bind([host("Queue"), h =>
      bind([call([h,"append",event.v]), () => pure({c:"Continue",v:{c:"Read"}})])]);
    return bind([local("writeSlot",["track",7]), () => pure({c:"Continue",v:{c:"Play",v:"song"}})]);
  },"audio");
  assert.equal(respond({c:"Start"}),7);
});

test("continuations expire capabilities, stop on disposal and reject unbounded loops", () => {
  const devices = new Map([["audio",{
    continuations:true,
    Queue:{target:{close:()=>devices.delete("audio")}, methods:{close:[]}}
  }]]);
  const {install,pure,bind,host,call} = fixture(devices);
  const again = e => pure({c:"Continue",v:e});
  const stale = install(e => e.c === "Start"
    ? bind([host("Queue"),h=>again({c:"Use",v:h})])
    : call([e.v,"close",[]]), "audio");
  assert.throws(() => stale({c:"Start"}), /unsupported/);
  let count = 0;
  const loop = install(e => {
    count++;
    return again(e);
  },"audio");
  assert.throws(() => loop({c:"Cycle"}), /continuation limit/);
  assert.equal(count,3);
  const dispose = install(e => {
    assert.equal(e.c,"Close");
    return bind([host("Queue"), h => bind([call([h,"close",[]]), () => again({c:"Late"})])]);
  },"audio");
  assert.equal(dispose({c:"Close"}),undefined);
});

test("a continuation budget depends only on the initial event and expires after the chain", () => {
  const devices = new Map([["bounded",{continuations:{Start:4,Step:1}}]]);
  const {install,pure} = fixture(devices);
  const reply = n => ({c:"Continue",v:{c:"Step",v:n}});
  const run = install(e => pure(e.v ? reply(e.v-1) : "complete"),"bounded");
  assert.equal(run({c:"Start",v:4}),"complete");
  assert.throws(() => run({c:"Start",v:5}),/continuation limit/);
  assert.throws(() => run({c:"Step",v:2}),/continuation limit/);
  assert.deepEqual(run({c:"toString",v:3}),reply(2));
});

test("an opted-in build or sync can retry a small timed-out phase without publishing it twice", () => {
  const log = [];
  const device = {continuations:{Build:1,Sync:2,Other:1}, retryEvents:{Build:true,Sync:true},
    Log:{target:{record:n=>log.push(n)}, methods:{record:[Number.isInteger]}}};
  const {install,runtime,bind,pure,host,call} = fixture(new Map([["surface",device]]));
  const op = (name,args) => bind([host("Graphics"), h => call([h,name,args])]);
  let runs = 0, starts = 0;
  const run = install(e => {
    if (e.c === "Build" || e.c === "Sync") {
      starts++;
      return pure({c:"Continue",v:{c:"Append"}});
    }
    return bind([op("readSlot",["n",0]), n =>
      bind([op("writeSlot",["n",n+1]), () =>
        bind([host("Log"), h => bind([call([h,"record",n]), () => {
          if (++runs === 1) runtime.out();
          return pure(n);
        }])])])]);
  },"surface");
  for (const [tag,value] of [["Build",0],["Sync",1]]) {
    runs = 0;
    assert.equal(run({c:tag}),value);
    assert.equal(starts,value+1);
    assert.equal(runs,2);
    assert.deepEqual(log,value ? [0,1] : [0]);
  }
  for (const [tag,fuel,attempts] of [["Build",50000000,2],["Other",50000000,1],
                                    ["Build",-1,1],["Build",1000,1]]) {
    let calls = 0;
    const fail = install(() => { calls++; runtime.fuel = fuel; runtime.out(); },"surface");
    assert.throws(() => fail({c:tag}),/step limit/);
    assert.equal(calls,attempts);
  }
});

test("a stalled paint retries without advancing the camera twice", () => {
  const log = [];
  const device = {continuations:{Tick:1}, retryEvents:{Tick:true},
    Viewport:{target:{advance:() => log.push("advance"), paint:() => log.push("paint")},
      methods:{advance:[],paint:[]}}};
  let now = 0, paints = 0;
  const {install,bind,pure,host,call} = fixture(new Map([["view",device]]), {now:() => now});
  const run = install(event => bind([host("Viewport"), view => {
    if (event.c === "Tick") return bind([call([view,"advance",[]]), () =>
      pure({c:"Continue",v:{c:"Paint"}})]);
    return bind([call([view,"paint",[]]), () => {
      // Cross the phase deadline after staging a draw but before committing.
      if (++paints === 1) now += 60;
      return pure("done");
    }]);
  }]), "view");
  assert.equal(run({c:"Tick"}), "done");
  assert.equal(paints, 2);
  assert.deepEqual(log, ["advance", "paint"]);
});
