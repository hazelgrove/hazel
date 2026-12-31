/* Ported from #2817 (trial/694-view-jit) in Stdlib style: polymorphic comparison throughout, as FastParse does */
open Poly;

/* hazel-jit (^ticket(694); Matthew, 2026-11-05 and 06: "Reason code (hazel-jit let's call this component and code for it)
   compile some hazel ast into a mostly-equivalent JS code and call that instead"): an elaborated Hazel term compiled to the
   source text of a JavaScript function, for the best case of how much faster JS could run some Hazel code. Its numbers are
   Hazel's (^ticket(756)): Int and Nat exact, Float a double; SInt arithmetic and Nat subtraction stop the run (see Runtime). A form it does not compile raises
   Unsupported(reason), and the caller runs the term on the interpreter as before.

   Values in JS:
     Int, Nat               exact, as the interpreter's Bigint (^ticket(757)): a JS number while it is a safe integer
                            (|n| <= 2^53 - 1), a BigInt past that, every result normalized, so === still compares
     SInt                   as an Int; its arithmetic is not compiled, as an SInt here is an OCaml int (Runtime)
     Float                  a JS number
     Bool, String           a JS boolean, a JS string
     a tuple                a JS array of its components; a labeled component is also a property of the array, by its label,
                            and the labels by index are its $l (Runtime's tup)
     a list                 null for [], {h, t} for a cons, so :: is O(1)
     a constructor          {c: name} or {c: name, v: payload}
     a function             a JS function of one argument (a tuple argument is an array)

   The code is expressions all the way down: a let's (or a match's) bindings are assigned, in a comma expression, to
   variables declared at the top of the enclosing JS function, so no closure is made for a let. Every binding gets a JS
   name of its own (x$12), so shadowing and the hoisting cannot clash. A free variable is the builtins' (the environment
   given): an OCaml builtin is the runtime's JS version of it, by name; a builtin written in Hazel (List.map, say) is
   compiled once, as a definition before the program's code. */

/* (^ticket(760); Matthew and Cyrus, 2026-11-13: "for the output of hazel-jit, we should continue to avoid translating code
   with holes, and we should exclude "stepper functions"") What hazel-jit leaves to the interpreter, by rule, not by gap:
     - code with a hole: an empty hole, a multihole, a dynamic error hole, invalid text (Unsupported "a hole"); the
       interpreter evaluates around holes, and its indeterminate results are the point of them; and a type with a hole
       written in it, ? (Unsupported "a type hole"; no_type_hole, below);
     - the stepper's filters, hide/eval/pause/debug P in e, which say which steps the stepper shows (Unsupported "a stepper
       filter"), and anything the stepper shows: the stepper evaluates by the interpreter's own steps (StepperView), and a
       livelit in a probe drawer's stepper over one of its samples is drawn by the interpreter, never from a compiled
       run's answer (LivelitProj.draw_answer ~stepping);
     - an operation the interpreter stops at with an error (Runtime.invalid, ^ticket(759)), undefined where a run reaches
       it (Runtime.indet, ^ticket(761)), and a run past its budget (Runtime.out, ^ticket(763)): the compiled run stops,
       and the interpreter's run is the answer.
   The rest of what it does not compile yet is a limit to overcome (^ticket(761)), each one Unsupported(reason) below. */
exception Unsupported(string);

let unsupported = reason => raise(Unsupported(reason));

/* (^ticket(760), found by ^ticket(756)'s sweep) A type with a hole written in it, ?, is a hole too: a cast through it
   can fail at run time with no static error, where the interpreter stops at the failed cast and compiled code, its
   types erased, runs on (Evaluator.Function's "Ascription around deferral": f([1.0, 2.0] : ?), f taking [Int], is
   [1.0 : Int, 2.0 : Int] to the interpreter; a Float and an Int are both a JS number here, so no check could tell). */
let no_type_hole = {
  /* Elaborated annotations share subtrees. A written hole depends only
     on the immutable type, even when a different definition uses it.
     Remember a successful check only after visiting every child. */
  let checked: ObjectTable.t(Typ.t, unit) = ObjectTable.create();
  (t: Typ.t) =>
    ignore(
      Typ.map_term(
        ~f_typ=
          (cont, ty) => {
            ObjectTable.find_or_add(checked, ty, () =>
              switch (Typ.term_of(ty)) {
              | Unknown(Hole(_)) => unsupported("a type hole")
              /* map_term traverses the children of every other form. */
              | _ => ignore(cont(ty): Typ.t)
              }
            );
            ty;
          },
        t,
      ): Typ.t,
    );
};

/* What a compiled term needs at run time, passed to the compiled function as $R (Runtime.source is its JS text). */
module Runtime = {
  let source = {|(() => {
/* Shared by the methods and the builtins, which are arrow functions with no $R of their own */
const invalid = err => { const e = new Error("hazel-jit: invalid operation: " + err); e.$invalid = err; throw e; };
const indet = what => { const e = new Error("hazel-jit: indeterminate: " + what); e.$indet = what; throw e; };
/* Integer arithmetic has one zero, even when JS multiplication left -0. */
const integerFloat = n => n === 0 ? 0 : Number(n);
const norm = r => r <= 9007199254740991n && r >= -9007199254740991n ? Number(r) : r;
/* a string's graphemes, as HazelString counts them (Intl.Segmenter, its reference) */
const graphemes = s => Array.from(new Intl.Segmenter(undefined, { granularity: "grapheme" }).segment(s), x => x.segment);
/* a pattern as a JS RegExp, global, with the u flag where it compiles with it, as HazelString has it */
const regexp = p => { try { return new RegExp(p, "gu"); } catch (e) { return new RegExp(p, "g"); } };
/* (^ticket(761)) a tuple: the array of its components, each labeled one also a property by its label (label_key), and
   its labels by index, null where unlabeled, kept on it as $l (not enumerable, and no label's key: label_key gives a
   label beginning with $ another $). Labels are read from $l, never from which property holds which value: in
   ("x", name = "x") two components hold the same value. */
const tup = (vs, ls) => { for (let i = 0; i < ls.length; i++) if (ls[i] !== null) vs[ls[i]] = vs[i];
  Object.defineProperty(vs, "$l", { value: ls, configurable: true }); return vs; };
const labels = t => Object.hasOwn(t, "$l") ? t.$l : t.map(() => null);
/* a label as a property key, and back, as HazelJit.label_key and label_of_key have them */
const key = l => l === "length" || l === "__proto__" || l[0] === "$" || /^[0-9]/.test(l) ? "$" + l : l;
const unkey = k => k.length > 1 && k[0] === "$" ? k.slice(1) : k;
const project = (t, lab) => {
  if (!Array.isArray(t) || !labels(t).includes(lab)) indet("a projection by " + lab);
  return t[lab];
};
/* A host binding is a capability, never a lookup on window. Its lifetime is one surface configuration. */
const graphics = Object.freeze(Object.create(null));
const callbacks = new WeakMap();
const cells = new WeakMap();
/* Host callbacks receive data in the same representation as a compiled
   literal. Keep tuples already returned by Hazel intact, including their
   labels. Only the two exact wire shapes denote variants and list cells. */
function fromHost(data) {
  if (typeof data === "function") invalid("expected callback data");
  if (!data || typeof data !== "object" || Array.isArray(data)) return data;
  const names = Object.keys(data);
  if (typeof data.c === "string" && names.every(k => k === "c" || k === "v"))
    return {c:data.c, v:fromHost(data.v)};
  if (names.length === 2 && Object.hasOwn(data,"h") && Object.hasOwn(data,"t"))
    return {h:fromHost(data.h), t:fromHost(data.t)};
  return tup(names.map(k => fromHost(data[k])), names.map(key));
}
/* Copy only checked data into a callback's pending batch. The browser supplies
   the destination at installation. A program cannot name a different surface. */
function surfaceEffect(method, args) {
  if (method === "select" && typeof args === "string") return {method, id:args};
  if (method === "requestDraw" && Array.isArray(args) && !args.length) return {method};
  invalid("unsupported graphics operation");
}
/* A surface keeps its own local values across calls. An invocation can
   read its own writes. Undo individual entries on failure instead of
   cloning a potentially large index for every pointer or frame event. */
const snapshots = new WeakMap();
// A trusted table fixes each output width, storage and predicate or reference.
// The program chooses source labels and component order, never a field on
// a native object. References are relative to this append's row range.
const streams = new WeakMap();
function writeRows(schema, data, args, undo) {
  if (!Array.isArray(args) || args.length !== schema.length + 1) invalid("wrong table count");
  const layout = args[0];
  const spans = [];
  schema.forEach(({limit, batch=limit, min=1, relative, columns},i) => {
    const offset = data.sizes[i];
    const room = relative ? spans[relative.table].count * relative.factor : limit;
    const cap = Math.min(batch, limit-offset, room);
    const fields = Object.entries(columns).map(([name,{width,accept,ref}]) => {
      const source = layout?.[name];
      const keys = width === 1 ? [source] : source;
      if (!Array.isArray(keys) || keys.length !== width) invalid("wrong bulk column width");
      const labels = [];
      for (let n = 0; n < width; n++) {
        const label = keys[n];
        if (typeof label !== "string" || !label.length || label.length > 128) invalid("invalid bulk label");
        labels.push(key(label));
      }
      const dst = data.values[name] ??= [];
      const before = dst.length;
      undo.push(() => { dst.length = before; });
      return {dst,keys:labels,accept,span:spans[ref]};
    });
    let count = 0;
    for (let p = args[i+1]; p !== null; p = p.t) {
      if (!p?.h || ++count > cap) invalid("invalid bulk row count");
      if (--R.fuel < 0 || (!(count % 1024) && performance.now() > R.deadline)) R.out();
      for (const {dst,keys,accept,span} of fields) for (const key of keys) {
        const v = Object.hasOwn(p.h,key) ? p.h[key] : undefined;
        if (span ? !(Number.isInteger(v) && v >= span.first && v < span.end)
            : typeof accept === "number" ? !Number.isFinite(v) || Math.abs(v) > accept
            : accept?.textLimit ? typeof v !== "string" || !v.length || v.length > accept.textLimit
            : !accept(v))
          invalid("invalid bulk field");
        dst.push(v);
      }
    }
    if (count < min) invalid("missing bulk rows");
    spans.push({first:offset, end:offset+count, count});
    undo.push(() => { data.sizes[i] = offset; });
    data.sizes[i] += count;
  });
}
function transaction(slots, indexes, effects, bindings) {
  /* A host lends only named methods and writable fields. A handle contains
     no object or property access and expires when its callback returns. */
  const resources = new WeakMap(), edits = new Map();
  const own = (o, k) => typeof k === "string" && o && Object.hasOwn(o, k) ? o[k] : undefined;
  const lend = resource => {
    if (!resource) invalid("unknown graphics host");
    const handle = Object.freeze(Object.create(null));
    resources.set(handle, resource);
    return handle;
  };
  const host = k => lend(own(bindings, k));
  const stage = action => {
    if (effects.length >= (bindings?.effectLimit === 2048 ? 2048 : 256)) invalid("graphics effect capacity exceeded");
    effects.push(action);
    return [];
  };
  const validate = () => {
    for (const [resource, changes] of edits)
      if (resource.valid && !resource.valid(changes)) invalid("invalid host settings");
  };
  // A validator accepts data. A kind accepts a capability issued in
  // this transaction. Resolve the latter only after its construction.
  const check = (rule, value) => {
    if (typeof rule === "string") {
      const grant = resources.get(value);
      if (grant?.kind === rule) return () => grant.target;
    } else if (typeof rule === "function" && rule(value)) return () => value;
    invalid("unsupported graphics argument");
  };
  const argsFor = (rules, args) => {
    const vs = Array.isArray(args) ? args : [args];
    if (!rules || rules.length !== vs.length) invalid("unsupported graphics operation");
    const inputs = rules.map((rule,i) => check(rule,vs[i]));
    return () => inputs.map(resolve => resolve());
  };
  const counts = new Map();
  const charge = (grant,limit,label) => {
    if (limit === undefined) return;
    const n = (counts.get(grant) ?? 0) + 1;
    if (n > limit) invalid(label + " capacity exceeded");
    counts.set(grant,n);
  };
  const construct = (handle, args) => {
    const spec = resources.get(handle)?.factory;
    if (!spec) invalid("unsupported graphics constructor");
    charge(spec,spec.limit,"graphics constructor");
    const values = argsFor(spec.args,args);
    const instance = {...spec.grant};
    stage(() => { instance.target = Reflect.construct(spec.ctor, values()); });
    return lend(instance);
  };
  const access = cell => {
    if (!cells.has(cell)) invalid("unsupported host cell");
    const [handle,k] = cells.get(cell);
    const resource = resources.get(handle);
    if (!resource) invalid("unsupported host field");
    return [resource,k];
  };
  const get = cell => {
    const [resource,k] = access(cell);
    const grant = own(resource.reads,k);
    if (!grant) invalid("unsupported host field");
    // Only grant a named subobject, never the native value or its prototype.
    return lend({...grant, get target() { return resource.target[k]; }});
  };
  const set = (cell, value) => {
    const [resource,k] = access(cell);
    const resolve = check(own(resource.fields,k),value);
    if (!edits.has(resource)) edits.set(resource, Object.create(null));
    edits.get(resource)[k] = value;
    return stage(() => { resource.target[k] = resolve(); });
  };
  // A single-use pack is local. Only an explicit stream grant permits
  // accumulation across callbacks. Seal once to publish opaque columns.
  const bulk = (grant, op, args) => {
    const {schema,stream,kind,limit} = grant;
    const data = streams.get(grant) ?? {sizes:schema.map(()=>0), values:Object.create(null)};
    if (data.sealed) invalid("closed bulk stream");
    charge(grant,limit,"bulk operation");
    if (stream && op === "finish") {
      if (!data.sizes[0] || !Array.isArray(args) || args.length) invalid("incomplete bulk stream");
      data.sealed = true;
      undo.push(() => { data.sealed = false; });
    } else {
      if (op !== (stream ? "append" : "pack")) invalid("unknown bulk operation");
      writeRows(schema, data, args, undo);
      if (stream) {
        streams.set(grant,data);
        return [];
      }
    }
    const target = Object.create(null), reads = Object.create(null);
    for (const {columns} of schema) for (const [key,{kind,format}] of Object.entries(columns)) {
      // Native allocation belongs to the same validated commit as the
      // constructors that use it. No user callback can see a raw array.
      stage(() => { target[key] = format ? new format(data.values[key]) : data.values[key]; });
      reads[key] = {kind};
    }
    return lend({kind, target, reads});
  };
  const call = (handle,k,args) => {
    const resource = resources.get(handle);
    if (resource?.columns) return bulk(resource.columns,k,args);
    const rules = own(resource?.methods,k);
    const values = argsFor(rules,args);
    charge(rules,own(resource.limits,k),"graphics method");
    validate();
    return stage(() => resource.target[k](...values()));
  };
  const undo = [];
  let active = true;
  const name = k => {
    if (typeof k !== "string" || !k || k.length > 1024) invalid("invalid graphics key");
    return k;
  };
  const write = (table, k, v, capacity) => {
    const had = table.has(k), old = table.get(k);
    if (!had && table.size >= capacity) invalid("graphics capacity exceeded");
    snapshots.delete(table);
    undo.push(() => {
      snapshots.delete(table);
      if (had) table.set(k, old);
      else table.delete(k);
    });
    table.set(k, v);
  };
  const index = k => indexes.get(name(k)) || invalid("unknown graphics index");
  function invoke(method, args) {
    switch (method) {
      case "check":
        if (args !== true) invalid("graphics invariant failed");
        return [];
      case "readSlot":
      case "writeSlot": {
        if (!Array.isArray(args) || args.length !== 2) invalid("expected graphics slot and value");
        const k = name(args[0]);
        if (method === "readSlot") return slots.has(k) ? slots.get(k) : args[1];
        write(slots, k, args[1], 128);
        return [];
      }
      case "newIndex":
      case "indexAdd": {
        if (!Array.isArray(args) || args.length !== 2) invalid("expected graphics index and entries");
        const k = name(args[0]);
        if (method === "newIndex") write(indexes, k, new Map(), 16);
        const table = index(k);
        for (let p = args[1]; p !== null; p = p.t) {
          if (!p || !p.h || --R.fuel < 0) invalid("invalid graphics index entries");
          const id = name(p.h.id);
          if (table.has(id)) invalid("duplicate graphics key");
          write(table, id, p.h.value, 16384);
        }
        return [];
      }
      case "indexSize": return index(args).size;
      case "indexValues": {
        const table = index(args);
        const values = snapshots.get(table) ?? Array.from(table.values());
        snapshots.set(table, values);
        const at = i => {
          if (!active) invalid("expired graphics lookup");
          if (!Number.isInteger(i) || i < 0 || i >= values.length) invalid("invalid graphics index offset");
          return values[i];
        };
        return tup([values.length, at], ["count", "at"]);
      }
      case "indexFind": {
        const table = index(args);
        return id => {
          if (!active) invalid("expired graphics lookup");
          return table.has(id) ? {h:table.get(id), t:null} : null;
        };
      }
      default:
        return stage(surfaceEffect(method, args));
    }
  }
  return {invoke, host, construct, get, set, call, validate, close(commit) {
    active = false;
    if (!commit) while (undo.length) undo.pop()();
    undo.length = 0;
  }};
}
function runJS(cmd, scope) {
  const stack = [];
  for (;;) {
    if (--R.fuel < 0 || performance.now() > R.deadline) R.out();
    let value;
    switch (cmd.c) {
      case "%Pure": value = cmd.v; break;
      case "%Bind": stack.push(cmd.v[1]); cmd = cmd.v[0]; continue;
      case "%Host":
        if (cmd.v === "Graphics") value = graphics;
        else if (scope) value = scope.host(cmd.v);
        else invalid("unknown graphics host");
        break;
      case "%Construct":
        if (!scope) invalid("unsupported graphics constructor");
        value = scope.construct(cmd.v[0],cmd.v[1]);
        break;
      case "%Get":
        if (!scope) invalid("unsupported host cell");
        value = scope.get(cmd.v);
        break;
      case "%Set":
        if (!scope) invalid("unsupported host cell");
        value = scope.set(cmd.v[0],cmd.v[1]);
        break;
      case "%Call": {
        const [receiver, method, args] = cmd.v;
        if (scope) {
          value = receiver === graphics ? scope.invoke(method,args) : scope.call(receiver,method,args);
          break;
        }
        invalid("unsupported graphics operation");
      }
      default: invalid("unsupported host command");
    }
    if (!stack.length) return value;
    cmd = stack.pop()(value);
  }
}
const R = {
  stageJS(cmd) {
    return {v:runJS(cmd), commit() {}};
  },
  bindSurface(f, deliver) {
    if (typeof f !== "function" || typeof deliver !== "function" || typeof deliver.bindings !== "function")
      invalid("unavailable graphics surface");
    const slots = new Map(), indexes = new Map();
    /* A driver may grant follow-ups by initial event. Freeze that budget
       for the whole chain. Each phase owns one transaction and reacquires
       its devices, so disposal or replacement stops the chain. */
    return input => {
      let remaining, deadline, retries, retrying = false;
      for (let phase = 0; ;) {
        const devices = deliver.bindings();
        if (devices === null) return;
        if (!phase && !retrying) {
          const limits = devices?.continuations;
          const tag = input?.c;
          const count = limits === true ? 2 :
            limits && typeof tag === "string" && Object.hasOwn(limits,tag) ? limits[tag] : 0;
          remaining = Number.isSafeInteger(count) && count > 0 ? Math.min(count,6000) : 0;
          deadline = performance.now() + 10000;
          retries = remaining && typeof tag === "string" && devices?.retryEvents?.[tag] === true ? 3 : 0;
        } else if (performance.now() >= deadline) R.out();
        const effects = [];
        const tx = transaction(slots, indexes, effects, devices);
        let commit = false, next;
        const {fuel, deadline:outerDeadline, depth} = R;
        try {
          R.limit(50000000, 50);
          R.deadline = Math.min(R.deadline, deadline);
          // A continuation is already a compiled value, never host data.
          let answer;
          try {
            answer = runJS(f(phase ? input : fromHost(input)), tx);
          } catch (err) {
            // A cold compilation or GC pause can exhaust the clock on a
            // small phase. Only a replayable chain can retry uncommitted
            // work. The finally block rolls back before the next attempt.
            if (!retrying && retries && err?.$limit && R.fuel > 49900000 &&
                performance.now() < deadline) {
              retries--;
              retrying = true;
              continue;
            }
            throw err;
          }
          if ((phase || remaining) && !Array.isArray(answer) && answer?.c === "Continue") {
            if (!remaining) invalid("surface continuation limit");
            remaining--;
            next = answer.v;
            if (Array.isArray(next) || typeof next?.c !== "string") invalid("expected surface event");
          }
          tx.validate();
          devices?.observePhase?.(input, answer);
          commit = true;
          if (!next) return answer;
        } finally {
          tx.close(commit);
          Object.assign(R, {fuel, deadline:outerDeadline, depth});
          if (commit && effects.length) deliver(effects);
        }
        input = next;
        retrying = false;
        phase++;
      }
    };
  },
  append(a, b) { if (a === null) return b; const xs = []; for (let p = a; p !== null; p = p.t) xs.push(p.h);
    let r = b; for (let i = xs.length - 1; i >= 0; i--) r = {h: xs[i], t: r}; return r; },
  tup,
  /* (^ticket(761); the slides' check, CI run 44184122601) e.k, as Transition's Dot: a tuple's component; through a list,
     each element's (a table's column, t.get_acne in the b2t2 examples), so a list of rows gives a list; anything else, the
     interpreter's projection is stuck */
  dot(t, k) {
    if (Array.isArray(t)) return t[k];
    if (t === null) return null;
    if (typeof t === "object" && "h" in t) { const xs = []; for (let p = t; p !== null; p = p.t) xs.push(this.dot(p.h, k));
      let r = null; for (let i = xs.length - 1; i >= 0; i--) r = {h: xs[i], t: r}; return r; }
    this.indet("a projection by " + k);
  },
  labels,
  /* (^ticket(761)) a tuple extended, e1 ... e2, as LabeledTuple.extension: e1's components in order, a label e2 also has
     taking e2's value; then e2's unlabeled components and its labels e1 lacks. Not tuples: the interpreter's is stuck. */
  ext(a, b) {
    if (!Array.isArray(a) || !Array.isArray(b)) this.indet("a tuple extension of something not a tuple");
    const la = labels(a), lb = labels(b), by = new Map(), vs = [], ls = [];
    lb.forEach((l, i) => { if (l !== null) by.set(l, b[i]); });
    la.forEach((l, i) => { vs.push(l !== null && by.has(l) ? by.get(l) : a[i]); ls.push(l); });
    lb.forEach((l, i) => { if (l === null || !la.includes(l)) { vs.push(b[i]); ls.push(l); } });
    return tup(vs, ls);
  },
  eq(a, b) {
    /* Atom.equal canonicalizes NaNs and distinguishes signed zero.
       Float-specific operators still use IEEE equality. */
    if (Object.is(a, b)) return true;
    if (a === null || b === null || typeof a !== "object" || typeof b !== "object") return false;
    if (Array.isArray(a)) { if (!Array.isArray(b) || a.length !== b.length) return false;
      for (let i = 0; i < a.length; i++) if (!this.eq(a[i], b[i])) return false; return true; }
    if ("c" in a) return ("c" in b) && a.c === b.c && this.eq(a.v, b.v);
    let p = a, q = b;
    while (p !== null && q !== null) { if (!this.eq(p.h, q.h)) return false; p = p.t; q = q.t; }
    return p === q;
  },
  nomatch(where) { throw new Error("hazel-jit: no pattern matched in " + where); },
  /* (^ticket(757)) Int and Nat, exact as the interpreter's Bigint: a JS number while it is a safe integer, a BigInt past
     that; each result normalized (inorm), so equal values are one value and === compares them. Measured in Node against
     plain numbers: fib x1.6, list walks x0.7-0.9, arithmetic-heavy updates x3.7 (plain BigInt: x4.1, x1.5, x9.6) */
  inorm: norm,
  iadd(a, b) { if (typeof a === "number" && typeof b === "number") { const r = a + b; if (r <= 9007199254740991 && r >= -9007199254740991) return r; } return this.inorm(BigInt(a) + BigInt(b)); },
  isub(a, b) { if (typeof a === "number" && typeof b === "number") { const r = a - b; if (r <= 9007199254740991 && r >= -9007199254740991) return r; } return this.inorm(BigInt(a) - BigInt(b)); },
  imul(a, b) { if (typeof a === "number" && typeof b === "number") { const r = a * b; if (r <= 9007199254740991 && r >= -9007199254740991) return r === 0 ? 0 : r; } return this.inorm(BigInt(a) * BigInt(b)); },
  ineg(a) { return typeof a === "number" ? (a === 0 ? 0 : -a) : this.inorm(-a); },
  /* toward zero, as Bigint's and BigInt's; (a - a % b) / b is exact where Math.trunc(a / b) rounds */
  idiv(a, b) { if (b === 0 || b === 0n) this.invalid("DivideByZero"); if (typeof a === "number" && typeof b === "number") return (a - a % b) / b || 0; return this.inorm(BigInt(a) / BigInt(b)); },
  ipow(a, b) { if (b < 0) this.invalid("NegativeExponent"); return this.inorm(BigInt(a) ** BigInt(b)); },
  /* An operation the interpreter stops at with an error (Error: Divide by Zero, a stuck term): the compiled run stops
     too, and its caller falls back to the interpreter, which makes the stuck term (^ticket(759)) */
  invalid,
  /* (^ticket(761)) undefined, reached: the interpreter's result is indeterminate there, so the compiled run stops and its
     caller falls back to the interpreter, as for an invalid operation. Not reached (List.head's empty case, on a list
     with a head), it costs nothing. */
  indet,
  /* SInt arithmetic is not compiled: on this base an SInt is an OCaml int, whose width is the platform's (31 bits under
     js_of_ocaml), and its operations wrap there, which JS's numbers can't follow. A compiled run that reaches one stops
     (reach), and the interpreter's run is the answer. */
  /* (^ticket(763); Cyrus, 2026-11-13: "We need a way to limit compiled hazel functions that diverge --- we need a step
     limit. esp if we continue to optimize by including certain jit-compiled hazel functions into the main thread") Each
     compiled function counts its call (fuel, exact) and every 16384 calls reads the clock (deadline): a run past either
     throws, and its caller falls back to the interpreter. None by default; a caller sets a budget for one run (limit) and
     takes it off after (unlimit). The separate depth check also covers endless recursion. */
  /* A recursive call can exhaust the host stack before the fuel check
     expires. Fall back to the interpreter with room left for unwinding. */
  depth: 0,
  fuel: Number.MAX_SAFE_INTEGER,
  deadline: Infinity,
  limit(fuel, ms) { this.fuel = fuel; this.deadline = ms === null ? Infinity : performance.now() + ms; },
  unlimit() { this.fuel = Number.MAX_SAFE_INTEGER; this.deadline = Infinity; },
  out() { const e = new Error(this.fuel < 0 ? "hazel-jit: step limit (the run's calls)" : "hazel-jit: step limit (the run's time)"); e.$limit = true; throw e; },
  reach(why) { throw new Error("hazel-jit: not compiled, and reached: " + why); },
  missing(why) { const f = () => { throw new Error("hazel-jit: not compiled: " + why); }; f.$missing = why; return f; },
  fn(f, k, e) { f.$k = k; f.$e = e; return f; },
  b: {
    bind: v => ({c: "%Bind", v}),
    host: v => ({c: "%Host", v}),
    call: v => ({c: "%Call", v}),
    construct: v => ({c: "%Construct", v}),
    get: v => ({c: "%Get", v}),
    field: ([receiver,k]) => {
      const cell = Object.freeze(Object.create(null));
      cells.set(cell, [receiver,k]);
      return cell;
    },
    set: v => ({c:"%Set", v}),
    js_string: n => typeof n === "number" ? String(n) : invalid("expected a number"),
    js_number: s => typeof s === "string" ? Number(s) : invalid("expected a string"),
    callback: f => {
      if (typeof f !== "function") invalid("expected callback");
      const handle = Object.create(null);
      callbacks.set(handle, f);
      return handle;
    },
    pure: v => ({ c: "%Pure", v }),
    /* (^ticket(722)) %splice_value((model, id)): the value inside the model's SpliceRef((id, v)), found as the
       interpreter's BuiltinsADT.splice_value finds it, first in a walk from the root, left to right */
    "%splice_value": ([model, id]) => {
      const find = x => {
        if (x === null || typeof x !== "object") return undefined;
        if (Array.isArray(x)) { for (const y of x) { const r = find(y); if (r !== undefined) return r; } return undefined; }
        if ("c" in x) {
          if (x.c === "SpliceRef" && Array.isArray(x.v) && x.v[0] === id) return x.v[1];
          return "v" in x ? find(x.v) : undefined;
        }
        if ("h" in x) { for (let p = x; p !== null; p = p.t) { const r = find(p.h); if (r !== undefined) return r; } }
        return undefined;
      };
      const r = find(model);
      if (r === undefined) throw new Error("hazel-jit: %splice_value: no ref " + id);
      return r;
    },
    string_of_int: n => String(n), string_of_sint: n => String(n), string_of_nat: n => String(n),
    string_of_bool: b => String(b),
    float_of_int: integerFloat, float_of_sint: integerFloat, float_of_nat: integerFloat,
    int_of_float: f => { if (!Number.isFinite(f)) invalid("int_of_float"); const t = Math.trunc(f) || 0; return Number.isSafeInteger(t) ? t : BigInt(t); },
    int_of_sint: n => n,
    int_of_string: s => { let r; try { if (s.trim() === "") throw 0; r = BigInt(s); } catch (_) { invalid("InvalidOfString"); }
      return norm(r); },
    /* a plain decimal literal, where JS's Number and OCaml's float_of_string agree; any other text (empty, nan, hex,
       underscores, junk) stops the run, and the interpreter's float_of_string answers, InvalidOfString or a value */
    float_of_string: s => /^[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)([eE][+-]?[0-9]+)?$/.test(s) ? Number(s) : invalid("InvalidOfString"),
    /* (^ticket(761), found 11-16: s.length counted UTF-16 units, so string_length("\u{1F44B}") was 2 here and 1 in
       Hazel) a string's length, and string_sub's offsets, in graphemes, as HazelString has them (Intl.Segmenter, its
       reference); an ASCII string without a carriage return is its own graphemes, Unicode.length's fast path */
    string_length: s => /^[\x00-\x0c\x0e-\x7f]*$/.test(s) ? s.length : graphemes(s).length,
    string_sub: ([s, i, n]) => { const g = graphemes(s);
      if (typeof i === "bigint" || typeof n === "bigint" || i < 0 || n < 0 || i > g.length || n > g.length - i) invalid("IndexOutOfBounds");
      return g.slice(i, i + n).join(""); },
    /* a literal separator; the empty one splits into graphemes */
    string_split: ([sep, s]) => { const p = sep === "" ? graphemes(s) : s.split(sep);
      let r = null; for (let i = p.length - 1; i >= 0; i--) r = { h: p[i], t: r }; return r; },
    string_uppercase: s => s.toUpperCase(), string_lowercase: s => s.toLowerCase(),
    string_trim: s => s.trim(),
    /* (^ticket(761), the sweep's most frequent missing builtins) as HazelString has them: a pattern a JS RegExp with the
       u flag (without it where u will not compile), global; a string's offsets in grapheme clusters, by Intl.Segmenter */
    string_match: ([p, s]) => { const re = regexp(p); re.lastIndex = 0; return re.test(s); },
    string_replace: ([p, s, by]) => s.replace(regexp(p), by.split("$").join("$$")),
    string_search: ([p, s, start]) => {
      if (typeof start === "bigint" || start > 2147483647 || start < -2147483648) return -1;
      const g = graphemes(s), n = g.length, k = start < 0 ? 0 : start > n ? n : start;
      let u = 0; for (let i = 0; i < k; i++) u += g[i].length;
      const re = regexp(p); re.lastIndex = u; const m = re.exec(s);
      if (m === null) return -1;
      if (m.index <= 0) return 0;
      let acc = 0; for (let i = 0; i < n; i++) { acc += g[i].length; if (acc > m.index) return i; } return n;
    },
    string_join: ([sep, xs]) => { const a = []; for (let p = xs; p !== null; p = p.t) a.push(p.h); return a.join(sep); },
    string_escaped: s => {
      let out = "";
      for (const c of s) {
        const k = c.charCodeAt(0);
        out += c === "\\" ? "\\\\" : c === "\"" ? "\\\"" : c === "\n" ? "\\n" : c === "\t" ? "\\t" : c === "\r" ? "\\r" : c === "\b" ? "\\b"
          : (k < 0x20 || k === 0x7f) ? "\\" + String(k).padStart(3, "0") : c;
      }
      return out;
    },
    string_capitalize: s => { const g = graphemes(s); return g.length ? g[0].toUpperCase() + g.slice(1).join("") : s; },
    string_uncapitalize: s => { const g = graphemes(s); return g.length ? g[0].toLowerCase() + g.slice(1).join("") : s; },
    omit_all_labels: t => Array.isArray(t) ? Array.from(t) : t,
    /* (^ticket(761)) BuiltinsTupleOperations' label builtins: a tuple, then label literals ({lab: name}); a label the
       tuple lacks stops the run (the interpreter's projection is stuck there), as an invalid operation's does */
    project_labels: ([t, ...ls]) => ls.map(({ lab }) => project(t, lab)),
    select_labels: ([t, ...ls]) => tup(ls.map(({ lab }) => project(t, lab)),
      ls.map(({ lab }) => lab)),
    /* (^ticket(761)) from_lvs: a list of (label = String, value = v), as a tuple with those labels, in order
       (BuiltinsTupleOperations); one entry is a tuple of one, none the empty tuple */
    from_lvs: l => { const vs = [], ks = [];
      for (let p = l; p !== null; p = p.t) { const k = p.h.label; vs.push(p.h.value);
        ks.push(key(k)); }
      return tup(vs, ks); },
    /* (^ticket(761), found by the slides' check) to_lvs: a tuple's labeled entries as a list of (label = String,
       value = v), in order (BuiltinsTupleOperations); an unlabeled entry, or not a tuple, and the interpreter's is stuck */
    to_lvs: t => {
      if (!Array.isArray(t)) indet("to_lvs");
      const ls = labels(t);
      if (ls.some(l => l === null)) indet("to_lvs");
      let r = null;
      for (let i = t.length - 1; i >= 0; i--) { const name = unkey(ls[i]);
        const e = tup([name, t[i]], ["label", "value"]); r = { h: e, t: r }; }
      return r; },
    omit_labels: ([t, ...ls]) => { const drop = new Set(ls.map(({ lab }) => lab)), tl = labels(t), vs = [], out = [];
      t.forEach((v, i) => { if (tl[i] === null || !drop.has(tl[i])) { vs.push(v); out.push(tl[i]); } });
      return tup(vs, out); },
    /* the compare builtins (BuiltinsADT.of_atom_compare), Lt, Eq or Gt as Atom.compare_of_cls has them: Int, SInt, Nat by
       value (a number and a BigInt compare as they are); Float as OCaml's Float.compare, nan equal to itself and below
       every other float; String as String.compare, byte by byte in UTF-8, which is code point order */
    int_compare: ([a, b]) => ({ c: a < b ? "Lt" : a > b ? "Gt" : "Eq" }),
    sint_compare: ([a, b]) => ({ c: a < b ? "Lt" : a > b ? "Gt" : "Eq" }),
    nat_compare: ([a, b]) => ({ c: a < b ? "Lt" : a > b ? "Gt" : "Eq" }),
    float_compare: ([a, b]) => { const x = a !== a, y = b !== b;
      return { c: x ? (y ? "Eq" : "Lt") : y ? "Gt" : a < b ? "Lt" : a > b ? "Gt" : "Eq" }; },
    string_compare: ([a, b]) => { const x = Array.from(a, ch => ch.codePointAt(0)), y = Array.from(b, ch => ch.codePointAt(0));
      for (let i = 0; i < x.length && i < y.length; i++) if (x[i] !== y[i]) return { c: x[i] < y[i] ? "Lt" : "Gt" };
      return { c: x.length < y.length ? "Lt" : x.length > y.length ? "Gt" : "Eq" }; },
    invert_ord: o => o.c === "Lt" ? { c: "Gt" } : o.c === "Gt" ? { c: "Lt" } : o,
    abs: n => typeof n === "number" ? Math.abs(n) : (n < 0n ? -n : n), abs_float: Math.abs, ceil: Math.ceil, floor: Math.floor,
    /* as HazelFloat.round: ties away from zero, and a zero keeps the sign of x (Math.round takes ties up) */
    round: x => { if (!Number.isFinite(x)) return x; const r = Math.trunc(x), y = Math.abs(x - r) >= 0.5 ? r + Math.sign(x) : r;
      return y === 0 && (x < 0 || Object.is(x, -0)) ? -0 : y; },
    sqrt: Math.sqrt, exp: Math.exp, log: Math.log, log10: Math.log10,
    sin: Math.sin, cos: Math.cos, tan: Math.tan, asin: Math.asin, acos: Math.acos, atan: Math.atan,
    atan2: ([y, x]) => Math.atan2(y, x),
    float_min: ([a, b]) => Math.min(a, b), float_max: ([a, b]) => Math.max(a, b),
    int_mod: ([a, b]) => { if (b === 0 || b === 0n) invalid("DivideByZero");
      if (typeof a === "number" && typeof b === "number") return a % b || 0; return norm(BigInt(a) % BigInt(b)); },
    /* as the interpreter's: by zero, DivideByZero */
    float_mod: ([a, b]) => b === 0 ? invalid("DivideByZero") : a % b,
    fst: p => p[0], snd: p => p[1],
    is_nan: Number.isNaN, is_finite: Number.isFinite,
    pi: Math.PI, infinity: Infinity, neg_infinity: -Infinity, nan: NaN
  }
};
return R;
})()|};
  /* the builtins Runtime.source has, by name: the keys of its b, which the compile must know before any JS runs, to
     leave a definition that uses another builtin to the interpreter (builtin, below) */
  let builtins = [
    "pure",
    "bind",
    "host",
    "call",
    "construct",
    "get",
    "callback",
    "field",
    "set",
    "js_string",
    "js_number",
    "%splice_value",
    "string_of_int",
    "string_of_sint",
    "string_of_nat",
    "string_of_bool",
    "float_of_int",
    "float_of_sint",
    "float_of_nat",
    "int_of_float",
    "int_of_sint",
    "int_of_string",
    "float_of_string",
    "string_length",
    "string_uppercase",
    "string_lowercase",
    "string_trim",
    "string_match",
    "string_replace",
    "string_search",
    "string_join",
    "string_escaped",
    "string_capitalize",
    "string_uncapitalize",
    "omit_all_labels",
    "string_sub",
    "string_split",
    "project_labels",
    "from_lvs",
    "to_lvs",
    "select_labels",
    "omit_labels",
    "int_compare",
    "sint_compare",
    "nat_compare",
    "float_compare",
    "string_compare",
    "invert_ord",
    "abs",
    "abs_float",
    "ceil",
    "floor",
    "round",
    "sqrt",
    "exp",
    "log",
    "log10",
    "sin",
    "cos",
    "tan",
    "asin",
    "acos",
    "atan",
    "atan2",
    "float_min",
    "float_max",
    "int_mod",
    "float_mod",
    "fst",
    "snd",
    "is_nan",
    "is_finite",
  ];
  /* constants, not functions: what the builtins' environment binds them to is their value */
  let constants = ["pi", "infinity", "neg_infinity", "nan"];
};

/* A JS string literal: quotes, backslashes and control characters escaped (bytes from 0x80 up are UTF-8, kept) */
let js_string = (s: string): string => {
  let b = Buffer.create(String.length(s) + 2);
  Buffer.add_char(b, '"');
  String.iter(s, ~f=c =>
    switch (c) {
    | '"' => Buffer.add_string(b, "\\\"")
    | '\\' => Buffer.add_string(b, "\\\\")
    | '\n' => Buffer.add_string(b, "\\n")
    | c when Char.to_int(c) < 0x20 =>
      Buffer.add_string(b, Printf.sprintf("\\u%04x", Char.to_int(c)))
    | c => Buffer.add_char(b, c)
    }
  );
  Buffer.add_char(b, '"');
  Buffer.contents(b);
};

/* A JS number literal, in parentheses when negative */
let js_float = (f: float): string =>
  if (Float.is_nan(f)) {
    "NaN";
  } else if (f == Float.infinity) {
    "Infinity";
  } else if (f == Float.neg_infinity) {
    "(-Infinity)";
  } else {
    let s = Printf.sprintf("%.17g", f);
    Float.ieee_negative(f) ? "(" ++ s ++ ")" : s;
  };
let js_bigint = (n: Bigint.t): string => {
  let s = Bigint.to_string(n);
  String.length(s) > 0 && s.[0] == '-' ? "(" ++ s ++ ")" : s;
};
/* (^ticket(757)) an Int or a Nat as the compiled code holds it: a JS number while it is a safe integer, a BigInt literal
   past that (Runtime's iadd and the rest keep it so) */
let max_safe = Bigint.of_string("9007199254740991");
let safe_int = (n: Bigint.t): bool =>
  Bigint.compare(Bigint.abs(n), max_safe) <= 0;
let js_int = (n: Bigint.t): string =>
  safe_int(n)
    ? js_bigint(n)
    : {
      let s = Bigint.to_string(n) ++ "n";
      String.length(s) > 0 && s.[0] == '-' ? "(" ++ s ++ ")" : s;
    };

/* An identifier made from a Hazel name: letters, digits and _ kept, the rest as _ */
let sanitize = (name: string): string =>
  String.map(name, ~f=c =>
    switch (c) {
    | 'a' .. 'z'
    | 'A' .. 'Z'
    | '0' .. '9'
    | '_' => c
    | _ => '_'
    }
  );

/* The compiler's state for one term: the builtins' environment (for free variables), a counter for fresh names, and the
   definitions compiled before the program's code (the Hazel-written builtins it uses), in the order they must run. */
type state = {
  env: Environment.t(Exp.t),
  mutable counter: int,
  mutable globals: list(string), /* newest first */
  global_names: Stdlib.Hashtbl.t(string, string),
  /* (slice 3, the way back) each constructor the code builds, by name: its type as elaboration gave it, the same for
     every use of the name; None when the name has no type, or two (two sum types that share a constructor's name) */
  ctors: Stdlib.Hashtbl.t(string, option(Typ.t)),
  /* the type aliases the term defines (type T = ... in, and a module's type members), so the way back can see through
     a constructor's argument type when it names one */
  aliases: Stdlib.Hashtbl.t(string, Typ.t),
  /* (slice 3, functions back) each JS function the code makes, by its index: the Hazel function it compiles (its Fun
     term), and the Hazel names it captures, in the order of the values it carries ($R.fn(f, k, [values])); and the
     functions being compiled, innermost first: how many bindings were in scope where each began, and what it captures */
  funs: Stdlib.Hashtbl.t(int, (Exp.t, list(string))),
  mutable frames: list((int, ref(list((string, string))))),
};

let note_alias = (st: state, tp: TPat.t, ty: Typ.t): unit =>
  switch (tp.term) {
  | Var(x) => Stdlib.Hashtbl.replace(st.aliases, TyVar.written(x), ty)
  /* A hole or a malformed name defines no alias the way back could look up. */
  | _ => ()
  };

let note_ctor = (st: state, name: string, t: option(option(Typ.t))): unit => {
  let t =
    switch (t) {
    | Some(Some(t)) => Some(t)
    /* No type, or a constructor without an argument's: nothing to read by. */
    | _ => None
    };
  switch (Stdlib.Hashtbl.find_opt(st.ctors, name)) {
  | None => Stdlib.Hashtbl.replace(st.ctors, name, t)
  | Some(Some(t0)) =>
    switch (t) {
    | Some(t) when Typ.fast_equal(t0, t) => ()
    | _ => Stdlib.Hashtbl.replace(st.ctors, name, None)
    }
  | Some(None) => ()
  };
};

/* The variables declared at the top of the JS function being compiled */
type scope = {mutable decls: list(string)};

let fresh = (st: state, scope: scope, base: string): string => {
  st.counter = st.counter + 1;
  let name = sanitize(base) ++ "$" ++ string_of_int(st.counter);
  scope.decls = [name, ...scope.decls];
  name;
};

/* A function's body: its declarations, then its value */
/* (^ticket(763)) the step a compiled function counts, first in its body: the runtime's fuel and deadline (Runtime.limit) */
let step = "if (--$R.fuel < 0 || (($R.fuel & 16383) === 0 && performance.now() > $R.deadline)) $R.out(); ";

let body_with_decls = (scope: scope, expr: string): string =>
  switch (scope.decls) {
  | [] => "return " ++ expr ++ ";"
  | ds =>
    "let "
    ++ String.concat(~sep=", ", List.rev(ds))
    ++ "; return "
    ++ expr
    ++ ";"
  };

/* an operator's builtin (Operators.builtins: int_plus, float_lt, string_concat ...) as the Hazel function it is,
   fun (a, b) -> a op b */
let op_fun = (name: string): option(Exp.t) =>
  List.find(Operators.all_of_op_bin, ~f=(op: Operators.op_bin) =>
    Operators.op_name(op) == name
  )
  |> Option.map(~f=(op: Operators.op_bin) => {
       let (a, b) = ("op$a", "op$b");
       Exp.fresh(
         Fun(
           Pat.fresh(
             Tuple([
               Unlabeled(Pat.fresh(Var(a))),
               Unlabeled(Pat.fresh(Var(b))),
             ]),
           ),
           Exp.fresh(BinOp(op, Exp.fresh(Var(a)), Exp.fresh(Var(b)))),
           None,
           None,
         ),
       );
     });
/* (^ticket(765), found compiling hazeljs-oracles' I Ching, whose module Lines has a member named length) A label is a
   property of its tuple's JS array, as is a module's member. A label an array already has a use for, length (which holds
   only a number: a function there threw "Invalid array length") and __proto__ (its prototype), is kept under the key
   "$" ++ label instead, and so is any label beginning with $ or a digit, to keep keys and labels one to one. Every place a label
   meets JS uses these: the compile here, HazelJitValue both ways, the agreement harness. */
let label_key = (l: string): string =>
  l == "length"
  || l == "__proto__"
  || String.length(l) > 0
  && (l.[0] == '$' || Char.is_digit(l.[0]))
    ? "$" ++ l : l;
let label_of_key = (k: string): string =>
  String.length(k) > 1 && k.[0] == '$'
    ? String.sub(k, ~pos=1, ~len=String.length(k) - 1) : k;

/* An entry's label, as a JS key when it has one: None for an entry without a label, or with `_ =`; a label not
   known yet, a hole or malformed, is a hole, as the rule has it, not a limit */
let entry_label = (entry: Grammar.tuple_entry(_, _)): option(string) =>
  switch (TupleEntry.label_status(entry)) {
  | Named(name) => Some(name)
  | NoLabel => None
  | UnknownLabel => unsupported("a hole")
  };

/* A pattern, matched against the JS value at the expression `v`: a JS test (true when it matches), and the assignments
   that bind its variables, each to a fresh variable of the scope, and the lexical environment with them. The test only
   reads `v`, so the bindings can come after it. */
let rec pat =
        (
          st: state,
          scope: scope,
          lex: list((string, string)),
          p: Pat.t,
          v: string,
        )
        : (list(string), list(string), list((string, string))) =>
  switch (Pat.term_of(p)) {
  | Wild => ([], [], lex)
  | Var(x) =>
    let j = fresh(st, scope, x);
    ([], [j ++ " = " ++ v], [(x, j), ...lex]);
  | Parens(p) => pat(st, scope, lex, p, v)
  | Asc(p, t) =>
    no_type_hole(t);
    pat(st, scope, lex, p, v);
  | Atom(SInt(n)) => ([v ++ " === " ++ js_int(Bigint.of_int(n))], [], lex)
  | Atom(Int(n))
  | Atom(Nat(n)) => ([v ++ " === " ++ js_int(n)], [], lex)
  | Atom(Float(f)) => (
      ["Object.is(" ++ v ++ ", " ++ js_float(f) ++ ")"],
      [],
      lex,
    )
  | Atom(Bool(b)) => ([v ++ " === " ++ string_of_bool(b)], [], lex)
  | Atom(String(s)) => ([v ++ " === " ++ js_string(s)], [], lex)
  | ListLit(ps) =>
    let rec go = (ps, v, (tests, binds, lex)) =>
      switch (ps) {
      | [] => (tests @ [v ++ " === null"], binds, lex)
      | [p, ...rest] =>
        let (t, b, lex) = pat(st, scope, lex, p, v ++ ".h");
        go(
          rest,
          v ++ ".t",
          (tests @ [v ++ " !== null"] @ t, binds @ b, lex),
        );
      };
    go(ps, v, ([], [], lex));
  | Cons(ph, pt) =>
    let (t1, b1, lex) = pat(st, scope, lex, ph, v ++ ".h");
    let (t2, b2, lex) = pat(st, scope, lex, pt, v ++ ".t");
    ([v ++ " !== null"] @ t1 @ t2, b1 @ b2, lex);
  | Tuple(ps) =>
    List.fold_left(
      ps,
      ~init=([], [], lex, 0),
      ~f=((tests, binds, lex, i), entry) => {
        let key =
          switch (entry_label(entry)) {
          | Some(name) => v ++ "[" ++ js_string(label_key(name)) ++ "]"
          | None => v ++ "[" ++ string_of_int(i) ++ "]"
          };
        let (t, b, lex) = pat(st, scope, lex, TupleEntry.value(entry), key);
        (tests @ t, binds @ b, lex, i + 1);
      },
    )
    |> (((t, b, lex, _)) => (t, b, lex))
  | Constructor(name, _) => ([v ++ ".c === " ++ js_string(name)], [], lex)
  | Ap(c, arg) =>
    switch (Pat.term_of(c)) {
    | Constructor(name, _) =>
      let (t, b, lex) = pat(st, scope, lex, arg, v ++ ".v");
      ([v ++ ".c === " ++ js_string(name)] @ t, b, lex);
    | _ => unsupported("an applied pattern that is not a constructor")
    }
  | EmptyHole
  | MultiHole(_)
  | Invalid(_) => unsupported("a hole in a pattern")
  | LabelLit(_)
  | Projector(_)
  | Splice(_) => unsupported("this kind of pattern")
  };

let conj = (tests: list(string)): string =>
  switch (tests) {
  | [] => "true"
  | ts => String.concat(~sep=" && ", List.map(ts, ~f=t => "(" ++ t ++ ")"))
  };

/* A term as a JS expression, in a scope (the enclosing JS function's declarations) and a lexical environment (Hazel
   names to JS names) */
let module_name = mp =>
  switch (MPat.name(mp)) {
  | Some(x) => x
  | None => unsupported("a module bound by a pattern that is not a name")
  };

let rec exp =
        (st: state, scope: scope, lex: list((string, string)), e: Exp.t)
        : string => {
  let go = exp(st, scope, lex);
  switch (Exp.term_of(e)) {
  | Atom(SInt(n)) => js_int(Bigint.of_int(n))
  | Atom(Int(n))
  | Atom(Nat(n)) => js_int(n)
  | Atom(Float(f)) => js_float(f)
  | Atom(Bool(b)) => string_of_bool(b)
  | Atom(String(s)) => js_string(s)
  | TyAlias(tp, ty, e) =>
    note_alias(st, tp, ty);
    go(e);
  | Asc(e, t)
  | TypAp(e, t) =>
    no_type_hole(t);
    go(e);
  | Parens(e)
  | TypFun(_, e, _)
  | Use(_, e) => go(e)
  | Var(x) =>
    let rec find = (i, l) =>
      switch (l) {
      | [] => None
      | [(y, j), ..._] when y == x => Some((j, List.length(lex) - i))
      | [_, ...rest] => find(i + 1, rest)
      };
    switch (find(0, lex)) {
    | Some((j, depth)) =>
      /* the binding, counted from the oldest: a function that began after it captures it */
      List.iter(st.frames, ~f=((entry, caps)) =>
        if (depth <= entry && !List.Assoc.mem(caps^, ~equal=String.equal, x)) {
          caps := caps^ @ [(x, j)];
        }
      );
      j;
    | None => global(st, x)
    };
  | ListLit((es, _)) =>
    List.fold_right(
      es,
      ~f=(e, acc) => "{h: " ++ go(e) ++ ", t: " ++ acc ++ "}",
      ~init="null",
    )
  | Cons(h, t, _) => "{h: " ++ go(h) ++ ", t: " ++ go(t) ++ "}"
  | ListConcat(a, b, _) => "$R.append(" ++ go(a) ++ ", " ++ go(b) ++ ")"
  | Tuple(es) =>
    let parts =
      List.map(es, ~f=entry =>
        (entry_label(entry), go(TupleEntry.value(entry)))
      );
    let arr =
      "[" ++ String.concat(~sep=", ", List.map(parts, ~f=snd)) ++ "]";
    List.exists(parts, ~f=((l, _)) => l != None)
      ? "$R.tup("
        ++ arr
        ++ ", ["
        ++ String.concat(
             ~sep=", ",
             List.map(parts, ~f=((l, _)) =>
               switch (l) {
               | Some(name) => js_string(label_key(name))
               | None => "null"
               }
             ),
           )
        ++ "])"
      : arr;
  | Dot(e1, l) =>
    switch (Label.name(l)) {
    | Some(name) =>
      "$R.dot(" ++ go(e1) ++ ", " ++ js_string(label_key(name)) ++ ")"
    | None => unsupported("a projection by something other than a label")
    }
  | Constructor(name, t) =>
    note_ctor(st, name, t);
    "{c: " ++ js_string(name) ++ "}";
  /* (^ticket(761)) x |> f is Ap(Reverse, f, x) (MakeTerm), stepped as f(x) is (Transition's Ap(dir, ...)): only how it
     is written differs */
  | Ap(Forward | Reverse, f, arg) =>
    /* Type application inserted by elaboration can wrap the constructor
       of a polymorphic command such as Pure. Erase the same wrappers as
       exp before deciding whether this call builds data. */
    let rec callee = f =>
      switch (Exp.term_of(f)) {
      | Asc(inner, t)
      | TypAp(inner, t) =>
        no_type_hole(t);
        callee(inner);
      | Parens(inner)
      | Projector(_, inner) => callee(inner)
      | term => term
      };
    switch (callee(f)) {
    | Constructor(name, t) =>
      note_ctor(st, name, t);
      "{c: " ++ js_string(name) ++ ", v: " ++ go(arg) ++ "}";
    /* Only a constructor builds a tagged value. Every other callee
       must be evaluated as an expression before applying the argument. */
    | _ => "(" ++ go(f) ++ ")(" ++ go(arg) ++ ")"
    };
  | Fun(p, body, _, _) => func(st, lex, ~term=e, p, body)
  | FixF(p, body, _) =>
    let rec name_of = (p: Pat.t): option(string) =>
      switch (Pat.term_of(p)) {
      | Var(x) => Some(x)
      | Parens(p)
      | Asc(p, _) => name_of(p)
      | _ => None
      };
    /* (even, odd): a tuple of names, each a plain name */
    let rec names_of = (p: Pat.t): option(list(string)) =>
      switch (Pat.term_of(p)) {
      | Parens(p)
      | Asc(p, _) => names_of(p)
      | Tuple(ps) =>
        let xs =
          List.filter_map(ps, ~f=entry => name_of(TupleEntry.value(entry)));
        List.length(xs) == List.length(ps) ? Some(xs) : None;
      | _ => None
      };
    let rec parts_of = (e: Exp.t): option(list(Exp.t)) =>
      switch (Exp.term_of(e)) {
      | Parens(e)
      | Asc(e, _) => parts_of(e)
      | Tuple(es) => Some(List.map(es, ~f=TupleEntry.value))
      | _ => None
      };
    let rec is_fun = (e: Exp.t): bool =>
      switch (Exp.term_of(e)) {
      | Fun(_) => true
      | Parens(e)
      | Asc(e, _)
      | TypFun(_, e, _) => is_fun(e)
      | _ => false
      };
    switch (name_of(p)) {
    | Some(x) =>
      let inner = { decls: [] };
      let j = fresh(st, inner, x);
      let body = exp(st, inner, [(x, j), ...lex], body);
      "(() => { "
      ++ body_with_decls(
           inner,
           "(" ++ j ++ " = " ++ body ++ ", " ++ j ++ ")",
         )
      ++ " })()";
    | None =>
      /* Mutual recursion. The interpreter binds each name to the fixpoint
         unrolled and projected, each time it is used; here each name is
         assigned once, in order, then the tuple of them returned. The same
         when every part is a function: a name is read only when a function
         runs, after every name has its value. */
      /* (^ticket(761)) a part that is not a function joins in when it names none of them: it reads no name, so its
         value is the same assigned in order. One that does is evaluated by the interpreter with the whole
         definition unrolled again inside it, every time, so it does not end; it stays with the interpreter. */
      let names_any = (xs, e: Exp.t): bool => {
        let found = ref(false);
        let _ =
          Exp.map_term(
            ~f_exp=
              (cont, e: Exp.t) => {
                switch (Exp.term_of(e)) {
                | Var(x) when List.mem(xs, x, ~equal=String.equal) =>
                  found := true
                | _ => ()
                };
                cont(e);
              },
            e,
          );
        found^;
      };
      switch (names_of(p), parts_of(body)) {
      | (Some(xs), Some(es))
          when
            List.length(xs) == List.length(es)
            && List.for_all(es, ~f=e => is_fun(e) || !names_any(xs, e)) =>
        let inner = { decls: [] };
        let js = List.map(xs, ~f=x => fresh(st, inner, x));
        let lex' =
          List.fold2_exn(xs, js, ~init=lex, ~f=(lex, x, j) =>
            [(x, j), ...lex]
          );
        let assigns =
          List.map2_exn(js, es, ~f=(j, e) =>
            j ++ " = " ++ exp(st, inner, lex', e)
          );
        "(() => { "
        ++ body_with_decls(
             inner,
             "("
             ++ String.concat(~sep=", ", assigns)
             ++ ", ["
             ++ String.concat(~sep=", ", js)
             ++ "])",
           )
        ++ " })()";
      | (Some(_), _) =>
        unsupported(
          "a recursive definition of more than one name whose part that is not a function names one of them",
        )
      | (None, _) =>
        unsupported(
          "a recursive definition by a pattern that is not a name or a tuple of names",
        )
      };
    };
  | Let(p, e1, e2) =>
    let tmp = fresh(st, scope, "let");
    let v1 = go(e1);
    let (tests, binds, lex') = pat(st, scope, lex, p, tmp);
    let check =
      tests == [] ? [] : ["(" ++ conj(tests) ++ ") || $R.nomatch(\"let\")"];
    "("
    ++ String.concat(
         ~sep=", ",
         [tmp ++ " = " ++ v1] @ check @ binds @ [exp(st, scope, lex', e2)],
       )
    ++ ")";
  | If(c, a, b) => "(" ++ go(c) ++ " ? " ++ go(a) ++ " : " ++ go(b) ++ ")"
  | Seq(a, b) => "(" ++ go(a) ++ ", " ++ go(b) ++ ")"
  | Match(scrut, rules) =>
    let tmp = fresh(st, scope, "m");
    let arms =
      List.fold_right(
        rules,
        ~f=
          ((p, body), rest) => {
            let (tests, binds, lex') = pat(st, scope, lex, p, tmp);
            let then_ =
              "("
              ++ String.concat(
                   ~sep=", ",
                   binds @ [exp(st, scope, lex', body)],
                 )
              ++ ")";
            tests == []
              ? then_
              : "(" ++ conj(tests) ++ " ? " ++ then_ ++ " : " ++ rest ++ ")";
          },
        ~init="$R.nomatch(\"case\")",
      );
    "(" ++ tmp ++ " = " ++ go(scrut) ++ ", " ++ arms ++ ")";
  | UnOp(Int(Minus), e) => "$R.ineg(" ++ go(e) ++ ")"
  /* undefined in the interpreter (Operators.semantics_of_un_op): reached, the run stops, and the interpreter's run is
     the answer */
  | UnOp(Nat(Minus), _) =>
    "$R.indet(" ++ js_string("negating a natural number") ++ ")"
  | UnOp(SInt(Minus), _) =>
    "$R.reach(" ++ js_string("SInt arithmetic, an OCaml int here") ++ ")"
  | UnOp(Float(Minus), e) => "(-(" ++ go(e) ++ "))"
  | UnOp(Bool(Not), e) => "(!(" ++ go(e) ++ "))"
  | BinOp(op, a, b) =>
    let (a, b) = (go(a), go(b));
    let infix = o => "(" ++ a ++ " " ++ o ++ " " ++ b ++ ")";
    let sint_arith = () =>
      "$R.reach(" ++ js_string("SInt arithmetic, an OCaml int here") ++ ")";
    switch (op) {
    /* undefined in the interpreter, as monus is the truncated subtraction (Operators.semantics_of_bin_op) */
    | Nat(Minus) =>
      "$R.indet(" ++ js_string("subtracting natural numbers") ++ ")"
    /* (^ticket(757)) exact, through the runtime; a number and a BigInt compare correctly as they are */
    | Int(op)
    | Nat(op) =>
      let call = f => "$R." ++ f ++ "(" ++ a ++ ", " ++ b ++ ")";
      switch (op) {
      | Plus => call("iadd")
      | Minus => call("isub")
      | Times => call("imul")
      | Power => call("ipow")
      | Divide => call("idiv")
      | LessThan => infix("<")
      | LessThanOrEqual => infix("<=")
      | GreaterThan => infix(">")
      | GreaterThanOrEqual => infix(">=")
      };
    | SInt(op) =>
      switch (op) {
      /* not compiled: an SInt is an OCaml int here, and wraps at the platform's width (Runtime) */
      | Plus
      | Minus
      | Times
      | Power
      | Divide => sint_arith()
      | LessThan => infix("<")
      | LessThanOrEqual => infix("<=")
      | GreaterThan => infix(">")
      | GreaterThanOrEqual => infix(">=")
      }
    | Float(op) =>
      switch (op) {
      | Plus => infix("+")
      | Minus => infix("-")
      | Times => infix("*")
      | Power => infix("**")
      | Divide => infix("/")
      | LessThan => infix("<")
      | LessThanOrEqual => infix("<=")
      | GreaterThan => infix(">")
      | GreaterThanOrEqual => infix(">=")
      | Equals => infix("===")
      | NotEquals => infix("!==")
      }
    | Bool(And) => infix("&&")
    | Bool(Or) => infix("||")
    | String(Concat) => infix("+")
    | Poly(Equals) => "$R.eq(" ++ a ++ ", " ++ b ++ ")"
    | Poly(NotEquals) => "(!$R.eq(" ++ a ++ ", " ++ b ++ "))"
    };
  | BuiltinFun(name) => builtin(name)
  | Closure(env, e) when Environment.to_list(env) == [] => go(e)
  | Closure(_) => unsupported("a closure with its own environment")
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_) => unsupported("a hole")
  | Test(_)
  | HintedTest(_) => unsupported("a test")
  | Filter(_) => unsupported("a stepper filter")
  /* (^ticket(722)) a livelit use and a splice are transparent to the run, as in the interpreter (Transition: each
     steps to what it holds); what a livelit's projector draws comes from its view, sampled apart from this */
  | Splice(d)
  | Projector(_, d) => go(d)
  | Module(items) => module_(st, lex, items)
  | ModuleExp(mp, e1, e2) =>
    /* `module M = e1 in e2`, its name bound as a let's would be */
    let x = module_name(mp);
    let j = fresh(st, scope, x);
    "("
    ++ j
    ++ " = "
    ++ go(e1)
    ++ ", "
    ++ exp(st, scope, [(x, j), ...lex], e2)
    ++ ")";
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | DrvQuote(_) => unsupported("this kind of term")
  | Deferral(_) => unsupported("a partial application's _ outside one")
  /* (^ticket(761), the sweep's 8 partial applications) f(a, _, c): f and the arguments given evaluated now, in order, as
     Transition's DeferredAp is a value once they are; then a function of the deferred ones, filled in order (one deferred:
     the argument itself; several: a tuple of them), applying f to all of them, one alone as itself */
  | DeferredAp(f, args) =>
    let ftmp = fresh(st, scope, "pf");
    let slots =
      List.map(args, ~f=entry =>
        switch (entry) {
        | Grammar.Labeled(_) =>
          unsupported("a partial application with a labeled argument")
        | Unlabeled(a) =>
          switch (Exp.term_of(a)) {
          | Deferral(_) => None
          | _ => Some((fresh(st, scope, "pa"), go(a)))
          }
        }
      );
    let deferred = List.length(List.filter(slots, ~f=Option.is_none));
    st.counter = st.counter + 1;
    let x = "d$" ++ string_of_int(st.counter);
    let next = ref(0);
    let elems =
      List.map(slots, ~f=slot =>
        switch (slot) {
        | Some((tmp, _)) => tmp
        | None =>
          let k = next^;
          next := k + 1;
          deferred == 1 ? x : x ++ "[" ++ string_of_int(k) ++ "]";
        }
      );
    let given =
      List.filter_map(slots, ~f=slot =>
        Option.map(slot, ~f=((tmp, code)) => tmp ++ " = " ++ code)
      );
    "("
    ++ String.concat(
         ~sep=", ",
         [ftmp ++ " = " ++ go(f), ...given]
         @ [
           "(("
           ++ x
           ++ ") => "
           ++ ftmp
           ++ "("
           ++ (
             List.length(elems) == 1
               ? List.hd_exn(elems)
               : "[" ++ String.concat(~sep=", ", elems) ++ "]"
           )
           ++ "))",
         ],
       )
    ++ ")";
  | Undefined => "$R.indet(\"undefined\")"
  /* (^ticket(761)) a label as a value, which the label builtins take: {lab: name} */
  | LabelLit(name) => "({lab: " ++ js_string(label_key(name)) ++ "})"
  | TupleExtension(e1, e2) => "$R.ext(" ++ go(e1) ++ ", " ++ go(e2) ++ ")"
  | LivelitName(_) => unsupported("this kind of term")
  };
}
/* A function: its own JS function, its parameter matched against its pattern */
and func = (st: state, lex, ~term: Exp.t, p: Pat.t, body: Exp.t): string => {
  let inner = { decls: [] };
  st.counter = st.counter + 1;
  let arg = "a$" ++ string_of_int(st.counter);
  let caps = ref([]);
  st.frames = [(List.length(lex), caps), ...st.frames];
  /* The frame comes off whatever happens, an Unsupported from the pattern
     as from the body, so no later function sees it. */
  let (tests, binds, b) =
    try({
      let (tests, binds, lex') = pat(st, inner, lex, p, arg);
      (tests, binds, exp(st, inner, lex', body));
    }) {
    | exn =>
      st.frames = List.tl_exn(st.frames);
      raise(exn);
    };
  st.frames = List.tl_exn(st.frames);
  let check =
    tests == [] ? [] : ["(" ++ conj(tests) ++ ") || $R.nomatch(\"fun\")"];
  let value =
    check == [] && binds == []
      ? b : "(" ++ String.concat(~sep=", ", check @ binds @ [b]) ++ ")";
  /* tagged with its term and its captured values, so the way back can make it a Hazel closure (HazelJitValue) */
  let k = Stdlib.Hashtbl.length(st.funs);
  Stdlib.Hashtbl.replace(st.funs, k, (term, List.map(caps^, ~f=fst)));
  "$R.fn(("
  ++ arg
  ++ ") => { "
  ++ step
  ++ "if ($R.depth >= 512) throw new RangeError('hazel-jit: call depth'); ++$R.depth; try { "
  ++ body_with_decls(inner, value)
  ++ " } finally { --$R.depth; } }, "
  ++ string_of_int(k)
  ++ ", "
  ++ (
    caps^ == []
      ? "null"
      : "[" ++ String.concat(~sep=", ", List.map(caps^, ~f=snd)) ++ "]"
  )
  ++ ")";
}
/* A module: its members, in order, each seeing the ones before it, gathered into one value whose properties are their
   names (as a labeled tuple's), so `M.x` is a property read. Types are erased. A name defined twice is its last. */
and module_ = (st: state, lex, items: list(Mod.t)): string => {
  let inner = { decls: [] };
  /* steps: the JS assignments, in order; exports: each member's name and its JS variable, newest first */
  let (steps, exports, _) =
    List.fold_left(
      items,
      ~init=([], [], lex),
      ~f=((steps, exports, lex), item: Mod.t) => {
        let member = (renames, p, e) => {
          let tmp = fresh(st, inner, "def");
          /* a member with a form hazel-jit does not compile is a stub that says why if it is called: a view uses
             some of its module's members, not all (a livelit's expand, say, may be a quotation) */
          let v =
            try(exp(st, inner, lex, e)) {
            | Unsupported(why) => "$R.missing(" ++ js_string(why) ++ ")"
            };
          let (tests, binds, lex') = pat(st, inner, lex, p, tmp);
          let check =
            tests == []
              ? [] : ["(" ++ conj(tests) ++ ") || $R.nomatch(\"module\")"];
          /* the names this member binds: the front of lex' that lex does not have */
          let n = List.length(lex') - List.length(lex);
          let bound =
            List.filteri(lex', ~f=(i, _) => i < n)
            |> List.map(~f=((x, j)) =>
                 (
                   Option.value(
                     List.Assoc.find(renames, ~equal=String.equal, x),
                     ~default=x,
                   ),
                   j,
                 )
               );
          (
            steps @ [tmp ++ " = " ++ v] @ check @ binds,
            bound @ exports,
            lex',
          );
        };
        switch (item.term) {
        | ModLet(p, e) => member([], p, e)
        | ModRenamed(renames, p, e) => member(renames, p, e)
        | ModVal(x, e) =>
          let j = fresh(st, inner, x);
          (
            steps @ [j ++ " = " ++ exp(st, inner, lex, e)],
            [(x, j), ...exports],
            [(x, j), ...lex],
          );
        | ModuleMod(mp, e) =>
          let x = module_name(mp);
          let j = fresh(st, inner, x);
          (
            steps @ [j ++ " = " ++ exp(st, inner, lex, e)],
            [(x, j), ...exports],
            [(x, j), ...lex],
          );
        | ModType(tp, ty) =>
          note_alias(st, tp, ty);
          (steps, exports, lex);
        /* (^ticket(761)) an expression as a member is evaluated and its value dropped, as the elaborated module's
           let _ = e in ... (ModuleHelpers) */
        | ModExp(e) =>
          let tmp = fresh(st, inner, "exp");
          (steps @ [tmp ++ " = " ++ exp(st, inner, lex, e)], exports, lex);
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => unsupported("a hole in a module")
        };
      },
    );
  /* each name once, at its newest definition, in the order first defined */
  let names =
    List.fold_left(exports, ~init=[], ~f=(acc, (x, _)) =>
      List.mem(acc, x, ~equal=String.equal) ? acc : [x, ...acc]
    );
  let value =
    "$R.tup(["
    ++ String.concat(
         ~sep=", ",
         List.map(names, ~f=x =>
           List.Assoc.find_exn(exports, ~equal=String.equal, x)
         ),
       )
    ++ "], ["
    ++ String.concat(
         ~sep=", ",
         List.map(names, ~f=x => js_string(label_key(x))),
       )
    ++ "])";
  "(() => { "
  ++ body_with_decls(
       inner,
       "(" ++ String.concat(~sep=", ", steps @ [value]) ++ ")",
     )
  ++ " })()";
}
/* A free variable: the builtins' */
and global = (st: state, x: string): string =>
  switch (Stdlib.Hashtbl.find_opt(st.global_names, x)) {
  | Some(j) => j
  | None =>
    switch (Environment.lookup(st.env, x)) {
    | None => unsupported("the free variable " ++ x)
    | Some(d) =>
      /* (^ticket(761), found by the slides' check) an operator as a builtin, int_plus and the rest: compiled as a
         function of a pair whose body is the operator, so it is the operator's own code */
      let d =
        switch (Exp.term_of(d)) {
        | BuiltinFun(name)
            when !List.mem(Runtime.builtins, name, ~equal=String.equal) =>
          switch (op_fun(name)) {
          | Some(f) => f
          | None => d
          }
        | _ => d
        };
      switch (Exp.term_of(d)) {
      | BuiltinFun(name) => builtin(name)
      | _ when List.mem(Runtime.constants, x, ~equal=String.equal) =>
        "$R.b." ++ x
      | _ =>
        /* a builtin written in Hazel: compiled once, before the program's code; its name is known before its body is
           compiled, so a body that refers to it finds it */
        let j = "g$" ++ sanitize(x);
        Stdlib.Hashtbl.add(st.global_names, x, j);
        let scope = { decls: [] };
        /* a global is compiled on its own: the functions being compiled where it is first used do not capture its
           variables */
        let frames = st.frames;
        st.frames = [];
        let v =
          try(exp(st, scope, [], d)) {
          | Unsupported(_) as exn =>
            st.frames = frames;
            Stdlib.Hashtbl.remove(st.global_names, x);
            raise(exn);
          };
        st.frames = frames;
        /* The builtin returns GetForeign, whose continuation writes
           the modifier's result. Keep the modifier for its Hazel type. */
        let v =
          String.equal(x, "foreign_modify")
            ? "((modify) => args => Object.assign(modify(args), {$modifier: args[1]}))("
              ++ v
              ++ ")"
            : v;
        st.globals = [
          "const "
          ++ j
          ++ " = (() => { "
          ++ body_with_decls(scope, v)
          ++ " })();",
          ...st.globals,
        ];
        j;
      };
    }
  }
and builtin = (name: string): string =>
  List.mem(Runtime.builtins, name, ~equal=String.equal)
    ? "$R.b[" ++ js_string(name) ++ "]" : unsupported("the builtin " ++ name);

/* What compiling a term gives: the JS source, and what the way back needs (HazelJitValue.of_js): the constructors'
   types, the type aliases and the functions it makes */
type compiled = {
  src: string,
  ctors: Stdlib.Hashtbl.t(string, option(Typ.t)),
  aliases: Stdlib.Hashtbl.t(string, Typ.t),
  funs: Stdlib.Hashtbl.t(int, (Exp.t, list(string))),
};

/* An elaborated term as the source of a JS function's body, run as new Function("$R", source)(runtime): the builtins it
   uses first, then its value. Raises Unsupported when it holds a form hazel-jit does not compile. */
let compile_full = (~env: Environment.t(Exp.t), e: Exp.t): compiled => {
  let st = {
    env,
    counter: 0,
    globals: [],
    global_names: Stdlib.Hashtbl.create(8),
    ctors: Stdlib.Hashtbl.create(16),
    aliases: Stdlib.Hashtbl.create(8),
    funs: Stdlib.Hashtbl.create(16),
    frames: [],
  };
  let scope = { decls: [] };
  let v = exp(st, scope, [], e);
  {
    src:
      "\"use strict\"; "
      ++ String.concat(~sep=" ", List.rev(st.globals))
      ++ " "
      ++ body_with_decls(scope, v),
    ctors: st.ctors,
    aliases: st.aliases,
    funs: st.funs,
  };
};

/* Its source, or the reason it is not compiled */
let try_compile =
    (~env: Environment.t(Exp.t), e: Exp.t): result(string, string) =>
  switch (compile_full(~env, e).src) {
  | src => Ok(src)
  | exception (Unsupported(reason)) => Error(reason)
  };
