/* hazel-jit (^ticket(694); Matthew, 2026-11-05 and 06: "Reason code (hazel-jit let's call this component and code for it)
   compile some hazel ast into a mostly-equivalent JS code and call that instead"): an elaborated Hazel term compiled to the
   source text of a JavaScript function, for the best case of how much faster JS could run some Hazel code. Its numbers are
   Hazel's (^ticket(756)): Int and Nat exact, SInt 32 bits with each result checked, Float a double. A form it does not compile raises
   Unsupported(reason), and the caller runs the term on the interpreter as before.

   Values in JS:
     Int, Nat               exact, as the interpreter's Bigint (^ticket(757)): a JS number while it is a safe integer
                            (|n| <= 2^53 - 1), a BigInt past that, every result normalized, so === still compares
     SInt                   a JS number within 32 bits, each result checked (^ticket(758)): outside, IntegerOverflow
     Float                  a JS number
     Bool, String           a JS boolean, a JS string
     a record               (^ticket(847)) a tuple whose every entry is labeled: a plain JS object, its keys the labels
                            in the type's order
     another tuple          a JS array of its components; a labeled component is also a property of the array, by its
                            label, and the labels are under $R.L (Symbol.for("hazel-jit.labels"))
     a list                (^ticket(909)) null for [], or a node: a cell {$h: x, $n: rest} for a cons, so :: is O(1), or a
                            segment {$h: $a[$i], $n, $a, $i}, its head and tail where a cell has them:
                            the elements of the JS array $a from index $i on, never empty, shared and never changed; a
                            list literal, a builtin's list and a page's array are segments, made with no cells
     a constructor          {$c: name} or {$c: name, $v: payload}
     (^ticket(847), decision 2) a record keeps a label beginning with $ under "$" ++ label (label_key), so no record has
     the key $h, $n, $a, $i, $c or $v, and a list's node or a constructor is told from a record by one key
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
/* (^ticket(769)) the checked version: compiled code that asks the runtime before it looks inside a value, so that an
   opaque one (a hole, carried) stops the run instead of giving a wrong answer silently; set by compile_full ~checked, for
   mixed mode's calls whose argument held a hole (HazelJitMixed.call) */
let checked = ref(false);
let chk = (v: string): list(string) =>
  checked^ ? ["$R.no(" ++ v ++ ")"] : [];
let opw = (s: string): string => checked^ ? "$R.op(" ++ s ++ ")" : s;

/* (^ticket(769), step 2: "JIT code with holes") An empty hole, or invalid text, compiled: a constant opaque value standing
   for the hole's own term, as the interpreter's value of a hole is the hole itself (Transition.re keeps no environment for
   one: "uncomment for hole closures"). Its term is held here by a negative key, {$opaque: -k}, and HazelJitValue.of_js
   gives it back; a cast around the hole, (? : Int), is held with it. Only where the caller asks (compile_full ~holes,
   mixed mode); everywhere else a hole is Unsupported, as the rule of 2026-11-13 had it. A multihole and an error hole stay
   the interpreter's, since each keeps its environment. A unit with a hole in it is compiled checked: its own code may meet
   its holes. */
/* ("close the speed gap", 2026-11-30) set while action mode compiles (act): Int's + - * and / on two JS numbers done in
   the compiled code itself, the runtime's helper called only for a BigInt or past 2^53 (Gnome world's water as one action,
   on the runner: the helpers' calls were the most of what it cost over the page's loop, and called through the runtime a
   page shares among its programs they cost more again) */
let inline_ints = ref(false);
let holes_ok = ref(false);
let holes_met = ref(false);

/* Probes: the expressions to record, set by compile_full ~targets (mixed mode passes them in).
   A probed expression compiles to $R.probe(id, start, [captured variables], expression), which records
   the same things the interpreter records: the value, the variables, and the current call stack ($R.cs).
   $R.t is a counter just for probes, so every sample gets its own start and end step.
   When there are no probes (the default), the generated code is exactly the same as before. */
let probe_targets: ref(Sample.targets) = ref(Sample.no_targets);
/* Probed expressions being compiled right now. Used so an expression that appears twice
   with the same id (elaboration can wrap it) is only probed once. */
let probing: ref(list(Id.t)) = ref([]);
let hole_terms: Stdlib.Hashtbl.t(int, Exp.t) = Stdlib.Hashtbl.create(8);
let hole_site = (e: Exp.t): string => {
  let k = 0 - (Stdlib.Hashtbl.length(hole_terms) + 1);
  Stdlib.Hashtbl.replace(hole_terms, k, e);
  holes_met := true;
  "$R.hole(" ++ string_of_int(k) ++ ")";
};
let rec is_hole = (e: Exp.t): bool =>
  switch (Exp.term_of(e)) {
  | Parens(e)
  | Asc(e, _) => is_hole(e)
  | EmptyHole
  | Invalid(_) => true
  | _ => false
  };

let no_type_hole = (t: Typ.t): unit => {
  let found = ref(false);
  let _ =
    Typ.map_term(
      ~f_typ=
        (cont, t) => {
          switch (Typ.term_of(t)) {
          | Unknown(Hole(_)) => found := true
          | _ => ()
          };
          cont(t);
        },
      t,
    );
  if (found^) {
    unsupported("a type hole");
  };
};

/* What a compiled term needs at run time, passed to the compiled function as $R (Runtime.source is its JS text).
   Invariant: no Hazel value is undefined in compiled code. The Dot fast path, act's get and set, and inlined peek read
   a[i] !== undefined as "i is in bounds" (for a typed array, a record or a tuple), so a value that could be undefined
   would read as out of bounds. */
module Runtime = {
  let source = {|{
  /* (^ticket(909), ^report(71); the hybrid of ^report(54) and hazel-jit-lists, again) A list is null or a node, its head in $h
     and its tail in $n, first in every node, so a match reads both alike: a cell, {$h: x, $n: rest}, two fields as before,
     made by ::, so :: stays O(1) and small; or a segment, {$h, $n, $a, $i}, the elements of the array $a from index $i on (never empty, shared, never changed), its
     head $h = $a[$i] set when it is made and its tail $n undefined until first read, then kept, so a segment is a list of
     cells made as it is walked and a list walked again makes nothing. A literal, a builtin's list and a page's array are
     segments, so no cells are made for them and a page's array crosses with no copy. A head is $h, always; a tail is $n,
     or, for a segment not yet read, tls. */
  seg(a) { return a.length === 0 ? null : {$h: a[0], $n: undefined, $a: a, $i: 0}; },
  hd(l) { return l.$h; },
  tl(l) { const t = l.$n; return t !== undefined ? t : this.tls(l); },
  tls(l) { const j = l.$i + 1, t = j < l.$a.length ? {$h: l.$a[j], $n: undefined, $a: l.$a, $i: j} : null;
    if (Object.isExtensible(l)) l.$n = t; return t; },
  cons(h, t) { return {$h: h, $n: t}; },
  /* a list's elements as an array, to read and never to change: a segment from 0, by itself, is its own array */
  arr(l) { const xs = []; for (let p = l; p !== null;) { if (p.$a !== undefined) { if (p.$i === 0 && xs.length === 0) return p.$a;
      for (let i = p.$i; i < p.$a.length; i++) xs.push(p.$a[i]); return xs; } xs.push(p.$h); p = p.$n; } return xs; },
  /* a list's length: its cells counted, then its segment's at once */
  len(l) { let n = 0; for (let p = l; p !== null; p = p.$n) { if (p.$a !== undefined) return n + p.$a.length - p.$i; n++; } return n; },
  /* a @ b: a's elements as cells onto b, as before (O(a), whatever b is); b by itself when a is empty, a when b is */
  append(a, b) { if (a === null) return b; if (b === null) return a; const xs = this.arr(a);
    let r = b; for (let i = xs.length - 1; i >= 0; i--) r = {$h: xs[i], $n: r}; return r; },
  /* (^ticket(909)) the list builtins a segment answers in one step or a JS loop, where a program calls them by name
     (HazelJit's Ap of a builtin not shadowed, unchecked): each as its Hazel definition in BuiltinsList has it, the same
     answers in the same order of calls; where that definition stops with error(...), the run stops here (indet), and the
     interpreter's run gives the error */
  ln_length(l) { return this.len(l); },
  ln_nth(l, n) { let k = n; for (let p = l; p !== null;) { if (typeof k !== "number" || k < 0) break;
      if (p.$a !== undefined) { const j = p.$i + k; if (j < p.$a.length) return p.$a[j]; break; }
      if (k === 0) return p.$h; k--; p = p.$n; }
    this.indet("nth: index out of bounds"); },
  ln_map(l, f) { const xs = this.arr(l), out = new Array(xs.length); for (let i = 0; i < xs.length; i++) out[i] = f(xs[i]); return this.seg(out); },
  ln_filter(l, f) { const xs = this.arr(l), out = []; for (let i = 0; i < xs.length; i++) if (f(xs[i])) out.push(xs[i]); return this.seg(out); },
  ln_fold_left(l, f, acc) { const xs = this.arr(l); for (let i = 0; i < xs.length; i++) acc = this.c2(f, acc, xs[i]); return acc; },
  ln_reverse(l) { const xs = this.arr(l), out = new Array(xs.length); for (let i = 0; i < xs.length; i++) out[i] = xs[xs.length - 1 - i]; return this.seg(out); },
  /* (^ticket(851)) a labeled tuple keeps its labels by index (a key, or null where unlabeled) under this symbol, which
     Object.keys, JSON and the comparisons do not see; tup, the label builtins and HazelJitValue.tuple set it */
  L: Symbol.for("hazel-jit.labels"),
  /* (^ticket(847), idea A, on trial/847-records-objects) a tuple whose every entry is labeled is a plain object, its keys in
     the type's order, as a page holds a record, so a page's record crosses as it is; a tuple with some labels, or none, is
     an array as before (its labels as properties, and under L) */
  tup(vs, ls) { if (ls.length > 0 && ls.every(l => l !== null)) { const o = {}; for (let i = 0; i < ls.length; i++) o[ls[i]] = vs[i]; return o; }
    for (let i = 0; i < ls.length; i++) if (ls[i] !== null) vs[ls[i]] = vs[i]; vs[this.L] = ls; return vs; },
  /* (^ticket(847)) a record: a plain object that is not a list's node ($h) nor a constructor ($c), keys no record has
     (decision 2 of ^report(54) #records-decide; Matthew, 2026-11-24: "Yes, take the leans") */
  isrec(t) { return t !== null && typeof t === "object" && !Array.isArray(t) && !("$h" in t) && !("$c" in t) && !("$opaque" in t) && !ArrayBuffer.isView(t) && !("$cell" in t); },
  /* (^ticket(915)) an index out of an array's range (BuiltinsAct); an action, run: a function of nothing, called */
  oob() { const e = new Error("hazel-jit: invalid operation: IndexOutOfBounds"); e.$invalid = "IndexOutOfBounds"; throw e; },
  run(m) { return m(); },
  /* (trial/915-cells-fields) a field's key, as label_key keeps a label; a cell's place there: an index in range, or an
     object's own field (a cell of field(o, k)) */
  lk(k) { return k === "length" || k === "__proto__" || k[0] === "$" ? "$" + k : k; },
  has(a, i) { return typeof i === "string" ? Object.prototype.hasOwnProperty.call(a, i) : i >>> 0 < a.length; },
  /* (^ticket(851)) a pattern by position, (a, b), met a tuple with a label at one of those positions: the statics label
     such a pattern when the matched type is labeled, so this is a type they did not know, and the interpreter binds the
     labeled entry itself (x = 5, not 5), where compiled code would read the component; so the run is the interpreter's */
  nolab(v, is) { const ls = v[this.L]; for (const i of is) if (ls[i] !== null && ls[i] !== undefined) this.indet("a pattern by position against a labeled entry"); return true; },
  /* (^ticket(761); the slides' check, CI run 44184122601) e.k, as Transition's Dot: a tuple's component; through a list,
     each element's (a table's column, t.get_acne in the b2t2 examples), so a list of rows gives a list; anything else, the
     interpreter's projection is stuck */
  dot(t, k) {
    if (Array.isArray(t)) return t[k];
    if (t === null) return null;
    if (typeof t === "object" && Object.prototype.hasOwnProperty.call(t, k)) return t[k];   // (^ticket(847)) a record's field
    if (typeof t === "object" && "$h" in t) return this.seg(this.arr(t).map(x => this.dot(x, k)));   // (^ticket(909)) a list
    this.indet("a projection by " + k);
  },
  /* (^ticket(761)) a tuple's labels by index, null where unlabeled, read as HazelJitValue.of_tuple reads them: each
     property that is not an index labels the first unlabeled index holding the very same value */
  labels(t) {
    if (!Array.isArray(t)) return Object.keys(t);   // (^ticket(847)) a record: every entry labeled, in order
    const kept = t[this.L]; if (kept !== undefined) return kept;
    const ls = t.map(() => null);
    for (const k of Object.keys(t)) { if (/^[0-9]+$/.test(k)) continue;
      const i = ls.findIndex((x, j) => x === null && t[j] === t[k]); if (i >= 0) ls[i] = k; }
    return ls;
  },
  /* (^ticket(761)) a tuple extended, e1 ... e2, as LabeledTuple.extension: e1's components in order, a label e2 also has
     taking e2's value; then e2's unlabeled components and its labels e1 lacks. Not tuples: the interpreter's is stuck. */
  ext(a, b) {
    const ok = x => Array.isArray(x) || this.isrec(x);
    if (!ok(a) || !ok(b)) this.indet("a tuple extension of something not a tuple");
    const la = this.labels(a), lb = this.labels(b), va = Array.isArray(a) ? a : Object.values(a), vb = Array.isArray(b) ? b : Object.values(b), by = new Map(), vs = [], ls = [];
    lb.forEach((l, i) => { if (l !== null) by.set(l, vb[i]); });
    la.forEach((l, i) => { vs.push(l !== null && by.has(l) ? by.get(l) : va[i]); ls.push(l); });
    lb.forEach((l, i) => { if (l === null || !la.includes(l)) { vs.push(vb[i]); ls.push(l); } });
    return this.tup(vs, ls);
  },
  /* (^ticket(847)) Hazel's == on Ints is this, so eq is kept small enough for the engine to inline where it compares numbers
     (Go's membership tests, mem(q, group)), and two objects go to eqo: with a record's case in eq itself, Go's run took 1.15
     times today's on the laptop, and 0.96 with it apart */
  eq(a, b) {
    if (a === b) return true;
    if (a === null || b === null || typeof a !== "object" || typeof b !== "object") return false;
    return this.eqo(a, b);
  },
  eqo(a, b) {
    if (Array.isArray(a)) { if (!Array.isArray(b) || a.length !== b.length) return false;
      for (let i = 0; i < a.length; i++) if (!this.eq(a[i], b[i])) return false; return true; }
    if (Array.isArray(b)) return false;
    if (this.isrec(a)) { if (!this.isrec(b)) return false; const ka = Object.keys(a); if (ka.length !== Object.keys(b).length) return false;   // (^ticket(847))
      for (const k of ka) if (!Object.prototype.hasOwnProperty.call(b, k) || !this.eq(a[k], b[k])) return false; return true; }
    if ("$c" in a) return ("$c" in b) && a.$c === b.$c && this.eq(a.$v, b.$v);
    if (!("$h" in b)) return false;   // (^ticket(909)) two lists, each cells or a segment or both
    const xs = this.arr(a), ys = this.arr(b);
    if (xs.length !== ys.length) return false;
    for (let i = 0; i < xs.length; i++) if (!this.eq(xs[i], ys[i])) return false;
    return true;
  },
  nomatch(where) { throw new Error("hazel-jit: no pattern matched in " + where); },
  /* a host method's answer: () where it gives none; and a call's arguments made elsewhere */
  unit(r) { return r === undefined ? [] : r; },
  args(a) { return Array.isArray(a) ? a : [a]; },
  /* (^ticket(769); Matthew, 2026-11-25: "arguments with holes. JIT code with holes.") A hole, or any value the interpreter
     has that compiled code cannot hold, is carried as an opaque object, {$opaque: k} (HazelJitValue.to_js): compiled code
     may store it, pass it and return it, never open it. A function's checked version (HazelJit.checked) asks these where it
     would look inside a value: op, an operand or a condition; no, a pattern's test; deep, a value given whole to an
     equality or a builtin; and meeting one, the run stops as indeterminate, so that call is the interpreter's, whose
     answer around a hole is the point of it. The unchecked version, which calls with no hole run, asks none of them. */
  op(x) { if (x !== null && typeof x === "object" && x.$opaque !== undefined) this.indet("a hole, opened"); return x; },
  no(x) { this.op(x); return true; },
  deep(x) { for (;;) { if (x === null || typeof x !== "object") return;
      if (x.$opaque !== undefined) this.indet("a hole, opened");
      if ("$h" in x) { if (x.$a !== undefined) { for (let i = x.$i; i < x.$a.length; i++) this.deep(x.$a[i]); return; }   // (^ticket(909)) a segment's elements
        this.deep(x.$h); x = x.$n; continue; }
      if (Array.isArray(x)) { for (const y of x) this.deep(y); return; }
      for (const k in x) this.deep(x[k]); return; } },
  dp(x) { this.deep(x); return x; },
  eqc(a, b) { this.deep(a); this.deep(b); return this.eq(a, b); },
  appendc(a, b) { for (let p = this.op(a); p !== null && p.$a === undefined; p = this.op(p.$n)) {} return this.append(a, b); },
  bc(name) { const c = this.bcs || (this.bcs = {}); return c[name] || (c[name] = (...xs) => this.b[name](...xs.map(x => this.dp(x)))); },
  /* (^ticket(769), step 2) a hole in compiled code: one frozen opaque value for its site (HazelJit.hole_site) */
  hole(k) { const h = this.hs || (this.hs = new Map()); let o = h.get(k); if (o === undefined) { o = Object.freeze({$opaque: k}); h.set(k, o); } return o; },
  /* (^ticket(757)) Int and Nat, exact as the interpreter's Bigint: a JS number while it is a safe integer, a BigInt past
     that; each result normalized (inorm), so equal values are one value and === compares them. Measured in Node against
     plain numbers: fib x1.6, list walks x0.7-0.9, arithmetic-heavy updates x3.7 (plain BigInt: x4.1, x1.5, x9.6) */
  inorm(r) { return r <= 9007199254740991n && r >= -9007199254740991n ? Number(r) : r; },
  iadd(a, b) { if (typeof a === "number" && typeof b === "number") { const r = a + b; if (r <= 9007199254740991 && r >= -9007199254740991) return r; } return this.inorm(BigInt(a) + BigInt(b)); },
  isub(a, b) { if (typeof a === "number" && typeof b === "number") { const r = a - b; if (r <= 9007199254740991 && r >= -9007199254740991) return r; } return this.inorm(BigInt(a) - BigInt(b)); },
  imul(a, b) { if (typeof a === "number" && typeof b === "number") { const r = a * b + 0; if (r <= 9007199254740991 && r >= -9007199254740991) return r; } return this.inorm(BigInt(a) * BigInt(b)); },
  ineg(a) { return typeof a === "number" ? (a === 0 ? 0 : -a) : this.inorm(-a); },
  /* toward zero, as Bigint's and BigInt's. (^ticket(891)) Math.trunc(a / b) is exact for safe integers: the quotient's rounding
     error is under |a / b| 2^-53, and a quotient that is not whole lies 1 / |b| or more from a whole number, so it cannot round to
     one when |a| < 2^53 (checked against BigInt on 2 million divisions); + 0, so never -0, which (a - a % b) / b gave for a
     negative divisor and no quotient (-1 / -2), as the interpreter's 0 is not; and half the time (Gnome world's step: idiv was
     a sixth of its compiled time) */
  idiv(a, b) { if (typeof a === "number" && typeof b === "number") { if (b === 0) this.invalid("DivideByZero"); return Math.trunc(a / b) + 0; }
    if (b === 0 || b === 0n) this.invalid("DivideByZero"); return this.inorm(BigInt(a) / BigInt(b)); },
  ipow(a, b) { if (b < 0) this.invalid("NegativeExponent"); return this.inorm(BigInt(a) ** BigInt(b)); },
  /* An operation the interpreter stops at with an error (Error: Divide by Zero, a stuck term): the compiled run stops
     too, and its caller falls back to the interpreter, which makes the stuck term (^ticket(759)) */
  invalid(err) { const e = new Error("hazel-jit: invalid operation: " + err); e.$invalid = err; throw e; },
  /* (^ticket(761)) undefined, reached: the interpreter's result is indeterminate there, so the compiled run stops and its
     caller falls back to the interpreter, as for an invalid operation. Not reached (List.head's empty case, on a list
     with a head), it costs nothing. */
  indet(what) { const e = new Error("hazel-jit: indeterminate: " + what); e.$indet = what; throw e; },
  /* (^ticket(758); Matthew, 2026-11-16: "Yes, 32 bits") An SInt has 32 bits, as in the interpreter (Atom.sint_fits): a
     result outside [-2^31, 2^31 - 1] stops the run at IntegerOverflow, where the interpreter's run is stuck at it. Exact for
     32-bit operands' sums; a product past 2^53 is not exact, but surely outside. (-0 is 0, as an int has no -0.) */
  s32(r) { if (r > 2147483647 || r < -2147483648) this.invalid("IntegerOverflow"); return r === 0 ? 0 : r; },
  sadd(a, b) { return this.s32(a + b); }, ssub(a, b) { return this.s32(a - b); },
  smul(a, b) { return this.s32(a * b); }, sneg(a) { return this.s32(-a); },
  /* (^ticket(759)) SInt's division and power, with the interpreter's errors; the least SInt by -1 overflows */
  sdiv(a, b) { if (b === 0) this.invalid("DivideByZero"); return this.s32(Math.trunc(a / b)); },
  spow(a, b) { if (b < 0) this.invalid("NegativeExponent"); return this.s32(a ** b); },
  /* (^ticket(763); Cyrus, 2026-11-13: "We need a way to limit compiled hazel functions that diverge --- we need a step
     limit. esp if we continue to optimize by including certain jit-compiled hazel functions into the main thread") Each
     compiled function counts its call (fuel, exact) and every 16384 calls reads the clock (deadline): a run past either
     throws, and its caller falls back to the interpreter. None by default; a caller sets a budget for one run (limit) and
     takes it off after (unlimit). (Endless recursion overflows JS's stack first, a RangeError, also thrown; what the budget
     catches is a run that is finite but long, fib(45), as the interpreter's own timer does.) */
  fuel: Number.MAX_SAFE_INTEGER,
  deadline: Infinity,
  limit(fuel, ms) { this.fuel = fuel; this.deadline = ms === null ? Infinity : performance.now() + ms; },
  unlimit() { this.fuel = Number.MAX_SAFE_INTEGER; this.deadline = Infinity; },
  out() { const e = new Error(this.fuel < 0 ? "hazel-jit: step limit (the run's calls)" : "hazel-jit: step limit (the run's time)"); e.$limit = true; throw e; },
  /* (^ticket(722)) a slide's run with its livelits' models as parameters: params, when set, maps a model's id to its
     value, in place of the literal the program holds; samples, when set, gets each livelit use's view answer, by its
     projector's id, as the interpreter samples it */
  params: null,
  samples: null,
  param(id, v) { const p = this.params; return p !== null && Object.prototype.hasOwnProperty.call(p, id) ? p[id] : v; },
  sample(id, v) { if (this.samples !== null) this.samples[id] = v; return v; },
  /* Probes. probes: when set, each probe adds [id, start, end, value, captured variables, call stack].
     cs: the current call stack as a linked list {i: call id, u: the rest}, innermost call first.
     t: the probe step counter. */
  probes: null,
  cs: null,
  t: 0,
  probe(k, t0, env, v) { if (this.probes !== null) this.probes.push([k, t0, this.t++, v, env, this.cs]); return v; },
  enter(k, v) { this.cs = {i: k, u: this.cs}; return v; },
  leave(cs, v) { this.cs = cs; return v; },
  reach(why) { throw new Error("hazel-jit: not compiled, and reached: " + why); },
  missing(why) { const f = () => { throw new Error("hazel-jit: not compiled: " + why); }; f.$missing = why; return f; },
  /* (^ticket(853)) d: a named function's direct form, its tuple's parts as JS arguments (func), or undefined; every
     function has the property, so every function has one shape */
  fn(f, k, e, d) { f.$k = k; f.$e = e; f.$d = d; return f; },
  /* (^ticket(853)) a call with its tuple written out, of a function not known where it is compiled: the parts as JS
     arguments to its direct form if it has one, or the tuple, as before */
  c2(f, a, b) { const d = f.$d; return d !== undefined ? d(a, b) : f([a, b]); },
  c3(f, a, b, c) { const d = f.$d; return d !== undefined ? d(a, b, c) : f([a, b, c]); },
  c4(f, a, b, c, e) { const d = f.$d; return d !== undefined ? d(a, b, c, e) : f([a, b, c, e]); },
  c5(f, a, b, c, e, g) { const d = f.$d; return d !== undefined ? d(a, b, c, e, g) : f([a, b, c, e, g]); },
  c6(f, a, b, c, e, g, h) { const d = f.$d; return d !== undefined ? d(a, b, c, e, g, h) : f([a, b, c, e, g, h]); },
  b: {
    /* (^ticket(722)) %splice_value((model, id)): the value inside the model's SpliceRef((id, v)), found as the
       interpreter's BuiltinsADT.splice_value finds it, first in a walk from the root, left to right */
    "%splice_value": ([model, id]) => {
      const find = x => {
        if (x === null || typeof x !== "object") return undefined;
        if (Array.isArray(x)) { for (const y of x) { const r = find(y); if (r !== undefined) return r; } return undefined; }
        if ("$c" in x) {
          if (x.$c === "SpliceRef" && Array.isArray(x.$v) && x.$v[0] === id) return x.$v[1];
          return "$v" in x ? find(x.$v) : undefined;
        }
        if ("$h" in x) for (let p = x; p !== null;) {   // (^ticket(909)) cells, then perhaps a segment
          if (p.$a !== undefined) { for (let i = p.$i; i < p.$a.length; i++) { const r = find(p.$a[i]); if (r !== undefined) return r; } break; }
          const r = find(p.$h); if (r !== undefined) return r; p = p.$n; }
        return undefined;
      };
      const r = find(model);
      if (r === undefined) throw new Error("hazel-jit: %splice_value: no ref " + id);
      return r;
    },
    string_of_int: n => String(n), string_of_sint: n => String(n), string_of_nat: n => String(n),
    string_of_bool: b => String(b),
    /* OCaml's string_of_float as js_of_ocaml runs it (the interpreter in the browser): %.12g by caml_format_float's own steps
       (JavaScript's toExponential and toFixed, so its roundings), the sign apart, then a dot if all is digits ("3." for 3) */
    string_of_float: x0 => { let x = x0, s; const neg = x < 0 || (x === 0 && 1 / x === -Infinity); if (neg) x = -x;
      if (Number.isNaN(x)) s = "nan"; else if (!Number.isFinite(x)) s = "inf";
      else { const prec = 12; s = x.toExponential(prec - 1); const j = s.indexOf("e"), exp = +s.slice(j + 1);
        if (exp < -4 || x >= 1e21 || x.toFixed(0).length > prec) { let i = j - 1; while (s.charAt(i) === "0") i--; if (s.charAt(i) === ".") i--;
          s = s.slice(0, i + 1) + s.slice(j); i = s.length; if (s.charAt(i - 3) === "e") s = s.slice(0, i - 1) + "0" + s.slice(i - 1); }
        else { let p = prec; if (exp < 0) { p -= exp + 1; s = x.toFixed(p); } else while ((s = x.toFixed(p)).length > prec + 1) p--;
          if (p) { let i = s.length - 1; while (s.charAt(i) === "0") i--; if (s.charAt(i) === ".") i--; s = s.slice(0, i + 1); } } }
      if (neg) s = "-" + s; for (let i = 0; i < s.length; i++) { const c = s.charCodeAt(i); if (!(c === 45 || (c >= 48 && c <= 57))) return s; } return s + "."; },
    float_of_int: n => Number(n), float_of_sint: n => n, float_of_nat: n => Number(n),
    int_of_float: f => { if (!Number.isFinite(f)) throw new Error("hazel-jit: invalid operation: int_of_float"); const t = Math.trunc(f); return Number.isSafeInteger(t) ? t : BigInt(t); },
    /* (^ticket(758)) into an SInt only what fits in 32 bits, as Atom.convert: else IntegerTooBig */
    sint_of_float: f => { const t = Math.trunc(f); if (!(t >= -2147483648 && t <= 2147483647)) { const e = new Error("hazel-jit: invalid operation: IntegerTooBig"); e.$invalid = "IntegerTooBig"; throw e; } return t === 0 ? 0 : t; },
    int_of_sint: n => n,
    sint_of_int: n => { if (n > 2147483647 || n < -2147483648) { const e = new Error("hazel-jit: invalid operation: IntegerTooBig"); e.$invalid = "IntegerTooBig"; throw e; } return Number(n); },
    /* (Cyrus's review of #2859, bug 5: BigInt and Number took strings the interpreter does not, " 5" and "", and missed
       ones it does, "1_000") the decimal forms read here, underscores dropped; any other stops, and the interpreter answers */
    int_of_string: s => { let r; try { if (!/^-?[0-9][0-9_]*$/.test(s)) throw 0; r = BigInt(s.replace(/_/g, "")); } catch (_) { const e = new Error("hazel-jit: invalid operation: InvalidOfString"); e.$invalid = "InvalidOfString"; throw e; }
      return r <= 9007199254740991n && r >= -9007199254740991n ? Number(r) : r; },
    float_of_string: s => { if (!/^-?[0-9][0-9_]*(\.[0-9_]*)?([eE][-+]?[0-9][0-9_]*)?$/.test(s)) { const e = new Error("hazel-jit: invalid operation: InvalidOfString"); e.$invalid = "InvalidOfString"; throw e; } return Number(s.replace(/_/g, "")); },
    /* (^ticket(761), found 11-16: s.length counted UTF-16 units, so string_length("\u{1F44B}") was 2 here and 1 in
       Hazel) a string's length, and string_sub's offsets, in graphemes, as HazelString has them (Intl.Segmenter, its
       reference); an ASCII string without a carriage return is its own graphemes, Unicode.length's fast path */
    string_length: s => /^[\x00-\x0c\x0e-\x7f]*$/.test(s) ? s.length : Array.from(new Intl.Segmenter(undefined, { granularity: "grapheme" }).segment(s)).length,
    string_sub: ([s, i, n]) => { const g = Array.from(new Intl.Segmenter(undefined, { granularity: "grapheme" }).segment(s), x => x.segment);
      if (typeof i === "bigint" || typeof n === "bigint" || i < 0 || n < 0 || i > g.length || n > g.length - i) { const e = new Error("hazel-jit: invalid operation: IndexOutOfBounds"); e.$invalid = "IndexOutOfBounds"; throw e; }
      return g.slice(i, i + n).join(""); },
    /* a literal separator; the empty one splits into graphemes */
    string_split: ([sep, s]) => { const p = sep === "" ? Array.from(new Intl.Segmenter(undefined, { granularity: "grapheme" }).segment(s), x => x.segment) : s.split(sep);
      return p.length === 0 ? null : { $h: p[0], $n: undefined, $a: p, $i: 0 }; },   // (^ticket(909)) a segment
    string_uppercase: s => s.toUpperCase(), string_lowercase: s => s.toLowerCase(),
    string_trim: s => s.trim(),
    /* (^ticket(761), the sweep's most frequent missing builtins) as HazelString has them: a pattern a JS RegExp with the
       u flag (without it where u will not compile), global; a string's offsets in grapheme clusters, by Intl.Segmenter */
    string_match: ([p, s]) => { const re = (q => { try { return new RegExp(q, "gu"); } catch (e) { return new RegExp(q, "g"); } })(p); re.lastIndex = 0; return re.test(s); },
    string_replace: ([p, s, by]) => s.replace((q => { try { return new RegExp(q, "gu"); } catch (e) { return new RegExp(q, "g"); } })(p), by.split("$").join("$$")),
    string_search: ([p, s, start]) => {
      if (typeof start === "bigint" || start > 2147483647 || start < -2147483648) return -1;
      const g = (t => Array.from(new Intl.Segmenter(undefined, { granularity: "grapheme" }).segment(t), x => x.segment))(s), n = g.length, k = start < 0 ? 0 : start > n ? n : start;
      let u = 0; for (let i = 0; i < k; i++) u += g[i].length;
      const re = (q => { try { return new RegExp(q, "gu"); } catch (e) { return new RegExp(q, "g"); } })(p); re.lastIndex = u; const m = re.exec(s);
      if (m === null) return -1;
      if (m.index <= 0) return 0;
      let acc = 0; for (let i = 0; i < n; i++) { acc += g[i].length; if (acc > m.index) return i; } return n;
    },
    string_join: ([sep, xs]) => { const a = []; for (let p = xs; p !== null;) { if (p.$a !== undefined) { for (let i = p.$i; i < p.$a.length; i++) a.push(p.$a[i]); break; } a.push(p.$h); p = p.$n; } return a.join(sep); },
    string_escaped: s => {
      let out = "";
      for (const c of s) {
        const k = c.charCodeAt(0);
        out += c === "\\" ? "\\\\" : c === "\"" ? "\\\"" : c === "\n" ? "\\n" : c === "\t" ? "\\t" : c === "\r" ? "\\r" : c === "\b" ? "\\b"
          : (k < 0x20 || k === 0x7f) ? "\\" + String(k).padStart(3, "0") : c;
      }
      return out;
    },
    string_capitalize: s => { const g = (t => Array.from(new Intl.Segmenter(undefined, { granularity: "grapheme" }).segment(t), x => x.segment))(s); return g.length ? g[0].toUpperCase() + g.slice(1).join("") : s; },
    string_uncapitalize: s => { const g = (t => Array.from(new Intl.Segmenter(undefined, { granularity: "grapheme" }).segment(t), x => x.segment))(s); return g.length ? g[0].toLowerCase() + g.slice(1).join("") : s; },
    omit_all_labels: t => Array.isArray(t) ? Array.from(t) : t !== null && typeof t === "object" && !("$h" in t) && !("$c" in t) ? Object.values(t) : t,
    /* (^ticket(761)) BuiltinsTupleOperations' label builtins: a tuple, then label literals ({lab: name}); a label the
       tuple lacks stops the run (the interpreter's projection is stuck there), as an invalid operation's does */
    project_labels: ([t, ...ls]) => ls.map(({ lab }) => { if (t === null || typeof t !== "object" || !Object.prototype.hasOwnProperty.call(t, lab)) { const e = new Error("hazel-jit: indeterminate: a projection by " + lab); e.$indet = lab; throw e; } return t[lab]; }),
    select_labels: ([t, ...ls]) => { const vs = ls.map(({ lab }) => { if (t === null || typeof t !== "object" || !Object.prototype.hasOwnProperty.call(t, lab)) { const e = new Error("hazel-jit: indeterminate: a projection by " + lab); e.$indet = lab; throw e; } return t[lab]; });
      if (ls.length) { const o = {}; ls.forEach(({ lab }, i) => { o[lab] = vs[i]; }); return o; } return vs; },   // (^ticket(847)) every entry labeled: a record
    /* (^ticket(761)) from_lvs: a list of (label = String, value = v), as a tuple with those labels, in order
       (BuiltinsTupleOperations); one entry is a tuple of one, none the empty tuple */
    from_lvs: l => { const vs = [], ks = [];
      const es = []; for (let p = l; p !== null;) { if (p.$a !== undefined) { for (let i = p.$i; i < p.$a.length; i++) es.push(p.$a[i]); break; } es.push(p.$h); p = p.$n; }
      for (const e of es) { const k = e.label; vs.push(e.value);
        ks.push(k === "length" || k === "__proto__" || k[0] === "$" ? "$" + k : k); }
      if (ks.length) { const o = {}; ks.forEach((k, i) => { o[k] = vs[i]; }); return o; } return vs; },   // (^ticket(847)) every entry labeled: a record
    /* (^ticket(761), found by the slides' check) to_lvs: a tuple's labeled entries as a list of (label = String,
       value = v), in order (BuiltinsTupleOperations); an unlabeled entry, or not a tuple, and the interpreter's is stuck */
    to_lvs: t => {
      const stuck = () => { const e = new Error("hazel-jit: indeterminate: to_lvs"); e.$indet = "to_lvs"; throw e; };
      // (^ticket(847)) a record: its keys in order, each entry a record (label, value) too
      if (t !== null && typeof t === "object" && !Array.isArray(t)) { const es = Object.keys(t).map(k => ({ label: k.length > 1 && k[0] === "$" ? k.slice(1) : k, value: t[k] }));
        return es.length === 0 ? null : { $h: es[0], $n: undefined, $a: es, $i: 0 }; }   // (^ticket(909)) a segment
      if (!Array.isArray(t)) stuck();
      const ls = t.map(() => null);
      for (const k of Object.keys(t)) { if (/^[0-9]+$/.test(k)) continue; const i = ls.findIndex((x, j) => x === null && t[j] === t[k]); if (i >= 0) ls[i] = k; }
      if (ls.some(l => l === null)) stuck();
      const es = [];
      for (let i = 0; i < t.length; i++) { const k = ls[i], name = k.length > 1 && k[0] === "$" ? k.slice(1) : k;
        es.push({ label: name, value: t[i] }); }
      return es.length === 0 ? null : { $h: es[0], $n: undefined, $a: es, $i: 0 }; },   // (^ticket(909)) a segment
    omit_labels: ([t, ...ls]) => { const drop = new Set(ls.map(({ lab }) => lab)), vs = [], out = [];
      // (^ticket(847)) a record's labels are its keys; what is left, every entry labeled, is a record again
      if (t !== null && typeof t === "object" && !Array.isArray(t)) { const o = {}; let n = 0; for (const k of Object.keys(t)) if (!drop.has(k)) { o[k] = t[k]; n++; } return n ? o : []; }
      const tl = t.map(() => null);
      for (const k of Object.keys(t)) { if (/^[0-9]+$/.test(k)) continue; const i = tl.findIndex((x, j) => x === null && t[j] === t[k]); if (i >= 0) tl[i] = k; }
      t.forEach((v, i) => { if (tl[i] === null || !drop.has(tl[i])) { vs.push(v); out.push(tl[i]); } });
      if (out.length && out.every(l => l !== null)) { const o = {}; out.forEach((l, i) => { o[l] = vs[i]; }); return o; }
      out.forEach((l, i) => { if (l !== null) vs[l] = vs[i]; }); if (out.some(l => l !== null)) vs[Symbol.for("hazel-jit.labels")] = out; return vs; },
    /* the compare builtins (BuiltinsADT.of_atom_compare), Lt, Eq or Gt as Atom.compare_of_cls has them: Int, SInt, Nat by
       value (a number and a BigInt compare as they are); Float as OCaml's Float.compare, nan equal to itself and below
       every other float; String as String.compare, byte by byte in UTF-8, which is code point order */
    int_compare: ([a, b]) => ({ $c: a < b ? "Lt" : a > b ? "Gt" : "Eq" }),
    sint_compare: ([a, b]) => ({ $c: a < b ? "Lt" : a > b ? "Gt" : "Eq" }),
    nat_compare: ([a, b]) => ({ $c: a < b ? "Lt" : a > b ? "Gt" : "Eq" }),
    float_compare: ([a, b]) => { const x = a !== a, y = b !== b;
      return { $c: x ? (y ? "Eq" : "Lt") : y ? "Gt" : a < b ? "Lt" : a > b ? "Gt" : "Eq" }; },
    string_compare: ([a, b]) => { const x = Array.from(a, ch => ch.codePointAt(0)), y = Array.from(b, ch => ch.codePointAt(0));
      for (let i = 0; i < x.length && i < y.length; i++) if (x[i] !== y[i]) return { $c: x[i] < y[i] ? "Lt" : "Gt" };
      return { $c: x.length < y.length ? "Lt" : x.length > y.length ? "Gt" : "Eq" }; },
    invert_ord: o => o.$c === "Lt" ? { $c: "Gt" } : o.$c === "Gt" ? { $c: "Lt" } : o,
    abs: n => typeof n === "number" ? Math.abs(n) : (n < 0n ? -n : n), abs_float: Math.abs, ceil: Math.ceil, floor: Math.floor, round: x => x < 0 ? -Math.round(-x) : Math.round(x),   /* (Cyrus's review, bug 4: OCaml's Float.round, halves away from zero; Math.round takes them up) */
    sqrt: Math.sqrt, exp: Math.exp, log: Math.log, log10: Math.log10,
    sin: Math.sin, cos: Math.cos, tan: Math.tan, asin: Math.asin, acos: Math.acos, atan: Math.atan,
    atan2: ([y, x]) => Math.atan2(y, x),
    float_min: ([a, b]) => Math.min(a, b), float_max: ([a, b]) => Math.max(a, b),
    int_mod: ([a, b]) => { if (b === 0 || b === 0n) { const e = new Error("hazel-jit: invalid operation: DivideByZero"); e.$invalid = "DivideByZero"; throw e; }
      if (typeof a === "number" && typeof b === "number") return a % b; const r = BigInt(a) % BigInt(b); return r <= 9007199254740991n && r >= -9007199254740991n ? Number(r) : r; },
    sint_mod: ([a, b]) => { if (b === 0) { const e = new Error("hazel-jit: invalid operation: DivideByZero"); e.$invalid = "DivideByZero"; throw e; } return a % b; },
    float_mod: ([a, b]) => a % b,
    to_fixed: ([x, n]) => x.toFixed(Math.min(Math.max(Number(n), 0), 20)),
    fst: p => p[0], snd: p => p[1],
    /* (^ticket(915), trial/915-cells) arrays, cells and actions (BuiltinsAct): an action is a function of nothing, done
       when called; action mode (act, below) compiles one written out to statements on the arrays instead */
    floats32: n => new Float32Array(n), bytes: n => new Uint8Array(n), ints32: n => new Int32Array(n),
    size: a => a.length,
    /* (trial/915-cells-fields) the builtins here are given no $R (new Function("$R", ...) binds it in compiled code
       only), so each says what it needs: the index or field there, else IndexOutOfBounds */
    peek: ([a, i]) => { if (i >>> 0 < a.length) return a[i]; const e = new Error("hazel-jit: invalid operation: IndexOutOfBounds"); e.$invalid = "IndexOutOfBounds"; throw e; },
    cell: ([a, i]) => ({$cell: a, $i: i}),
    get: c => () => { const a = c.$cell, i = c.$i; if (typeof i === "string" ? Object.prototype.hasOwnProperty.call(a, i) : i >>> 0 < a.length) return a[i]; const e = new Error("hazel-jit: invalid operation: IndexOutOfBounds"); e.$invalid = "IndexOutOfBounds"; throw e; },
    set: ([c, v]) => () => { const a = c.$cell, i = c.$i; if (!(typeof i === "string" ? Object.prototype.hasOwnProperty.call(a, i) : i >>> 0 < a.length)) { const e = new Error("hazel-jit: invalid operation: IndexOutOfBounds"); e.$invalid = "IndexOutOfBounds"; throw e; } a[i] = v; return []; },
    pure: v => () => v,
    bind: ([m, k]) => () => k(m())(),
    each: ([i, j, f]) => () => { for (let c = i; c < j; c++) f(c)(); return []; },
    run_act: m => m(),
    /* (trial/915-cells-fields) a record that can be written: a plain object, obj a shallow copy of the record (so the
       record stays a value), field its field's cell, fields a copy of it, read when the action runs */
    obj: r => { if (r !== null && typeof r === "object" && !Array.isArray(r) && !("$h" in r) && !("$c" in r) && !("$opaque" in r) && !ArrayBuffer.isView(r) && !("$cell" in r)) return Object.assign({}, r);
      const e = new Error("hazel-jit: indeterminate: obj of a value that is not a record"); e.$indet = "obj"; throw e; },
    field: ([o, k]) => ({$cell: o, $i: k === "length" || k === "__proto__" || k[0] === "$" ? "$" + k : k}),
    fields: o => () => Object.assign({}, o),
    /* a host's function that runs a Hazel function's action each time the host calls it: one argument as it is,
       several as a tuple, none as (); its answer the action's, none for () */
    /* (tickets 926-930, ^report(82)) what the host's last code waits on: a host's exception caught (not hazel-jit's own), the host's
       globals and its new, a field that may be missing or null, a copy with fields changed, numbers and strings as JavaScript's */
    /* (a host's exception is caught; hazel-jit's own are not: an invalid operation, an indeterminate value, the step
       limit, a pattern with no match, code not compiled, each of which stops the run or falls back to the interpreter) */
    try_act: ([m, d]) => () => { try { return m(); } catch (e) { if (e && (e.$invalid || e.$indet || e.$limit || String(e.message).startsWith("hazel-jit:"))) throw e; return d; } },
    try_catch: ([m, h]) => () => { try { return m(); } catch (e) { if (e && (e.$invalid || e.$indet || e.$limit || String(e.message).startsWith("hazel-jit:"))) throw e; const r = h(String((e && e.message) || e)); return typeof r === "function" ? r() : r; } },
    try_finally: ([m, f]) => () => { try { return m(); } finally { const r = f; if (typeof r === "function") r(); } },
    host: name => () => globalThis[name],
    construct: ([c, a]) => () => Reflect.construct(c, Array.isArray(a) ? a : [a]),
    defined: ([o, k]) => () => o != null && o[k] !== undefined && o[k] !== null,
    field_or: ([o, k, d]) => () => { const v = o == null ? undefined : o[k]; return v === undefined || v === null ? d : v; },
    obj_with: ([o, r]) => () => Object.assign({}, o, r),
    js_string: x => String(x),
    js_number: s => Number(s),
    to_fixed: ([x, n]) => x.toFixed(n),
    callback: f => (...xs) => { const m = f(xs.length === 1 ? xs[0] : xs); const r = typeof m === "function" ? m() : m; return Array.isArray(r) && r.length === 0 ? undefined : r; },
    /* a host's method called when the action runs: args a tuple (an array), () (none) or one value */
    call: ([o, k, a]) => () => { const f = o == null ? undefined : o[k]; if (typeof f !== "function") { const e = new Error("hazel-jit: invalid operation: no method " + k); e.$invalid = "NoMethod"; throw e; }
      const r = f.apply(o, Array.isArray(a) ? a : [a]); return r === undefined ? [] : r; },
    /* (trial/915-cells-fields) a run with a scope: its types erased, the actions above */
    run_in: m => m(),
    floats32_in: n => () => new Float32Array(n),
    pure_in: v => () => v,
    bind_in: ([m, k]) => () => k(m())(),
    lift_in: m => m,
    cell_in: ([a, i]) => ({$cell: a, $i: i}),
    get_in: c => () => { const a = c.$cell, i = c.$i; if (typeof i === "string" ? Object.prototype.hasOwnProperty.call(a, i) : i >>> 0 < a.length) return a[i]; const e = new Error("hazel-jit: invalid operation: IndexOutOfBounds"); e.$invalid = "IndexOutOfBounds"; throw e; },
    set_in: ([c, v]) => () => { const a = c.$cell, i = c.$i; if (!(typeof i === "string" ? Object.prototype.hasOwnProperty.call(a, i) : i >>> 0 < a.length)) { const e = new Error("hazel-jit: invalid operation: IndexOutOfBounds"); e.$invalid = "IndexOutOfBounds"; throw e; } a[i] = v; return []; },
    is_nan: Number.isNaN, is_finite: Number.isFinite,
    pi: Math.PI, infinity: Infinity, neg_infinity: -Infinity, nan: NaN
  }
}|};
  /* the builtins Runtime.source has, by name */
  let builtins = [
    "%splice_value",
    "string_of_int",
    "string_of_sint",
    "string_of_nat",
    "string_of_bool",
    "string_of_float",
    "float_of_int",
    "float_of_sint",
    "float_of_nat",
    "int_of_float",
    "sint_of_float",
    "int_of_sint",
    "sint_of_int",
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
    "sint_mod",
    "float_mod",
    "to_fixed",
    "fst",
    "snd",
    "is_nan",
    "is_finite",
    "floats32",
    "bytes",
    "ints32",
    "size",
    "peek",
    "cell",
    "get",
    "set",
    "pure",
    "bind",
    "each",
    "run_act",
    "obj",
    "field",
    "fields",
    "call",
    "callback",
    "try_act",
    "try_catch",
    "try_finally",
    "host",
    "construct",
    "defined",
    "field_or",
    "obj_with",
    "js_string",
    "js_number",
    "to_fixed",
    "run_in",
    "floats32_in",
    "pure_in",
    "bind_in",
    "lift_in",
    "cell_in",
    "get_in",
    "set_in",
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
  } else if (Float.equal(f, Float.infinity)) {
    "Infinity";
  } else if (Float.equal(f, Float.neg_infinity)) {
    "(-Infinity)";
  } else {
    let s = Printf.sprintf("%.17g", f);
    Float.(f < 0.) ? "(" ++ s ++ ")" : s;
  };
let js_bigint = (n: Bigint.t): string => {
  let s = Bigint.to_string(n);
  String.is_prefix(s, ~prefix="-") ? "(" ++ s ++ ")" : s;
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
      String.is_prefix(s, ~prefix="-") ? "(" ++ s ++ ")" : s;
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
  /* (^ticket(853)) the JS names bound to a named function that has a direct form (func), with how many parts its tuple
     has: a call of one with its tuple written out passes the parts as JS arguments */
  direct: Stdlib.Hashtbl.t(string, int),
  /* (^ticket(853)) each constructor without an argument the code builds, by name: the constant made once for it */
  nullary: Stdlib.Hashtbl.t(string, string),
  /* (^ticket(853)) each record written out whose entries are all variables, by its term's id: its labels and their JS
     names (a module as dev lowers it, lets ending in a record of its members); and the JS names bound to one, so a
     member read by its label is the member's own variable */
  record_lits: Stdlib.Hashtbl.t(string, list((string, string))),
  records: Stdlib.Hashtbl.t(string, list((string, string))),
};

/* (^ticket(853)) where a recursive function's call of itself in tail position puts its argument: its one parameter, or,
   for a direct form, each part of the tuple in its own */
type self_target =
  | SelfArg(string)
  | SelfParams(list(string));

/* (^ticket(853)) a tuple pattern whose every entry is unlabeled, of two or more: a function with it as its parameter has a
   direct form, the parts its JS parameters */
let rec direct_params = (p: Pat.t): option(list(Pat.t)) =>
  switch (Pat.term_of(p)) {
  | Parens(p)
  | Asc(p, _) => direct_params(p)
  | Tuple(ps)
      when
        List.length(ps) >= 2
        && List.for_all(ps, ~f=(p: Pat.t) =>
             switch (Pat.term_of(p)) {
             | TupLabel(_) => false
             | _ => true
             }
           ) =>
    Some(ps)
  | _ => None
  };
/* the parts of a tuple written out, every entry unlabeled, of two or more */
let rec literal_parts = (e: Exp.t): option(list(Exp.t)) =>
  switch (Exp.term_of(e)) {
  | Parens(e) => literal_parts(e)
  | Tuple(es)
      when
        List.length(es) >= 2
        && List.for_all(es, ~f=(e: Exp.t) =>
             switch (Exp.term_of(e)) {
             | TupLabel(_) => false
             | _ => true
             }
           ) =>
    Some(es)
  | _ => None
  };
let rec fix_name = (p: Pat.t): option(string) =>
  switch (Pat.term_of(p)) {
  | Var(x) => Some(x)
  | Parens(p)
  | Asc(p, _) => fix_name(p)
  | _ => None
  };
/* how many parts a term's direct form takes, when it is a named function that has one: a function of a tuple pattern,
   or a recursive definition of one (as named and FixF compile them) */
let rec direct_arity = (e: Exp.t): option(int) =>
  switch (Exp.term_of(e)) {
  | Parens(e)
  | TypFun(_, e, _)
  | Asc(e, _) => direct_arity(e)
  | Fun(p, _, _, _) => Option.map(direct_params(p), ~f=List.length)
  | FixF(p, body, _) when Option.is_some(fix_name(p)) =>
    let rec fun_of = (e: Exp.t) =>
      switch (Exp.term_of(e)) {
      | Parens(e)
      | TypFun(_, e, _)
      | Asc(e, _) => fun_of(e)
      | Fun(p, _, _, _) => Option.map(direct_params(p), ~f=List.length)
      | _ => None
      };
    fun_of(body);
  | _ => None
  };
/* (^ticket(851)) the entries at positions is (ascending) of the tuple at v, read by position: unlabeled in the value too,
   or the run is the interpreter's */
let positional_guard = (v: string, is: list(int)): string =>
  "Array.isArray("
  ++ v
  ++ ") ? ("
  ++ v
  ++ "[$R.L] === undefined || $R.nolab("
  ++ v
  ++ ", ["
  ++ String.concat(~sep=", ", List.map(is, ~f=string_of_int))
  ++ "])) : $R.indet(\"a pattern by position against a labeled entry\")";
/* (^ticket(853)) a name bound to a named function with a direct form (p a name, e such a function), in lex' as the
   binding compiles it: its calls with the tuple written out go to the direct form */
let note_direct =
    (st: state, p: Pat.t, e: Exp.t, lex': list((string, string))): unit =>
  switch (fix_name(p), direct_arity(e)) {
  | (Some(x), Some(k)) =>
    switch (List.Assoc.find(lex', ~equal=String.equal, x)) {
    | Some(j) => Stdlib.Hashtbl.replace(st.direct, j, k)
    | None => ()
    }
  | _ => ()
  };

/* (^ticket(853)) a name bound to a record of variables (p a name; e, through its lets and sequences, ends in such a
   record, written out in this same JS function), in lex' as the binding compiles it: a read of its member by label is the
   member's own variable. The variables are declared in this function or around it, so wherever the name is seen, they
   are; each is assigned once, where it is bound, so it holds what the record holds. */
let note_record =
    (st: state, p: Pat.t, e: Exp.t, lex': list((string, string))): unit =>
  switch (fix_name(p)) {
  | Some(x) =>
    let rec tail_of = (e: Exp.t): Exp.t =>
      switch (Exp.term_of(e)) {
      | Let(_, _, e2) => tail_of(e2)
      | Seq(_, b) => tail_of(b)
      | Parens(e)
      | Asc(e, _)
      | TyAlias(_, _, e) => tail_of(e)
      | _ => e
      };
    switch (
      Stdlib.Hashtbl.find_opt(
        st.record_lits,
        Id.to_string(Exp.rep_id(tail_of(e))),
      ),
      List.Assoc.find(lex', ~equal=String.equal, x),
    ) {
    | (Some(fields), Some(j)) =>
      Stdlib.Hashtbl.replace(st.records, j, fields)
    | _ => ()
    };
  | None => ()
  };

let note_alias = (st: state, tp: TPat.t, ty: Typ.t): unit =>
  switch (tp.term) {
  | Var(x) => Stdlib.Hashtbl.replace(st.aliases, TyVar.written(x), ty)
  | _ => ()
  };

let note_ctor = (st: state, name: string, t: option(option(Typ.t))): unit => {
  let t =
    switch (t) {
    | Some(Some(t)) => Some(t)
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

/* a builtin that is exactly one of JavaScript's own functions (Runtime's string_of_int is n => String(n)), written
   as that function, not looked up in the builtins' table: a number made into text at every write in a hot loop went
   through the table three times */
let native_builtin = (name: string): option(string) =>
  switch (name) {
  | "string_of_int"
  | "string_of_sint"
  | "string_of_nat"
  | "string_of_bool" => Some("String")
  | "float_of_int"
  | "float_of_nat" => Some("Number")
  | _ => None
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

/* (^ticket(765), found compiling hazeljs-oracles' I Ching, whose module Lines has a member named length) A label is a
   property of its tuple's JS array, as is a module's member. A label an array already has a use for, length (which holds
   only a number: a function there threw "Invalid array length") and __proto__ (its prototype), is kept under the key
   "$" ++ label instead, and so is any label beginning with $, to keep keys and labels one to one. Every place a label
   meets JS uses these: the compile here, HazelJitValue both ways, the agreement harness. */
/* an operator's builtin (Operators.builtins: int_plus, float_lt, string_concat ...) as the Hazel function it is,
   fun (a, b) -> a op b */
let op_fun = (name: string): option(Exp.t) =>
  List.find(Operators.all_of_op_bin, ~f=(op: Operators.op_bin) =>
    String.equal(Operators.op_name(op), name)
  )
  |> Option.map(~f=(op: Operators.op_bin) => {
       let (a, b) = ("op$a", "op$b");
       Exp.fresh(
         Fun(
           Pat.fresh(Tuple([Pat.fresh(Var(a)), Pat.fresh(Var(b))])),
           Exp.fresh(BinOp(op, Exp.fresh(Var(a)), Exp.fresh(Var(b)))),
           None,
           None,
         ),
       );
     });
let label_key = (l: string): string =>
  String.equal(l, "length")
  || String.equal(l, "__proto__")
  || String.is_prefix(l, ~prefix="$")
    ? "$" ++ l : l;
/* (^ticket(847)) the names every plain object has from Object.prototype (__proto__ is kept under another key, above) */
let object_prototype_names = [
  "constructor",
  "hasOwnProperty",
  "isPrototypeOf",
  "propertyIsEnumerable",
  "toLocaleString",
  "toString",
  "valueOf",
  "__defineGetter__",
  "__defineSetter__",
  "__lookupGetter__",
  "__lookupSetter__",
];
/* a JS name, as a variable compiles (x$12, or a builtin's name): read twice, it is read the same */
let is_js_name = (s: string): bool =>
  String.length(s) > 0
  && String.for_alli(s, ~f=(i, c) =>
       Char.is_alpha(c)
       || Char.equal(c, '_')
       || Char.equal(c, '$')
       || i > 0
       && Char.is_digit(c)
     );
let label_of_key = (k: string): string =>
  String.length(k) > 1 && Char.equal(k.[0], '$')
    ? String.sub(k, ~pos=1, ~len=String.length(k) - 1) : k;

let label_of = (e: Exp.t): option(string) =>
  switch (Exp.term_of(e)) {
  | Label(name) => Some(name)
  | _ => None
  };
let rec pat_label_of = (p: Pat.t): option(string) =>
  switch (Pat.term_of(p)) {
  | Label(name) => Some(name)
  | Parens(p) => pat_label_of(p)
  | _ => None
  };
/* (^ticket(761)) an explicitly unlabeled entry, (_=e): to the interpreter a value form, TupLabel(ExplicitNonlabel, e),
   which a pattern (_=p) matches as an unlabeled entry (Unboxing: no label on either side). Here it is the entry
   itself: an unlabeled component of a tuple, and alone a tuple of one, a JS array of one, as project_labels makes */
/* a label that is a hole, (?=1, 2): a hole, as the rule has it, not a limit */
let label_hole = (l: Exp.t): unit =>
  switch (Exp.term_of(l)) {
  | EmptyHole
  | MultiHole(_)
  | Invalid(_) => unsupported("a hole")
  | _ => ()
  };
let is_nonlabel = (l: Exp.t): bool =>
  switch (Exp.term_of(l)) {
  | ExplicitNonlabel => true
  | _ => false
  };
let pat_is_nonlabel = (l: Pat.t): bool =>
  switch (Pat.term_of(l)) {
  | ExplicitNonlabel => true
  | _ => false
  };

/* A pattern, matched against the JS value at the expression `v`: a JS test (true when it matches), and the assignments
   that bind its variables, each to a fresh variable of the scope, and the lexical environment with them. The test only
   reads `v`, so the bindings can come after it. */
/* (^ticket(909)) a list's head and tail as a pattern reads them: every node has its head in $h, and its tail in $n once
   made (a cell's always; a segment's after its first read, tls); in place when the list is a JS name, else through the
   runtime */
let list_hd = (v: string): string =>
  is_js_name(v) ? v ++ ".$h" : "$R.hd(" ++ v ++ ")";
let list_tl = (v: string): string =>
  is_js_name(v)
    ? "(" ++ v ++ ".$n !== undefined ? " ++ v ++ ".$n : $R.tls(" ++ v ++ "))"
    : "$R.tl(" ++ v ++ ")";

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
  | Atom(Int(n))
  | Atom(Nat(n)) => (chk(v) @ [v ++ " === " ++ js_int(n)], [], lex)
  | Atom(SInt(n)) => (
      chk(v) @ [v ++ " === " ++ string_of_int(n)],
      [],
      lex,
    )
  | Atom(Float(f)) => (chk(v) @ [v ++ " === " ++ js_float(f)], [], lex)
  | Atom(Bool(b)) => (
      chk(v) @ [v ++ " === " ++ string_of_bool(b)],
      [],
      lex,
    )
  | Atom(String(s)) => (chk(v) @ [v ++ " === " ++ js_string(s)], [], lex)
  | ListLit(ps) =>
    let rec go = (ps, v, (tests, binds, lex)) =>
      switch (ps) {
      | [] => (tests @ chk(v) @ [v ++ " === null"], binds, lex)
      | [p, ...rest] =>
        /* (^ticket(909)) a head and a tail read as a list is cells or a segment (list_hd, list_tl) */
        let (t, b, lex) = pat(st, scope, lex, p, list_hd(v));
        go(
          rest,
          list_tl(v),
          (tests @ chk(v) @ [v ++ " !== null"] @ t, binds @ b, lex),
        );
      };
    go(ps, v, ([], [], lex));
  | Cons(ph, pt) =>
    let (t1, b1, lex) = pat(st, scope, lex, ph, list_hd(v));
    let (t2, b2, lex) = pat(st, scope, lex, pt, list_tl(v));
    (chk(v) @ [v ++ " !== null"] @ t1 @ t2, b1 @ b2, lex);
  | Tuple(ps) =>
    let (tests, binds, lex, _, positional) =
      List.fold_left(
        ps,
        ~init=([], [], lex, 0, []),
        ~f=((tests, binds, lex, i, positional), p: Pat.t) => {
          let (key, p, positional) =
            switch (Pat.term_of(p)) {
            | TupLabel(l, p') when pat_is_nonlabel(l) => (
                v ++ "[" ++ string_of_int(i) ++ "]",
                p',
                [i, ...positional],
              )
            | TupLabel(l, p') =>
              switch (pat_label_of(l)) {
              | Some(name) => (
                  v ++ "[" ++ js_string(label_key(name)) ++ "]",
                  p',
                  positional,
                )
              | None => unsupported("a tuple label that is not a name")
              }
            | _ => (
                v ++ "[" ++ string_of_int(i) ++ "]",
                p,
                [i, ...positional],
              )
            };
          let (t, b, lex) = pat(st, scope, lex, p, key);
          (tests @ t, binds @ b, lex, i + 1, positional);
        },
      );
    /* (^ticket(851)) the entries read by position must be unlabeled in the value too, or the run is the interpreter's
       ($R.nolab); an unlabeled tuple has no labels kept, so the usual case is one property read */
    let guard =
      switch (positional) {
      | [] => []
      /* (^ticket(847)) a record, an object, has every entry labeled: read by position, it is the interpreter's too */
      | is => [positional_guard(v, List.rev(is))]
      };
    (chk(v) @ guard @ tests, binds, lex);
  | TupLabel(l, p') when pat_is_nonlabel(l) =>
    let (t, b, lex) = pat(st, scope, lex, p', v ++ "[0]");
    (chk(v) @ t, b, lex);
  | TupLabel(l, p') =>
    switch (pat_label_of(l)) {
    | Some(name) =>
      let (t, b, lex) =
        pat(
          st,
          scope,
          lex,
          p',
          v ++ "[" ++ js_string(label_key(name)) ++ "]",
        );
      (chk(v) @ t, b, lex);
    | None => unsupported("a tuple label that is not a name")
    }
  | Constructor(name, _) => (
      chk(v) @ [v ++ ".$c === " ++ js_string(name)],
      [],
      lex,
    )
  | Ap(c, arg) =>
    switch (Pat.term_of(c)) {
    | Constructor(name, _) =>
      let (t, b, lex) = pat(st, scope, lex, arg, v ++ ".$v");
      (chk(v) @ [v ++ ".$c === " ++ js_string(name)] @ t, b, lex);
    | _ => unsupported("an applied pattern that is not a constructor")
    }
  | EmptyHole
  | MultiHole(_)
  | Invalid(_) => unsupported("a hole in a pattern")
  | ExplicitNonlabel
  | Label(_)
  | Projector(_) => unsupported("this kind of pattern")
  };

let conj = (tests: list(string)): string =>
  switch (tests) {
  | [] => "true"
  | ts => String.concat(~sep=" && ", List.map(ts, ~f=t => "(" ++ t ++ ")"))
  };

/* A term as a JS expression, in a scope (the enclosing JS function's declarations) and a lexical environment (Hazel
   names to JS names) */
/* (^ticket(722)) a survey of a whole program: when [survey] holds a table, a form hazel-jit does not compile is counted
   there by its reason and compiled as $R.reach(reason), which throws if the run evaluates it, instead of failing
   the whole term. Off (None) everywhere but the CLI's [jit] command. */
let survey: ref(option(Stdlib.Hashtbl.t(string, int))) = ref(None);

/* (^ticket(722)) when on, a livelit use's model (UserLivelit.instrument_view's %model) that is a literal compiles as
   $R.param(its id, the literal), so a run can be given a new model without new code; and the use's view call as
   $R.sample(the projector's id, the answer). Off but for a slide's compiled run. */
let params_on: ref(bool) = ref(false);
/* and, as it compiles, each livelit use's projector id with its model's parameter (both as Id.to_string), for the caller
   to give a projector's new model to the right parameter; a use whose model is not a literal has none */
let param_of_projector: Stdlib.Hashtbl.t(string, string) =
  Stdlib.Hashtbl.create(64);
let last_param: ref(option(string)) = ref(None);

let rec model_literal = (e: Exp.t): bool =>
  switch (Exp.term_of(e)) {
  | Atom(_)
  | Label(_)
  | Constructor(_) => true
  | ListLit(es)
  | Tuple(es) => List.for_all(es, ~f=model_literal)
  | TupLabel(a, b) => model_literal(a) && model_literal(b)
  | Ap(Forward, {term: Constructor(_), _}, arg) => model_literal(arg)
  | Parens(e)
  | Asc(e, _) => model_literal(e)
  | _ => false
  };

let rec pat_is = (x: string, p: Pat.t): bool =>
  switch (Pat.term_of(p)) {
  | Var(y) => String.equal(x, y)
  | Parens(p)
  | Asc(p, _) => pat_is(x, p)
  | _ => false
  };
/* and, for each reason, the first term that gave it (Exp.show, cut short), for the CLI to print */
let survey_examples: Stdlib.Hashtbl.t(string, string) =
  Stdlib.Hashtbl.create(8);

/* (^ticket(891)) An Int written out, or +, - and * on such, its value at compile time: folded where it is written, so that
   0 - 1, as Hazel writes -1 (it has no negative literal), is -1 in the compiled code, not a call into the runtime on every
   pass, and == against it is ===. Division is left to run (a divisor of 0 must stop the run there), and so is a Nat's. */
let rec int_const = (e: Exp.t): option(Bigint.t) =>
  switch (Exp.term_of(e)) {
  | Parens(e) => int_const(e)
  | Atom(Int(n)) => Some(n)
  | UnOp(Int(Minus), e) => Option.map(int_const(e), ~f=Bigint.neg)
  | BinOp(Int(Plus), a, b) =>
    Option.map(Option.both(int_const(a), int_const(b)), ~f=((x, y)) =>
      Bigint.(+)(x, y)
    )
  | BinOp(Int(Minus), a, b) =>
    Option.map(Option.both(int_const(a), int_const(b)), ~f=((x, y)) =>
      Bigint.(-)(x, y)
    )
  | BinOp(Int(Times), a, b) =>
    Option.map(Option.both(int_const(a), int_const(b)), ~f=((x, y)) =>
      Bigint.( * )(x, y)
    )
  | _ => None
  };

/* (^ticket(909)) the list builtins the runtime has in JS (ln_...), by their arity as BuiltinsList declares them */
let native_list_arity = (x: string): option(int) =>
  switch (x) {
  | "length"
  | "reverse" => Some(1)
  | "nth"
  | "map"
  | "filter" => Some(2)
  | "fold_left" => Some(3)
  | _ => None
  };
/* a name that is a builtin written in Hazel (BuiltinsList's, say), not an OCaml builtin */
let is_hazel_builtin = (st: state, x: string): bool =>
  switch (Environment.lookup(st.env, x)) {
  | Some(d) =>
    switch (Exp.term_of(d)) {
    | BuiltinFun(_) => false
    | _ => true
    }
  | None => false
  };

/* (^ticket(915), trial/915-cells: ^report(73) section 6) action mode: an action (BuiltinsAct) written out is compiled to
   statements that do it, on the arrays themselves: get and set of cell(a, i) an indexed read and write, bind of a
   function written out a variable and its body, each of one a for loop, if an if. What becomes of its answer: */
type act_k =
  | AReturn
  | AInto(string)
  | ADrop;
let act_names = [
  "get",
  "set",
  "pure",
  "bind",
  "each",
  /* (trial/915-cells-fields) an object's fields read; the actions with a scope */
  "fields",
  /* a host's method called */
  "call",
  "floats32_in",
  "pure_in",
  "bind_in",
  "lift_in",
  "get_in",
  "set_in",
];
/* x is the builtin of that name: no binding here shadows it */
let is_builtin_name =
    (st: state, lex: list((string, string)), x: string): bool =>
  !List.Assoc.mem(lex, ~equal=String.equal, x)
  && (
    switch (Environment.lookup(st.env, x)) {
    | Some(d) =>
      switch (Exp.term_of(d)) {
      | BuiltinFun(_) => true
      | _ => false
      }
    | None => false
    }
  );
let is_act_name = (st, lex, x) =>
  List.mem(act_names, x, ~equal=String.equal) && is_builtin_name(st, lex, x);
/* (^ticket(915), trial/915-cells-syntax) the action builtin an application's head names: by its name, no binding here
   shadowing it, or as the action syntax names it (BuiltinFun, Language.ActSugar) */
let rec act_head = (st, lex, f: Exp.t): option(string) =>
  switch (Exp.term_of(f)) {
  | Var(x) when is_act_name(st, lex, x) => Some(x)
  | BuiltinFun(x) when List.mem(act_names, x, ~equal=String.equal) => Some(x)
  /* (trial/915-cells-fields) one with a scope applied to types, bind_in@<s>@<A>@<B>: the types erased */
  | TypAp(f, _)
  | Parens(f) => act_head(st, lex, f)
  | _ => None
  };
/* (trial/915-cells-fields) f is the builtin run_in, applied to a type */
let rec is_run_in = (st, lex, f: Exp.t): bool =>
  switch (Exp.term_of(f)) {
  | Var("run_in") => is_builtin_name(st, lex, "run_in")
  | BuiltinFun("run_in") => true
  | TypAp(f, _)
  | Parens(f) => is_run_in(st, lex, f)
  | _ => false
  };
let decls_of = (scope: scope): string =>
  switch (scope.decls) {
  | [] => ""
  | ds => "let " ++ String.concat(~sep=", ", List.rev(ds)) ++ "; "
  };
let is_simple_js = (js: string): bool =>
  String.length(js) > 0
  && String.for_all(js, ~f=c =>
       Char.is_alphanum(c) || Char.equal(c, '_') || Char.equal(c, '$')
     );

let rec exp =
        (st: state, scope: scope, lex: list((string, string)), e: Exp.t)
        : string => {
  let id = Exp.rep_id(e);
  switch (Id.Map.find_opt(id, probe_targets^)) {
  | Some(spec) when !List.mem(probing^, id, ~equal=Id.equal) =>
    probing := [id, ...probing^];
    let src =
      Stdlib.Fun.protect(
        ~finally=() => probing := List.tl_exn(probing^),
        () => surveyed(st, scope, lex, e),
      );
    /* The captured variables, as name, value pairs. Builtins are skipped. */
    let env =
      List.filter_map(spec.refs, ~f=(b: Binding.t) =>
        List.Assoc.find(lex, ~equal=String.equal, b.name)
        |> Option.map(~f=j => js_string(b.name) ++ ", " ++ j)
      );
    "$R.probe("
    ++ js_string(Id.to_string(id))
    ++ ", $R.t++, ["
    ++ String.concat(~sep=", ", env)
    ++ "], "
    ++ src
    ++ ")";
  | _ => surveyed(st, scope, lex, e)
  };
}
and surveyed =
    (st: state, scope: scope, lex: list((string, string)), e: Exp.t): string =>
  switch (survey^) {
  | None => exp_inner(st, scope, lex, e)
  | Some(tbl) =>
    switch (exp_inner(st, scope, lex, e)) {
    | src => src
    | exception (Unsupported(why)) =>
      Stdlib.Hashtbl.replace(
        tbl,
        why,
        1 + Option.value(Stdlib.Hashtbl.find_opt(tbl, why), ~default=0),
      );
      if (!Stdlib.Hashtbl.mem(survey_examples, why)) {
        let shown = Exp.show(e);
        Stdlib.Hashtbl.replace(
          survey_examples,
          why,
          String.sub(shown, ~pos=0, ~len=min(String.length(shown), 700)),
        );
      };
      "$R.reach(" ++ js_string(why) ++ ")";
    }
  }
and exp_inner =
    (st: state, scope: scope, lex: list((string, string)), e: Exp.t): string => {
  let go = exp(st, scope, lex);
  switch (Exp.term_of(e)) {
  | Atom(Int(n))
  | Atom(Nat(n)) => js_int(n)
  | Atom(SInt(n)) =>
    n < 0 ? "(" ++ string_of_int(n) ++ ")" : string_of_int(n)
  | Atom(Float(f)) => js_float(f)
  | Atom(Bool(b)) => string_of_bool(b)
  | Atom(String(s)) => js_string(s)
  | TyAlias(tp, ty, e) =>
    note_alias(st, tp, ty);
    go(e);
  /* (^ticket(769), step 2) a hole and its cast, held whole */
  | Asc(inner, _) when holes_ok^ && is_hole(inner) => hole_site(e)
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
      | [(y, j), ..._] when String.equal(y, x) =>
        Some((j, List.length(lex) - i))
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
  /* (^ticket(909)) a list literal is a segment of an array: no cells made, and length and nth take one step */
  | ListLit([]) => "null"
  | ListLit(es) =>
    "$R.seg([" ++ String.concat(~sep=", ", List.map(es, ~f=go)) ++ "])"
  | Cons(h, t) => "{$h: " ++ go(h) ++ ", $n: " ++ go(t) ++ "}"
  | ListConcat(a, b) =>
    (checked^ ? "$R.appendc(" : "$R.append(")
    ++ go(a)
    ++ ", "
    ++ go(b)
    ++ ")"
  | Tuple(es) =>
    let parts =
      List.map(es, ~f=(e: Exp.t) =>
        switch (Exp.term_of(e)) {
        | TupLabel(l, e') when is_nonlabel(l) => (None, go(e'))
        | TupLabel(l, e') =>
          label_hole(l);
          switch (label_of(l)) {
          | Some(name) => (Some(name), go(e'))
          | None => unsupported("a tuple label that is not a name")
          };
        | _ => (None, go(e))
        }
      );
    /* (a tuple's labels are its array's keys, so a label given twice has one key: the interpreter keeps both entries,
       Test_Evaluator_Labeled_Tuple's "Repeated label ascribed to a labeled tuple type", and so it runs that) */
    if (List.contains_dup(
          List.filter_map(parts, ~f=fst),
          ~compare=String.compare,
        )) {
      unsupported("a tuple with a label given twice");
    };
    let arr =
      "[" ++ String.concat(~sep=", ", List.map(parts, ~f=snd)) ++ "]";
    /* (^ticket(853)) a record of variables, remembered by its term (note_record) */
    switch (
      List.map(parts, ~f=((l, v)) =>
        switch (l) {
        | Some(name) when is_js_name(v) => Some((name, v))
        | _ => None
        }
      )
      |> Option.all
    ) {
    | Some([_, ..._] as fields) =>
      Stdlib.Hashtbl.replace(
        st.record_lits,
        Id.to_string(Exp.rep_id(e)),
        fields,
      )
    | _ => ()
    };
    /* (^ticket(847), idea A) every entry labeled: an object literal, its keys in order, as a page holds a record */
    List.for_all(parts, ~f=((l, _)) => Option.is_some(l))
    && !List.is_empty(parts)
      ? "({"
        ++ String.concat(
             ~sep=", ",
             List.map(parts, ~f=((l, e)) =>
               switch (l) {
               | Some(name) => js_string(label_key(name)) ++ ": " ++ e
               | None => e
               }
             ),
           )
        ++ "})"
      : List.exists(parts, ~f=((l, _)) => Option.is_some(l))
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
  | TupLabel(l, e') when is_nonlabel(l) => "[" ++ go(e') ++ "]"
  | TupLabel(l, e') =>
    switch (label_of(l)) {
    | Some(name) =>
      "({" ++ js_string(label_key(name)) ++ ": " ++ go(e') ++ "})"
    | None => unsupported("a tuple label that is not a name")
    }
  /* (^ticket(847), on trial/847-records-objects; Matthew, 2026-11-24: "A, add direct reads") e.k read in place, a record's
     own property (or a labeled array's), one load the engine caches by the record's shape, where $R.dot read it by a key it
     is given, a load no cache can follow across every label a program reads. $R.dot stays for the rest, so the answer is
     its answer: a list (null, or a node, whose $h no record has: k is never one), each element's k, as a
     table's column; and anything that is not an object holding k, the interpreter's. A label Object.prototype also has (toString, say) is never read in place: a cell or a constructor
     would find the prototype's. A term that is not a JS name is held in a variable of the function's, to read it once. */
  | Dot(e1, l) =>
    switch (label_of(l)) {
    | Some(name) =>
      let k = js_string(label_key(name));
      let t = go(e1);
      /* (^ticket(853); Matthew, 2026-11-25: "guarded access of modules") a member of a record of variables known here
         (a module's, note_record): the member's own variable, with no guard and no read */
      switch (
        Option.bind(Stdlib.Hashtbl.find_opt(st.records, t), ~f=fields =>
          List.Assoc.find(fields, ~equal=String.equal, name)
        )
      ) {
      | Some(v) => v
      | None =>
        if (List.mem(
              object_prototype_names,
              label_key(name),
              ~equal=String.equal,
            )) {
          "$R.dot(" ++ t ++ ", " ++ k ++ ")";
        } else {
          let (bind, v) =
            is_js_name(t)
              ? ("", t)
              : {
                let v = fresh(st, scope, "r");
                (v ++ " = " ++ t ++ ", ", v);
              };
          let r = v ++ "[" ++ k ++ "]";
          "("
          ++ bind
          ++ v
          ++ " !== null && typeof "
          ++ v
          ++ " === \"object\" && "
          ++ r
          ++ " !== undefined && "
          ++ v
          ++ ".$h === undefined ? "
          ++ r
          ++ " : $R.dot("
          ++ v
          ++ ", "
          ++ k
          ++ "))";
        }
      };
    | None => unsupported("a projection by something other than a label")
    }
  /* (^ticket(853); Matthew, 2026-11-25: "constructions without arguments") a constructor without an argument is one
     constant, made once before the program's code: a Hazel value has no identity, and a page does not change what it is
     given (the rule for a page), so every use can share it */
  | Constructor(name, t) =>
    note_ctor(st, name, t);
    switch (Stdlib.Hashtbl.find_opt(st.nullary, name)) {
    | Some(k) => k
    | None =>
      st.counter = st.counter + 1;
      let k = "k$" ++ sanitize(name) ++ "$" ++ string_of_int(st.counter);
      Stdlib.Hashtbl.replace(st.nullary, name, k);
      st.globals = [
        "const " ++ k ++ " = {$c: " ++ js_string(name) ++ "};",
        ...st.globals,
      ];
      k;
    };
  /* (^ticket(761)) x |> f is Ap(Reverse, f, x) (MakeTerm), stepped as f(x) is (Transition's Ap(dir, ...)): only how it
     is written differs */
  | Ap(Forward | Reverse, f, arg) =>
    switch (Exp.term_of(f), Exp.term_of(arg)) {
    | (Constructor(name, t), _) =>
      note_ctor(st, name, t);
      "{$c: " ++ js_string(name) ++ ", $v: " ++ go(arg) ++ "}";
    | (Dot(_, l), Var("%model"))
        when
          params_on^
          && Option.equal(String.equal, label_of(l), Some("view")) =>
      let pid = Id.to_string(Exp.rep_id(e));
      switch (last_param^) {
      | Some(mid) => Stdlib.Hashtbl.replace(param_of_projector, pid, mid)
      | None => ()
      };
      last_param := None;
      "$R.sample("
      ++ js_string(Id.to_string(Exp.rep_id(e)))
      ++ ", ("
      ++ go(f)
      ++ ")("
      ++ go(arg)
      ++ "))";
    /* (^ticket(915)) peek(a, i) and size(a) of an array, the builtins' own: an indexed read, checked, and its length */
    | (Var("peek"), _)
        when
          ! checked^
          && is_builtin_name(st, lex, "peek")
          && List.length(Option.value(literal_parts(arg), ~default=[])) == 2 =>
      switch (literal_parts(arg)) {
      /* ("close the speed gap") the element read and its value tested, as an action's get of a cell (act) */
      | Some([a, i]) =>
        let t = fresh(st, scope, "t");
        "(("
        ++ t
        ++ " = ("
        ++ go(a)
        ++ ")["
        ++ go(i)
        ++ "]) !== undefined ? "
        ++ t
        ++ " : $R.oob())";
      | _ => unsupported("peek of other than two parts")
      }
    | (Var("size"), _) when ! checked^ && is_builtin_name(st, lex, "size") =>
      "(" ++ go(arg) ++ ").length"
    /* (^ticket(915)) an action written out: a function of nothing whose body does it (action mode) */
    | (Var(_) | BuiltinFun(_) | TypAp(_), _)
        when ! checked^ && Option.is_some(act_head(st, lex, f)) =>
      let inner = {decls: []};
      let body = act(st, inner, lex, e, AReturn);
      "(() => { " ++ decls_of(inner) ++ body ++ "})";
    /* (^ticket(915)) run_act of an action written out: done here, in place */
    | (Var("run_act"), _)
        when ! checked^ && is_builtin_name(st, lex, "run_act") =>
      let inner = {decls: []};
      let body = act(st, inner, lex, arg, AReturn);
      "(() => { " ++ decls_of(inner) ++ body ++ "})()";
    /* (trial/915-cells-fields) run_in@<T>(typfun s -> m): m done here, in place, as run_act(m), the types erased */
    | (TypAp(_), _) when ! checked^ && is_run_in(st, lex, f) =>
      let inner = {decls: []};
      let body = act(st, inner, lex, arg, AReturn);
      "(() => { " ++ decls_of(inner) ++ body ++ "})()";
    /* (^ticket(909)) a list builtin called by its name, the builtin's own (no binding here shadows it), with its
       arguments written out: the runtime's JS version (Runtime ln_...), which reads a segment in one step or a loop */
    | (Var(x), _)
        when
          ! checked^
          /* With probes on, skip the fast JS list builtins so their calls show up in the call stack */
          && Id.Map.is_empty(probe_targets^)
          && !List.Assoc.mem(lex, ~equal=String.equal, x)
          && is_hazel_builtin(st, x)
          && Option.is_some(native_list_arity(x))
          && Option.value(native_list_arity(x), ~default=0)
          == List.length(Option.value(literal_parts(arg), ~default=[arg])) =>
      "$R.ln_"
      ++ x
      ++ "("
      ++ String.concat(
           ~sep=", ",
           List.map(
             Option.value(literal_parts(arg), ~default=[arg]),
             ~f=go,
           ),
         )
      ++ ")"
    | _ =>
      /* (^ticket(853); Matthew, 2026-11-25: "followed by passing function arguments as JS arguments") a call with its
         tuple written out: of a function known here to have a direct form, its parts as that form's JS arguments, with
         no array; of one not known, the same if it turns out to have one ($R.c2 ...), else the tuple, as before */
      /* With probes on, push this call onto the call stack after its argument is computed
         (when the interpreter does it too), and pop it when the call returns */
      let probes_on = !Id.Map.is_empty(probe_targets^);
      let enter = (v: string): string =>
        probes_on
          ? "$R.enter("
            ++ js_string(Id.to_string(Exp.rep_id(e)))
            ++ ", "
            ++ v
            ++ ")"
          : v;
      let call =
        switch (literal_parts(arg)) {
        | None => "(" ++ go(f) ++ ")(" ++ enter(go(arg)) ++ ")"
        | Some(es) =>
          let fv = go(f);
          let n = List.length(es);
          let vs = List.map(es, ~f=go);
          let args =
            String.concat(
              ~sep=", ",
              List.mapi(vs, ~f=(i, v) => i == n - 1 ? enter(v) : v),
            );
          switch (Stdlib.Hashtbl.find_opt(st.direct, fv)) {
          | Some(k) when k == n => fv ++ ".$d(" ++ args ++ ")"
          | _ when n <= 6 =>
            "$R.c" ++ string_of_int(n) ++ "(" ++ fv ++ ", " ++ args ++ ")"
          | _ => "(" ++ fv ++ ")([" ++ args ++ "])"
          };
        };
      probes_on ? "$R.leave($R.cs, " ++ call ++ ")" : call;
    }
  | Fun(p, body, _, _) =>
    func(st, lex, ~term=e, ~self=None, ~direct=false, p, body)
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
        let xs = List.filter_map(ps, ~f=name_of);
        List.length(xs) == List.length(ps) ? Some(xs) : None;
      | _ => None
      };
    let rec parts_of = (e: Exp.t): option(list(Exp.t)) =>
      switch (Exp.term_of(e)) {
      | Parens(e)
      | Asc(e, _) => parts_of(e)
      | Tuple(es) => Some(es)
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
    /* (^ticket(853)) the function a recursive definition makes, if it is one: compiled knowing its own name, so a call of
       itself in tail position is a turn of a loop (func's ~self) */
    let rec fun_of = (e: Exp.t): option((Exp.t, Pat.t, Exp.t)) =>
      switch (Exp.term_of(e)) {
      | Fun(fp, fbody, _, _) => Some((e, fp, fbody))
      | Parens(e)
      | TypFun(_, e, _) => fun_of(e)
      | Asc(e, t) =>
        no_type_hole(t);
        fun_of(e);
      | _ => None
      };
    switch (name_of(p)) {
    | Some(x) =>
      let inner = {decls: []};
      let j = fresh(st, inner, x);
      let lex' = [(x, j), ...lex];
      let body =
        switch (fun_of(body)) {
        | Some((fe, fp, fbody)) =>
          /* named: its calls of itself with the tuple written out go to its direct form */
          switch (direct_params(fp)) {
          | Some(ps) => Stdlib.Hashtbl.replace(st.direct, j, List.length(ps))
          | None => ()
          };
          func(st, lex', ~term=fe, ~self=Some(j), ~direct=true, fp, fbody);
        | None => exp(st, inner, lex', body)
        };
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
        let inner = {decls: []};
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
    let v1 =
      switch (params_on^ && pat_is("%model", p), model_literal(e1)) {
      | (true, true) =>
        let mid = Id.to_string(Exp.rep_id(e1));
        let v = "$R.param(" ++ js_string(mid) ++ ", " ++ go(e1) ++ ")";
        last_param := Some(mid);
        v;
      | (true, false) =>
        last_param := None;
        go(e1);
      | (false, _) => named(st, scope, lex, e1)
      };
    let (tests, binds, lex') = pat(st, scope, lex, p, tmp);
    note_direct(st, p, e1, lex');
    note_record(st, p, e1, lex');
    let check =
      List.is_empty(tests)
        ? [] : ["(" ++ conj(tests) ++ ") || $R.nomatch(\"let\")"];
    "("
    ++ String.concat(
         ~sep=", ",
         [tmp ++ " = " ++ v1] @ check @ binds @ [exp(st, scope, lex', e2)],
       )
    ++ ")";
  | If(c, a, b) =>
    "(" ++ opw(go(c)) ++ " ? " ++ go(a) ++ " : " ++ go(b) ++ ")"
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
            List.is_empty(tests)
              ? then_
              : "(" ++ conj(tests) ++ " ? " ++ then_ ++ " : " ++ rest ++ ")";
          },
        ~init="$R.nomatch(\"case\")",
      );
    "(" ++ tmp ++ " = " ++ go(scrut) ++ ", " ++ arms ++ ")";
  | UnOp(Int(Minus), _)
  | BinOp(Int(Plus | Minus | Times), _, _)
      when Option.is_some(int_const(e)) =>
    js_int(Option.value_exn(int_const(e)))
  | UnOp(Int(Minus) | Nat(Minus), e) => "$R.ineg(" ++ opw(go(e)) ++ ")"
  | UnOp(SInt(Minus), e) => "$R.sneg(" ++ opw(go(e)) ++ ")"
  | UnOp(Float(Minus), e) => "(-(" ++ opw(go(e)) ++ "))"
  | UnOp(Bool(Not), e) => "(!(" ++ opw(go(e)) ++ "))"
  | BinOp(op, ea, eb) =>
    /* (^ticket(769)) checked: each operand asked first (&& and || still short-circuit: the right one is asked only when
       it is reached), and == on structures through eqc, which asks the whole of each */
    let (a, b) = (opw(go(ea)), opw(go(eb)));
    /* (^ticket(853)) a number, string or boolean written out: == with it is ===, which is $R.eq's own first test, and
       false for anything else, as $R.eq's answer is (an Int is one value one way, a number while it is safe and a BigInt
       past that, so === compares two) */
    let rec literal = (e: Exp.t): bool =>
      switch (Exp.term_of(e)) {
      | Parens(e) => literal(e)
      | Atom(Int(_) | Nat(_) | SInt(_) | Float(_) | Bool(_) | String(_)) =>
        true
      | UnOp(Int(Minus) | Nat(Minus) | SInt(Minus) | Float(Minus), e) =>
        literal(e)
      /* (^ticket(891)) Int arithmetic on numbers written out, folded */
      | BinOp(Int(Plus | Minus | Times), _, _) =>
        Option.is_some(int_const(e))
      | _ => false
      };
    let infix = o => "(" ++ a ++ " " ++ o ++ " " ++ b ++ ")";
    switch (op) {
    /* (^ticket(757)) exact, through the runtime; a number and a BigInt compare correctly as they are */
    | Int(op)
    | Nat(op) =>
      let call = f => "$R." ++ f ++ "(" ++ a ++ ", " ++ b ++ ")";
      /* ("close the speed gap", inline_ints) the helper's own test written out: two JS numbers and a result that is a
         safe integer, the result; else the helper, which makes a BigInt. An operand written out as a safe integer is
         known to be a number; one that is not a name or a literal is held in a variable first, so each is evaluated once,
         in order. A product is + 0, as 0 times a negative is -0 to JS and 0 to Hazel; a quotient toward zero, + 0 too
         (the helper's idiv), its divisor tested for 0 unless written out */
      let fast = (o: string, f: string): string => {
        let known = (e: Exp.t) =>
          switch (int_const(e)) {
          | Some(n) => safe_int(n)
          | None => false
          };
        let held = (e: Exp.t, js: string): (string, string) =>
          if (is_simple_js(js) || known(e)) {
            ("", js);
          } else {
            let t = fresh(st, scope, "t");
            (t ++ " = " ++ js ++ ", ", t);
          };
        let (pa, va) = held(ea, a);
        let (pb, vb) = held(eb, b);
        let number = (e, v) =>
          known(e) ? [] : ["typeof " ++ v ++ " === \"number\""];
        let tests = number(ea, va) @ number(eb, vb);
        let slow = "$R." ++ f ++ "(" ++ va ++ ", " ++ vb ++ ")";
        switch (o) {
        | "/" =>
          let nonzero =
            switch (int_const(eb)) {
            | Some(n) => safe_int(n) && !Bigint.equal(n, Bigint.zero)
            | None => false
            };
          let tests = tests @ (nonzero ? [] : [vb ++ " !== 0"]);
          let q = "Math.trunc(" ++ va ++ " / " ++ vb ++ ") + 0";
          "("
          ++ pa
          ++ pb
          ++ (
            List.is_empty(tests)
              ? q : conj(tests) ++ " ? " ++ q ++ " : " ++ slow
          )
          ++ ")";
        | _ =>
          let r = fresh(st, scope, "t");
          "("
          ++ pa
          ++ pb
          ++ conj(
               tests
               @ [
                 "("
                 ++ r
                 ++ " = "
                 ++ va
                 ++ " "
                 ++ o
                 ++ " "
                 ++ vb
                 ++ (String.equal(o, "*") ? " + 0" : "")
                 ++ ") <= 9007199254740991",
                 r ++ " >= -9007199254740991",
               ],
             )
          ++ " ? "
          ++ r
          ++ " : "
          ++ slow
          ++ ")";
        };
      };
      let fast_on = inline_ints^ && ! checked^;
      switch (op) {
      | Plus when fast_on => fast("+", "iadd")
      | Minus when fast_on => fast("-", "isub")
      | Times when fast_on => fast("*", "imul")
      | Divide when fast_on => fast("/", "idiv")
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
      | Plus => "$R.sadd(" ++ a ++ ", " ++ b ++ ")"
      | Minus => "$R.ssub(" ++ a ++ ", " ++ b ++ ")"
      | Times => "$R.smul(" ++ a ++ ", " ++ b ++ ")"
      | Power => "$R.spow(" ++ a ++ ", " ++ b ++ ")"
      | Divide => "$R.sdiv(" ++ a ++ ", " ++ b ++ ")"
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
    | Poly(Equals) when literal(ea) || literal(eb) => infix("===")
    | Poly(NotEquals) when literal(ea) || literal(eb) => infix("!==")
    | Poly(Equals) =>
      (checked^ ? "$R.eqc(" : "$R.eq(") ++ a ++ ", " ++ b ++ ")"
    | Poly(NotEquals) =>
      (checked^ ? "(!$R.eqc(" : "(!$R.eq(") ++ a ++ ", " ++ b ++ "))"
    };
  | BuiltinFun(name) => builtin(name)
  | Closure(env, e) when List.is_empty(Environment.to_list(env)) => go(e)
  | Closure(_) => unsupported("a closure with its own environment")
  | Invalid(_)
  | EmptyHole when holes_ok^ => hole_site(e)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_) => unsupported("a hole")
  | Test(_)
  | HintedTest(_) => unsupported("a test")
  | Filter(_) => unsupported("a stepper filter")
  /* (^ticket(722)) a projector is transparent to the run, as in the interpreter (Transition: it steps to what it
     holds) */
  | Projector(_, d) => go(d)
  | Module(items) => module_(st, lex, items)
  | ModuleExp(mp, e1, e2) =>
    /* `module M = e1 in e2`, its name bound as a let's would be */
    let rec name_of = (mp: MPat.t) =>
      switch (mp.term) {
      | Var(x) => x
      | Asc(mp, _) => name_of(mp)
      | _ => unsupported("a module bound by a pattern that is not a name")
      };
    let x = name_of(mp);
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
      List.map(args, ~f=(a: Exp.t) =>
        switch (Exp.term_of(a)) {
        | Deferral(_) => None
        | TupLabel(_) =>
          unsupported("a partial application with a labeled argument")
        | _ => Some((fresh(st, scope, "pa"), go(a)))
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
  | Label(name) => "({lab: " ++ js_string(label_key(name)) ++ "})"
  | TupleExtension(e1, e2) => "$R.ext(" ++ go(e1) ++ ", " ++ go(e2) ++ ")"
  | ExplicitNonlabel
  | LivelitName(_) => unsupported("this kind of term")
  };
}
/* A function: its own JS function, its parameter matched against its pattern */
/* (^ticket(853); Matthew, 2026-11-25: "let's work on turning tail calls into loops next") ~self: the JS name a recursive
   definition gives this function (FixF). Its body is then statements (tail, below), and a call of itself in tail position
   gives its parameter the new argument and goes round a loop, for (;;), where it was a JS call: no stack to overflow on a
   long list, and no call. The function's variables are declared inside the loop, so each pass has its own: a closure
   made in one pass keeps that pass's values, as a call's would. Each pass counts a step, as each call did. */
and func =
    (
      st: state,
      lex,
      ~term: Exp.t,
      ~self: option(string),
      ~direct: bool,
      p: Pat.t,
      body: Exp.t,
    )
    : string => {
  let inner = {decls: []};
  st.counter = st.counter + 1;
  let n = st.counter;
  let arg = "a$" ++ string_of_int(n);
  let caps = ref([]);
  st.frames = [(List.length(lex), caps), ...st.frames];
  /* (^ticket(853); Matthew, 2026-11-25: "followed by passing function arguments as JS arguments") a named function whose
     parameter is a tuple pattern of unlabeled parts has a direct form: the parts are its JS parameters, each matched
     against its part's pattern, so a call that knows it (st.direct) or finds it ($R.c2 ...) makes no array. Its value
     is still a function of one argument, the tuple, for every other caller (a page, the interpreter, a builtin): it
     checks what the pattern by position checks, then calls the direct form. A function passed as it is made (an
     argument's fun) keeps one form: it is called through a builtin's f(x), and making it costs one function, not two. */
  let parts =
    switch (direct ? direct_params(p) : None) {
    | Some(ps) =>
      let rec types = (p: Pat.t) =>
        switch (Pat.term_of(p)) {
        | Parens(p) => types(p)
        | Asc(p, t) =>
          no_type_hole(t);
          types(p);
        | _ => ()
        };
      types(p);
      Some(ps);
    | None => None
    };
  let (params, tests, binds, lex') =
    switch (parts) {
    | Some(ps) =>
      let params =
        List.mapi(ps, ~f=(i, _) => arg ++ "_" ++ string_of_int(i));
      let (tests, binds, lex') =
        List.fold2_exn(
          ps,
          params,
          ~init=([], [], lex),
          ~f=((ts, bs, lex), p, v) => {
            let (t, b, lex) = pat(st, inner, lex, p, v);
            (ts @ t, bs @ b, lex);
          },
        );
      (params, tests, binds, lex');
    | None =>
      let (tests, binds, lex') = pat(st, inner, lex, p, arg);
      ([arg], tests, binds, lex');
    };
  let check =
    List.is_empty(tests)
      ? [] : ["(" ++ conj(tests) ++ ") || $R.nomatch(\"fun\")"];
  let looped = ref(false);
  let target =
    switch (parts) {
    | Some(_) => SelfParams(params)
    | None => SelfArg(arg)
    };
  let b =
    try(
      switch (self) {
      | Some(sj) => tail(st, inner, lex', ~self=(sj, target), ~looped, body)
      | None => exp(st, inner, lex', body)
      }
    ) {
    | exn =>
      st.frames = List.tl_exn(st.frames);
      raise(exn);
    };
  st.frames = List.tl_exn(st.frames);
  let code =
    switch (self) {
    | None =>
      let value =
        List.is_empty(check) && List.is_empty(binds)
          ? b : "(" ++ String.concat(~sep=", ", check @ binds @ [b]) ++ ")";
      step ++ body_with_decls(inner, value);
    | Some(_) =>
      let decls =
        switch (inner.decls) {
        | [] => ""
        | ds => "let " ++ String.concat(~sep=", ", List.rev(ds)) ++ "; "
        };
      let pre = String.concat(List.map(check @ binds, ~f=s => s ++ "; "));
      looped^
        ? "for (;;) { " ++ decls ++ step ++ pre ++ b ++ " }"
        : step ++ decls ++ pre ++ b;
    };
  /* tagged with its term and its captured values, so the way back can make it a Hazel closure (HazelJitValue) */
  let k = Stdlib.Hashtbl.length(st.funs);
  Stdlib.Hashtbl.replace(st.funs, k, (term, List.map(caps^, ~f=fst)));
  let tags =
    string_of_int(k)
    ++ ", "
    ++ (
      List.is_empty(caps^)
        ? "null"
        : "[" ++ String.concat(~sep=", ", List.map(caps^, ~f=snd)) ++ "]"
    );
  let f =
    "(" ++ String.concat(~sep=", ", params) ++ ") => { " ++ code ++ " }";
  switch (parts) {
  | None => "$R.fn(" ++ f ++ ", " ++ tags ++ ")"
  | Some(ps) =>
    /* the function of one argument: named, to call its own direct form ($d) */
    let w = "w$" ++ string_of_int(n);
    "$R.fn(function "
    ++ w
    ++ "("
    ++ arg
    ++ ") { ("
    ++ positional_guard(arg, List.mapi(ps, ~f=(i, _) => i))
    ++ ") || $R.nomatch(\"fun\"); return "
    ++ w
    ++ ".$d("
    ++ String.concat(
         ~sep=", ",
         List.mapi(ps, ~f=(i, _) => arg ++ "[" ++ string_of_int(i) ++ "]"),
       )
    ++ "); }, "
    ++ tags
    ++ ", "
    ++ f
    ++ ")";
  };
}
/* (^ticket(853)) a term a name is bound to (by a let, a module's member, a builtin written in Hazel): a function there is
   named, and has a direct form when its parameter is a tuple pattern (func) */
/* (^ticket(915)) action mode: the statements that do the action e (an expression of type Act), on the arrays themselves;
   scope: the JS function they are in (a thunk's, made by exp); k: what becomes of the action's answer */
and act =
    (
      st: state,
      scope: scope,
      lex: list((string, string)),
      e: Exp.t,
      k: act_k,
    )
    : string => {
  let was = inline_ints^;
  inline_ints := true;
  switch (act_inner(st, scope, lex, e, k)) {
  | js =>
    inline_ints := was;
    js;
  | exception exn =>
    inline_ints := was;
    raise(exn);
  };
}
and act_inner =
    (
      st: state,
      scope: scope,
      lex: list((string, string)),
      e: Exp.t,
      k: act_k,
    )
    : string => {
  let go = exp(st, scope, lex);
  let give = (v: string): string =>
    switch (k) {
    | AReturn => "return " ++ v ++ "; "
    | AInto(x) => x ++ " = " ++ v ++ "; "
    | ADrop => v ++ "; "
    };
  let rec peel = (e: Exp.t): Exp.t =>
    switch (Exp.term_of(e)) {
    | Parens(e) => peel(e)
    | Asc(e', t) when ! holes_ok^ =>
      no_type_hole(t);
      peel(e');
    /* (trial/915-cells-fields) the action of a run with a scope, typfun s -> m: m, the type erased */
    | TypFun(_, e, _) => peel(e)
    | _ => e
    };
  /* a JS expression as a name, so it is read once: (statements, name) */
  let once = (js: string): (string, string) =>
    if (is_simple_js(js)) {
      ("", js);
    } else {
      let t = fresh(st, scope, "t");
      (t ++ " = " ++ js ++ "; ", t);
    };
  /* cell(a, i) written out, the builtin's own; (trial/915-cells-fields) or field(o, k): the builtin's name and its
     two parts */
  let cell_parts = (c: Exp.t): option((string, Exp.t, Exp.t)) => {
    /* (cell_in@<s>(a, i): the type erased) */
    let rec head = (f: Exp.t): Exp.t =>
      switch (Exp.term_of(f)) {
      | TypAp(f, _)
      | Parens(f) => head(f)
      | _ => f
      };
    switch (Exp.term_of(peel(c))) {
    | Ap(Forward | Reverse, f, arg) =>
      switch (Exp.term_of(head(f)), literal_parts(arg)) {
      | (Var(("cell" | "field" | "cell_in") as x), Some([a, i]))
          when is_builtin_name(st, lex, x) =>
        Some((x, a, i))
      | (BuiltinFun(("cell" | "field" | "cell_in") as x), Some([a, i])) =>
        Some((x, a, i))
      | _ => None
      }
    | _ => None
    };
  };
  /* the place a cell names: (statements, the array or object, the index or key, the test that the place is there) */
  let place = (c: Exp.t): (string, string, string, string) =>
    switch (cell_parts(c)) {
    | Some(("field", o, k)) =>
      let (po, vo) = once(go(o));
      switch (Exp.term_of(peel(k))) {
      /* (trial/915-cells-fields) a field named by a literal, o["x"]: the object's own field (one Object.prototype also
         has is asked of the object itself) */
      | Atom(String(s)) =>
        let key = js_string(label_key(s));
        (
          po,
          vo,
          key,
          List.mem(object_prototype_names, s, ~equal=String.equal)
            ? "$R.has(" ++ vo ++ ", " ++ key ++ ")"
            /* asked with in, not by reading it: a host's object may answer a read by a getter that does
               work (a canvas's fillStyle writes its colour out as text), on every write of a field */
            : "(" ++ key ++ " in " ++ vo ++ ")",
        );
      | _ =>
        let (pk, vk) = once("$R.lk(" ++ go(k) ++ ")");
        (po ++ pk, vo, vk, "$R.has(" ++ vo ++ ", " ++ vk ++ ")");
      };
    | Some((_, a, i)) =>
      let (pa, va) = once(go(a));
      let (pi, vi) = once(go(i));
      (pa ++ pi, va, vi, vi ++ " >>> 0 < " ++ va ++ ".length");
    | None =>
      let (pc, vc) = once(go(c));
      let (a, i) = (vc ++ ".$cell", vc ++ ".$i");
      (
        pc,
        a,
        i,
        "(typeof "
        ++ i
        ++ " === \"string\" ? $R.has("
        ++ a
        ++ ", "
        ++ i
        ++ ") : "
        ++ i
        ++ " >>> 0 < "
        ++ a
        ++ ".length)",
      );
    };
  let stmts = (binds: list(string)): string =>
    String.concat(List.map(binds, ~f=b => b ++ "; "));
  let check = (tests: list(string), what: string): string =>
    List.is_empty(tests)
      ? "" : "(" ++ conj(tests) ++ ") || $R.nomatch(\"" ++ what ++ "\"); ";
  let fallback = () => give("$R.run(" ++ go(e) ++ ")");
  let e = peel(e);
  switch (Exp.term_of(e)) {
  | Ap(Forward | Reverse, f, arg) =>
    switch (act_head(st, lex, peel(f))) {
    | Some(x) =>
      let ps = Option.value(literal_parts(arg), ~default=[arg]);
      switch (x, ps) {
      | ("pure" | "pure_in", _) => give(go(arg))
      /* (trial/915-cells-fields) an action of no scope as one with a scope: itself */
      | ("lift_in", _) => act(st, scope, lex, arg, k)
      /* (trial/915-cells-fields) an object's fields, a copy; an array made in a run */
      | ("fields", _) => give("Object.assign({}, " ++ go(arg) ++ ")")
      /* a host's method called, o[k](...): a tuple written out spread into its arguments, () none,
         else one value (an array, a tuple made elsewhere, spread when the call runs); the answer () when the method
         gives none, but where it is dropped */
      | ("call", [o, key, a]) =>
        let args =
          switch (literal_parts(a), Exp.term_of(peel(a))) {
          | (Some(parts), _) =>
            String.concat(~sep=", ", List.map(parts, ~f=go))
          | (None, Tuple([])) => ""
          | (None, _) => "...$R.args(" ++ go(a) ++ ")"
          };
        let callee = "(" ++ go(o) ++ ")[" ++ go(key) ++ "](" ++ args ++ ")";
        switch (k) {
        | ADrop => callee ++ "; "
        | _ => give("$R.unit(" ++ callee ++ ")")
        };
      | ("floats32_in", _) => give("new Float32Array(" ++ go(arg) ++ ")")
      /* ("close the speed gap", 2026-11-30) an array's element read and its value tested, not its index: a typed array
         reads undefined only out of range (and for an Int past 2^53, a BigInt, whose key is no index), so the value says
         what the index's test said; the load's own bounds check is the only one left */
      | ("get" | "get_in", _) =>
        switch (cell_parts(arg)) {
        | Some(("cell" | "cell_in", a, i)) =>
          let t = fresh(st, scope, "t");
          give(
            "(("
            ++ t
            ++ " = ("
            ++ go(a)
            ++ ")["
            ++ go(i)
            ++ "]) !== undefined ? "
            ++ t
            ++ " : $R.oob())",
          );
        | _ =>
          let (pre, a, i, ok) = place(arg);
          pre ++ give("(" ++ ok ++ " ? " ++ a ++ "[" ++ i ++ "] : $R.oob())");
        }
      | ("set" | "set_in", [c, v]) =>
        let (pre, a, i, ok) = place(c);
        let (pv, vv) = once(go(v));
        /* ("close the speed gap") an array's element: its place tested by reading it, as a read is (above); the store's
           own bounds check is then the read's (Gnome world's water on the runner, run 46431582854: 2.4% of the action) */
        let ok =
          switch (cell_parts(c)) {
          | Some(("cell" | "cell_in", _, _)) =>
            a ++ "[" ++ i ++ "] !== undefined"
          | _ => ok
          };
        pre
        ++ pv
        ++ "if (!("
        ++ ok
        ++ ")) $R.oob(); "
        ++ a
        ++ "["
        ++ i
        ++ "] = "
        ++ vv
        ++ "; "
        ++ give("[]");
      | ("bind" | "bind_in", [m, kf]) =>
        let x = fresh(st, scope, "x");
        switch (Exp.term_of(peel(kf))) {
        | Fun(p, body, _, _) =>
          let (tests, binds, lex') = pat(st, scope, lex, p, x);
          act(st, scope, lex, m, AInto(x))
          ++ check(tests, "fun")
          ++ stmts(binds)
          ++ act(st, scope, lex', body, k);
        | _ =>
          act(st, scope, lex, m, AInto(x))
          ++ give("$R.run((" ++ go(kf) ++ ")(" ++ x ++ "))")
        };
      | ("each", [lo, hi, f]) =>
        let i = fresh(st, scope, "i");
        let n = fresh(st, scope, "n");
        let body =
          switch (Exp.term_of(peel(f))) {
          | Fun(p, body, _, _) =>
            let (tests, binds, lex') = pat(st, scope, lex, p, i);
            check(tests, "fun")
            ++ stmts(binds)
            ++ act(st, scope, lex', body, ADrop);
          | _ => "$R.run((" ++ go(f) ++ ")(" ++ i ++ ")); "
          };
        /* ("close the speed gap") a range written out of 1,024 numbers or fewer: the loop's turns are as many as written,
           like its body written out that many times, so it counts no step of its own (each(0, 2, ...): a step each
           time it began, as its first turn is 0) */
        let short =
          switch (int_const(lo), int_const(hi)) {
          | (Some(l), Some(h)) =>
            Bigint.compare(Bigint.(-)(h, l), Bigint.of_int(1024)) <= 0
          | _ => false
          };
        "for ("
        ++ i
        ++ " = "
        ++ go(lo)
        ++ ", "
        ++ n
        ++ " = "
        ++ go(hi)
        ++ "; "
        ++ i
        ++ " < "
        ++ n
        ++ "; "
        ++ i
        ++ "++) { "
        /* (^ticket(915)) each's range is fixed when it starts, so the loop ends: a step counted each 1,024 turns, not each
           turn, still lets a long one be stopped at its deadline; the body's own calls count their own */
        ++ (short ? "" : "if ((" ++ i ++ " & 1023) === 0) { " ++ step ++ "} ")
        ++ body
        ++ "} "
        ++ give("[]");
      | _ => fallback()
      };
    | _ => fallback()
    }
  | If(c, a, b) =>
    "if ("
    ++ opw(go(c))
    ++ ") { "
    ++ act(st, scope, lex, a, k)
    ++ "} else { "
    ++ act(st, scope, lex, b, k)
    ++ "} "
  | Let(p, e1, e2) =>
    let x = fresh(st, scope, "let");
    let v1 = named(st, scope, lex, e1);
    let (tests, binds, lex') = pat(st, scope, lex, p, x);
    x
    ++ " = "
    ++ v1
    ++ "; "
    ++ check(tests, "let")
    ++ stmts(binds)
    ++ act(st, scope, lex', e2, k);
  | _ => fallback()
  };
}
and named = (st: state, scope: scope, lex, e: Exp.t): string =>
  switch (Exp.term_of(e)) {
  | Parens(e')
  | TypFun(_, e', _) => named(st, scope, lex, e')
  | Asc(e', t) =>
    no_type_hole(t);
    named(st, scope, lex, e');
  | Fun(p, body, _, _) =>
    func(st, lex, ~term=e, ~self=None, ~direct=true, p, body)
  | _ => exp(st, scope, lex, e)
  }
/* (^ticket(853)) a recursive function's body as statements, each path ending in a return; or, at a call of the function
   itself in tail position (its name still the definition's: lex finds ~self's JS name), in giving its parameter the
   call's argument and going round the loop again (continue), which sets ~looped. Through what passes the tail position on,
   as exp has them: an if's branches, a let's and a sequence's last part, a case's arms; anything else is returned. The
   call's own name is still compiled, so a function that captures it (it is a closure's variable for the way back,
   HazelJitValue) still does. */
and tail =
    (
      st: state,
      scope: scope,
      lex: list((string, string)),
      ~self: (string, self_target),
      ~looped: ref(bool),
      e: Exp.t,
    )
    : string => {
  let go = exp(st, scope, lex);
  let again = tail(st, scope, lex, ~self, ~looped);
  let (sj, target) = self;
  let rec is_self = (f: Exp.t): bool =>
    switch (Exp.term_of(f)) {
    | Parens(f) => is_self(f)
    | Var(x) =>
      Option.equal(
        String.equal,
        List.Assoc.find(lex, ~equal=String.equal, x),
        Some(sj),
      )
    | _ => false
    };
  let stmts = ss => String.concat(List.map(ss, ~f=s => s ++ "; "));
  switch (Exp.term_of(e)) {
  /* With probes on, don't turn recursion into a loop, so each recursive call gets its own
     call stack entry like in the interpreter */
  | _ when !Id.Map.is_empty(probe_targets^) => "return " ++ go(e) ++ ";"
  | Parens(e)
  | TypFun(_, e, _)
  | Use(_, e) => again(e)
  | Asc(e, t)
  | TypAp(e, t) =>
    no_type_hole(t);
    again(e);
  | TyAlias(tp, ty, e) =>
    note_alias(st, tp, ty);
    again(e);
  /* (Cyrus's review of #2859, bug 2: without opw, a checked run never asked about a hole in the condition, and the
     hole's opaque object, truthy, took the then branch) */
  | If(c, a, b) =>
    "if ("
    ++ opw(go(c))
    ++ ") { "
    ++ again(a)
    ++ " } else { "
    ++ again(b)
    ++ " }"
  /* in parentheses: a statement that began with { (a list's cell, say) would be a block */
  | Seq(a, b) => "(" ++ go(a) ++ "); " ++ again(b)
  | Let(p, e1, e2) when ! params_on^ =>
    let tmp = fresh(st, scope, "let");
    let v1 = named(st, scope, lex, e1);
    let (tests, binds, lex') = pat(st, scope, lex, p, tmp);
    note_direct(st, p, e1, lex');
    note_record(st, p, e1, lex');
    let check =
      List.is_empty(tests)
        ? [] : ["(" ++ conj(tests) ++ ") || $R.nomatch(\"let\")"];
    stmts([tmp ++ " = " ++ v1] @ check @ binds)
    ++ tail(st, scope, lex', ~self, ~looped, e2);
  | Match(scrut, rules) =>
    let tmp = fresh(st, scope, "m");
    let s = go(scrut);
    let arms =
      List.fold_right(
        rules,
        ~f=
          ((p, body), rest) => {
            let (tests, binds, lex') = pat(st, scope, lex, p, tmp);
            let then_ =
              stmts(binds) ++ tail(st, scope, lex', ~self, ~looped, body);
            List.is_empty(tests)
              ? then_
              : "if ("
                ++ conj(tests)
                ++ ") { "
                ++ then_
                ++ " } else { "
                ++ rest
                ++ " }";
          },
        ~init="return $R.nomatch(\"case\");",
      );
    tmp ++ " = " ++ s ++ "; " ++ arms;
  | Ap(Forward | Reverse, f, a) when is_self(f) =>
    switch (target, literal_parts(a)) {
    | (SelfArg(arg), _) =>
      let _: string = go(f);
      looped := true;
      let v = go(a);
      arg ++ " = " ++ v ++ "; continue;";
    /* a direct form's parts, each its parameter: the body reads its pattern's variables, never the parameters, so one
       part's new value can be given before the next is worked out */
    | (SelfParams(ps), Some(es)) when List.length(es) == List.length(ps) =>
      let _: string = go(f);
      looped := true;
      let vs = List.map(es, ~f=go);
      stmts(List.map2_exn(ps, vs, ~f=(p, v) => p ++ " = " ++ v))
      ++ "continue;";
    | (SelfParams(_), _) => "return " ++ go(e) ++ ";"
    }
  | _ => "return " ++ go(e) ++ ";"
  };
}
/* A module: its members, in order, each seeing the ones before it, gathered into one value whose properties are their
   names (as a labeled tuple's), so `M.x` is a property read. Types are erased. A name defined twice is its last. */
and module_ = (st: state, lex, items: list(Mod.t)): string => {
  let inner = {decls: []};
  let name_of_mpat = (mp: MPat.t) => {
    let rec go = (mp: MPat.t) =>
      switch (mp.term) {
      | Var(x) => x
      | Asc(mp, _) => go(mp)
      | _ => unsupported("a module bound by a pattern that is not a name")
      };
    go(mp);
  };
  /* steps: the JS assignments, in order; exports: each member's name and its JS variable, newest first */
  let (steps, exports, _) =
    List.fold_left(
      items, ~init=([], [], lex), ~f=((steps, exports, lex), item: Mod.t) =>
      switch (item.term) {
      | ModLet(p, e) =>
        let tmp = fresh(st, inner, "def");
        /* a member with a form hazel-jit does not compile is a stub that says why if it is called: a view uses
           some of its module's members, not all (a livelit's expand, say, may be a quotation) */
        let (v, compiled) =
          try((named(st, inner, lex, e), true)) {
          | Unsupported(why) => (
              "$R.missing(" ++ js_string(why) ++ ")",
              false,
            )
          };
        let (tests, binds, lex') = pat(st, inner, lex, p, tmp);
        /* (^ticket(853)) a stub has no direct form */
        if (compiled) {
          note_direct(st, p, e, lex');
        };
        let check =
          List.is_empty(tests)
            ? [] : ["(" ++ conj(tests) ++ ") || $R.nomatch(\"module\")"];
        /* the names this member binds: the front of lex' that lex does not have */
        let n = List.length(lex') - List.length(lex);
        let bound = List.filteri(lex', ~f=(i, _) => i < n);
        (steps @ [tmp ++ " = " ++ v] @ check @ binds, bound @ exports, lex');
      | ModuleMod(mp, e) =>
        let x = name_of_mpat(mp);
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
      }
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
        let scope = {decls: []};
        /* a global is compiled on its own: the functions being compiled where it is first used do not capture its
           variables */
        let frames = st.frames;
        st.frames = [];
        /* (^ticket(853)) named, as a let's function is; known to be direct before its body, which may call it */
        switch (direct_arity(d)) {
        | Some(k) => Stdlib.Hashtbl.replace(st.direct, j, k)
        | None => ()
        };
        let v =
          try(named(st, scope, [], d)) {
          | Unsupported(_) as exn =>
            st.frames = frames;
            Stdlib.Hashtbl.remove(st.global_names, x);
            Stdlib.Hashtbl.remove(st.direct, j);
            raise(exn);
          };
        st.frames = frames;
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
    /* (^ticket(769)) checked: a builtin's arguments asked whole first */
    ? checked^
        ? "$R.bc(" ++ js_string(name) ++ ")"
        : (
          switch (native_builtin(name)) {
          | Some(js) => js
          | None => "$R.b[" ++ js_string(name) ++ "]"
          }
        )
    : unsupported("the builtin " ++ name);

/* An elaborated term as the source of a JS function's body, run as new Function("$R", source)(runtime): the builtins it
   uses first, then its value. Raises Unsupported when it holds a form hazel-jit does not compile. */
/* What compiling a term gives: the JS source, and what the way back needs (HazelJitValue.of_js): the constructors'
   types and the type aliases */
type compiled = {
  src: string,
  ctors: Stdlib.Hashtbl.t(string, option(Typ.t)),
  aliases: Stdlib.Hashtbl.t(string, Typ.t),
  funs: Stdlib.Hashtbl.t(int, (Exp.t, list(string))),
  /* (^ticket(769)) whether it holds a hole (compile_full ~holes), so it was compiled checked */
  holes: bool,
};

let rec compile_full =
        (
          ~checked as c=false,
          ~holes=false,
          ~targets=Sample.no_targets,
          ~env: Environment.t(Exp.t),
          e: Exp.t,
        )
        : compiled => {
  let (was, was_ok, was_met) = (checked^, holes_ok^, holes_met^);
  let was_targets = probe_targets^;
  checked := c;
  holes_ok := holes;
  holes_met := false;
  probe_targets := targets;
  let r =
    Stdlib.Fun.protect(
      ~finally=
        () => {
          checked := was;
          holes_ok := was_ok;
          holes_met := was_met;
          probe_targets := was_targets;
        },
      () => {
        let st = {
          env,
          counter: 0,
          globals: [],
          global_names: Stdlib.Hashtbl.create(8),
          ctors: Stdlib.Hashtbl.create(16),
          aliases: Stdlib.Hashtbl.create(8),
          funs: Stdlib.Hashtbl.create(16),
          frames: [],
          direct: Stdlib.Hashtbl.create(16),
          nullary: Stdlib.Hashtbl.create(16),
          record_lits: Stdlib.Hashtbl.create(16),
          records: Stdlib.Hashtbl.create(16),
        };
        let scope = {decls: []};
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
          holes: holes_met^,
        };
      },
    );
  /* (^ticket(769), step 2) a hole met, compiled unchecked: compiled again, checked */
  r.holes && !c ? compile_full(~checked=true, ~holes, ~targets, ~env, e) : r;
};

let compile = (~env: Environment.t(Exp.t), e: Exp.t): string =>
  compile_full(~env, e).src;

/* The same, or the reason it is not compiled */
let try_compile =
    (~env: Environment.t(Exp.t), e: Exp.t): result(string, string) =>
  switch (compile(~env, e)) {
  | src => Ok(src)
  | exception (Unsupported(reason)) => Error(reason)
  };
