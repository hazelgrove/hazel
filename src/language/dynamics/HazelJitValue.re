/* Ported from #2817 (trial/694-view-jit) in Stdlib style: polymorphic comparison throughout, as FastParse does */
open Poly;

/* hazel-jit's boundary (^ticket(694), slice 3): a Hazel value carried into the JS that compiled code works on, a JS value
   carried back as a Hazel value, and a livelit's view run that way.

   Into JS (to_js): numbers, booleans and strings as JS's; a list as cons cells ({h, t}, null for []); a tuple as an array,
   each labeled component also a property by its label; a constructor as {c} or {c, v}. A value of another form (a
   function in a model, say) is not carried: Unsupported, and the caller runs the interpreter as before.

   Back from JS (of_js): the same, the other way; and a JS number, which does not say whether it was an Int or a Float,
   is read by the type expected where it sits. The types come from the compiled term (HazelJit.compiled): each
   constructor's type as elaboration gave it, so a constructor's argument is read at its argument's type, and the term's
   type aliases, so a type that names another is seen through. Where no type is known (Unknown, a type variable), a whole
   number is an Int and any other a Float. Foreign writes instead reject an untyped whole number. A JS function in the answer (an event handler that takes a payload, say, or a
   ViewCmd's continuation) comes back as a Hazel closure when the compiled code made it: each compiled function carries
   the index of its Hazel function and the values it captured ($R.fn), and comes back as that function closed over those
   values. A recursive one, or one hazel-jit did not make, is Unsupported, and the view runs on the interpreter. */

/* On, a livelit's view and update run as JS compiled from its Hazel; off, on the interpreter. On by default; the
   setting Compiled livelits (Settings.compiled_views) sets it, and LivelitProj reads it. */
let enabled = ref(true);

/* (^ticket(716)) What ran how, counted in the page (globalThis.hazelJit: counts by what, and the reasons a view or an
   update went to the interpreter or through Hazel), for a check in a browser to read; nothing else reads it */
let note: Lazy.t(Js_of_ocaml.Js.Unsafe.any) =
  lazy(
    Js_of_ocaml.Js.Unsafe.eval_string(
      {|(function (what, why) {
  var s = globalThis.hazelJit || (globalThis.hazelJit = { counts: {}, why: {} });
  s.counts[what] = (s.counts[what] || 0) + 1;
  if (why) s.why[what + ": " + why] = (s.why[what + ": " + why] || 0) + 1;
})|},
    )
  );
let count = (~why="", what: string): unit =>
  Js_of_ocaml.Js.Unsafe.fun_call(
    Lazy.force(note),
    [|
      Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.string(what)),
      Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.string(why)),
    |],
  );

/* (^report(51), the cost of compiling) Each compilation the page makes, timed in its two parts: hazel-jit writing the JS
   source from the elaborated term (to_js_ms), and the browser making it a function and running the definition's
   module (js_ms), with source size. Opt in to counting nodes with globalThis.hazelJitMeasureNodes = true
   before compilation. A full Exp.map_term just to count nodes can cost more than compiling the term. Kept, the first 400, in globalThis.hazelJit.compiles for
   a check in a browser to read; nothing else reads it. */
let compile_note: Lazy.t(Js_of_ocaml.Js.Unsafe.any) =
  lazy(
    Js_of_ocaml.Js.Unsafe.eval_string(
      {|(function (what, to_js_ms, js_ms, chars, countNodes) {
  var s = globalThis.hazelJit || (globalThis.hazelJit = { counts: {}, why: {} });
  var c = s.compiles || (s.compiles = []);
  if (c.length < 400) c.push({ what: what, to_js_ms: to_js_ms, js_ms: js_ms, chars: chars, nodes: globalThis.hazelJitMeasureNodes === true ? countNodes() : null });
})|},
    )
  );
let note_compile =
    (
      ~what: string,
      ~to_js_ms: float,
      ~js_ms: float,
      ~chars: int,
      ~nodes: unit => int,
    )
    : unit =>
  Js_of_ocaml.Js.Unsafe.fun_call(
    Lazy.force(compile_note),
    Js_of_ocaml.Js.Unsafe.(
      [|
        inject(Js_of_ocaml.Js.string(what)),
        inject(Js_of_ocaml.Js.number_of_float(to_js_ms)),
        inject(Js_of_ocaml.Js.number_of_float(js_ms)),
        inject(Js_of_ocaml.Js.number_of_float(float_of_int(chars))),
        inject(Js_of_ocaml.Js.wrap_callback(nodes)),
      |]
    ),
  );
/* The nodes of a term: expressions, patterns and types, as Exp.map_term visits them */
let nodes_of = (e: Exp.t): int => {
  let n = ref(0);
  let count = (continue, x) => {
    incr(n);
    continue(x);
  };
  let _ =
    Exp.map_term(~f_exp=count, ~f_pat=count, ~f_typ=count, ~f_tpat=count, e);
  n^;
};

open Js_of_ocaml;

/* The ids the way back gives the terms it makes: fresh, each its own. */
module G =
  Grammar.Factory({
    type t = IdTagged.IdTag.t;
    let default_value = () => IdTagged.IdTag.fresh();
  });
/* A list's element type where none is known: ?, which every element has */
let unknown_elt = (): Typ.t => G.Typ.unknown(G.TypeProvenance.internal());

let unsupported = HazelJit.unsupported;

let inject = Js.Unsafe.inject;
let number = (f: float): Js.Unsafe.any => inject(Js.number_of_float(f));
let jstr = (s: string): Js.Unsafe.any => inject(Js.string(s));
let typeof = (v: Js.Unsafe.any): string =>
  Js.to_string(Js.typeof(Js.Unsafe.coerce(v)));
let is_null = (v: Js.Unsafe.any): bool =>
  Js.Unsafe.equals(v, Js.null) || Js.Unsafe.equals(v, Js.undefined);
let is_array = (v: Js.Unsafe.any): bool =>
  Js.to_bool(
    Js.Unsafe.meth_call(
      Js.Unsafe.get(Js.Unsafe.global, "Array"),
      "isArray",
      [|v|],
    ),
  );
let has = (v: Js.Unsafe.any, k: string): bool =>
  Js.to_bool(
    Js.Unsafe.meth_call(
      Js.Unsafe.get(Js.Unsafe.global, "Object"),
      "hasOwn",
      [|v, jstr(k)|],
    ),
  );
let get = (v: Js.Unsafe.any, k: string): Js.Unsafe.any =>
  Js.Unsafe.get(v, k);

/* The runtime ($R), made once */
let runtime: Lazy.t(Js.Unsafe.any) =
  lazy(Js.Unsafe.eval_string("(" ++ HazelJit.Runtime.source ++ ")"));

/* ---- into JS */

let cons = (h: Js.Unsafe.any, t: Js.Unsafe.any): Js.Unsafe.any =>
  Js.Unsafe.obj([|("h", h), ("t", t)|]);

let rec to_js = (v: Exp.t): Js.Unsafe.any =>
  switch (Exp.term_of(v)) {
  | Parens(v)
  | Asc(v, _) => to_js(v)
  /* (^ticket(757)) as the compiled code holds it: a number while safe, a BigInt past that */
  | Atom(SInt(n)) => number(float_of_int(n))
  | Atom(Int(n))
  | Atom(Nat(n)) =>
    HazelJit.safe_int(n)
      ? number(Bigint.to_float(n))
      : Js.Unsafe.fun_call(
          Js.Unsafe.js_expr("BigInt"),
          [|jstr(Bigint.to_string(n))|],
        )
  | Atom(Float(f)) => number(f)
  /* (^ticket(716)) a negative number as the syntax has it, a minus before it: a model read from the program's text, before
     its run has a value (current = -1, found by the browser check on the Polygons slide) */
  | UnOp((Int(Minus) | SInt(Minus) | Float(Minus)) as op, e) =>
    let v = to_js(e);
    typeof(v) == "number"
      ? {
        let n = -. Js.float_of_number(Js.Unsafe.coerce(v));
        number(op != Float(Minus) && n == 0.0 ? 0.0 : n);
      }
      : typeof(v) == "bigint"
          ? Js.Unsafe.fun_call(Js.Unsafe.js_expr("(x => -x)"), [|v|])
          : unsupported(
              "a value hazel-jit does not carry into JS: a minus before a non-number",
            );
  | Atom(Bool(b)) => inject(Js.bool(b))
  | Atom(String(s)) => jstr(s)
  | ListLit((vs, _)) =>
    List.fold_right(
      vs,
      ~f=(v, t) => cons(to_js(v), t),
      ~init=inject(Js.null),
    )
  | Cons(h, t, _) => cons(to_js(h), to_js(t))
  | Tuple(vs) => tuple(vs)
  | Constructor(name, _) => Js.Unsafe.obj([|("c", jstr(name))|])
  | Ap(Forward, { term: Constructor(name, _), _ }, arg) =>
    Js.Unsafe.obj([|("c", jstr(name)), ("v", to_js(arg))|])
  | _ =>
    let s = Exp.show(v);
    unsupported(
      "a value hazel-jit does not carry into JS: "
      ++ (
        String.length(s) > 80 ? String.sub(s, ~pos=0, ~len=80) ++ "..." : s
      ),
    );
  }
and tuple = (vs: list(TupleEntry.t(Exp.t))): Js.Unsafe.any => {
  /* (^ticket(761)) an explicitly unlabeled entry, (_=v), is the entry itself */
  let parts =
    List.map(vs, ~f=entry =>
      switch (TupleEntry.label_status(entry)) {
      | Named(l) => (Some(l), to_js(TupleEntry.value(entry)))
      | NoLabel => (None, to_js(TupleEntry.value(entry)))
      | UnknownLabel => unsupported("a hole")
      }
    );
  let arr = inject(Js.array(Array.of_list(List.map(parts, ~f=snd))));
  /* labeled, as the compiled code makes it: through the runtime's tup, which
     keeps the labels by index ($l) */
  List.exists(parts, ~f=((l, _)) => Option.is_some(l))
    ? Js.Unsafe.meth_call(
        Lazy.force(runtime),
        "tup",
        [|
          arr,
          inject(
            Js.array(
              Array.of_list(
                List.map(parts, ~f=((l, _)) =>
                  switch (l) {
                  | Some(l) => jstr(HazelJit.label_key(l))
                  | None => inject(Js.null)
                  }
                ),
              ),
            ),
          ),
        |],
      )
    : arr;
};

/* ---- back from JS */

type types = {
  env: Environment.t(Exp.t),
  ctors: Stdlib.Hashtbl.t(string, option(Typ.t)),
  aliases: Stdlib.Hashtbl.t(string, Typ.t),
  funs: Stdlib.Hashtbl.t(int, (Exp.t, list(string))),
};

let types_of = (~env, c: HazelJit.compiled): types => {
  env,
  ctors: c.ctors,
  aliases: c.aliases,
  funs: c.funs,
};

/* A type seen through parens, aliases (a few deep) and rec; None when it says nothing about a value's shape */
let rec shape = (ts: types, depth: int, t: Typ.t): option(Typ.t) =>
  switch (t.term) {
  | Parens(t)
  | Rec(_, t)
  /* a parameterized alias applied (UpdateCmd(a), say): its body, the parameter unread */
  | TypAbs(_, t) => shape(ts, depth, t)
  | TypParamAp(t, _) when depth < 8 => shape(ts, depth + 1, t)
  | Var(x) when depth < 8 =>
    switch (Stdlib.Hashtbl.find_opt(ts.aliases, TyVar.written(x))) {
    | Some(t) => shape(ts, depth + 1, t)
    | None => None
    }
  | Var(_)
  | Unknown(_) => None
  /* Any other form says what shape a value has (Atom, List, Prod, Sum,
     Arrow, ...), and of_js reads it as such; one of_js does not know reads
     as no type at all would. */
  | _ => Some(t)
  };

/* (2026-11-07) a whole number that fits an int (31 bits under js_of_ocaml) directly; only a bigger one by its digits,
   through Printf and Bigint.of_string, which cost every number about 2 us */
let whole = (f: float): Bigint.t =>
  Float.abs(f) < 1073741824.0
    ? Bigint.of_int(int_of_float(f))
    : Bigint.of_string(Printf.sprintf("%.0f", f));

/* ~seen: the functions being carried back, outermost first: one met again inside itself is a recursive function (or
   one that captures itself through another), which a Hazel closure cannot hold as a plain value */
let rec of_js =
        (
          ~foreign=false,
          ~seen=[],
          ts: types,
          ty: option(Typ.t),
          v: Js.Unsafe.any,
        )
        : Exp.t => {
  let ty = Option.bind(ty, ~f=shape(ts, 0));
  switch (typeof(v)) {
  | "number" =>
    let f = Js.float_of_number(Js.Unsafe.coerce(v));
    switch (Option.map(ty, ~f=(t: Typ.t) => t.term)) {
    | Some(Atom(Float)) => G.Exp.float(f)
    | Some(Atom(SInt)) => G.Exp.sint(int_of_float(f))
    | Some(Atom(Nat)) => G.Exp.nat(whole(f))
    | Some(Atom(Int)) => G.Exp.big_int(whole(f))
    /* Reconstructed handlers have no type metadata for captures.
       Guessing Int for a whole Float changes how the handler evaluates. */
    | _ when foreign && Float.is_integer(f) =>
      unsupported("foreign number needs its Hazel type")
    | _ when !List.is_empty(seen) && Float.is_integer(f) =>
      unsupported("a captured whole number with no numeric type")
    | _ => Float.is_integer(f) ? G.Exp.big_int(whole(f)) : G.Exp.float(f)
    };
  /* (^ticket(757)) an Int, a Nat or an SInt past a safe integer */
  | "bigint" =>
    let n =
      Bigint.of_string(
        Js.to_string(
          Js.Unsafe.fun_call(Js.Unsafe.js_expr("String"), [|v|]),
        ),
      );
    switch (Option.map(ty, ~f=(t: Typ.t) => t.term)) {
    | Some(Atom(Nat)) => G.Exp.nat(n)
    | Some(Atom(SInt)) => G.Exp.sint(Bigint.to_int_exn(n))
    | Some(Atom(Int)) => G.Exp.big_int(n)
    /* Int and Nat share the JS BigInt representation. Without a recognized
       expected type, only the interpreter can recover which one to store. */
    | _ when foreign => unsupported("foreign number needs its Hazel type")
    | _ => G.Exp.big_int(n)
    };
  | "string" => G.Exp.string(Js.to_string(Js.Unsafe.coerce(v)))
  | "boolean" => G.Exp.bool(Js.to_bool(Js.Unsafe.coerce(v)))
  | "function" when has(v, "$k") =>
    /* a function the compiled code made: its Hazel function, closed over the values it captured, each carried back
       (with no type to go by) */
    if (List.exists(seen, ~f=w => Js.Unsafe.equals(w, v))) {
      unsupported("a recursive function in the answer");
    };
    let k =
      int_of_float(Js.float_of_number(Js.Unsafe.coerce(get(v, "$k"))));
    switch (Stdlib.Hashtbl.find_opt(ts.funs, k)) {
    | None => unsupported("a function the compiled code did not make")
    | Some((term, names)) =>
      let caps = get(v, "$e");
      let values =
        is_null(caps)
          ? []
          : List.mapi(names, ~f=(i, x) =>
              (
                x,
                of_js(
                  ~foreign,
                  ~seen=[v, ...seen],
                  ts,
                  None,
                  Js.Unsafe.get(caps, i),
                ),
              )
            );
      /* Compiled code reads globals through the runtime. The handler
         runs back in Hazel, where the captured locals shadow those globals. */
      G.Exp.closure(Environment.add_bindings(ts.env, values), term);
    };
  | "function" =>
    unsupported(
      "a function in the answer that hazel-jit did not make (a builtin, say)",
    )
  | "object" when is_null(v) =>
    let elt =
      switch (Option.map(ty, ~f=(t: Typ.t) => t.term)) {
      | Some(List(t)) => t
      | _ => unknown_elt()
      };
    G.Exp.list_lit(~ty=elt, []);
  | "object" when is_array(v) => of_tuple(~foreign, ~seen, ts, ty, v)
  | "object" when has(v, "c") =>
    let name = Js.to_string(Js.Unsafe.coerce(get(v, "c")));
    let t = Option.join(Stdlib.Hashtbl.find_opt(ts.ctors, name));
    let ann = Option.map(t, ~f=t => Some(t));
    if (has(v, "v")) {
      let arg_ty =
        switch (Option.bind(t, ~f=shape(ts, 0))) {
        | Some({ term: Arrow(a, _), _ }) => Some(a)
        | _ => None
        };
      G.Exp.ap(
        Forward,
        G.Exp.constructor(name, ann),
        of_js(~foreign, ~seen, ts, arg_ty, get(v, "v")),
      );
    } else {
      G.Exp.constructor(name, ann);
    };
  | "object" when has(v, "h") =>
    let elt =
      switch (Option.map(ty, ~f=(t: Typ.t) => t.term)) {
      | Some(List(t)) => Some(t)
      | _ => None
      };
    let rec walk = (v, acc) =>
      is_null(v)
        ? List.rev(acc)
        : walk(
            get(v, "t"),
            [of_js(~foreign, ~seen, ts, elt, get(v, "h")), ...acc],
          );
    G.Exp.list_lit(
      ~ty=Option.value_or_thunk(elt, ~default=unknown_elt),
      walk(v, []),
    );
  | t => unsupported("a JS " ++ t ++ " in the answer")
  };
}
/* A JS array as a tuple: by the expected product type, its labels and each component's type; with none, the labels the
   array keeps by index ($l) */
and of_tuple =
    (~foreign, ~seen, ts: types, ty: option(Typ.t), v: Js.Unsafe.any): Exp.t => {
  let n =
    int_of_float(Js.float_of_number(Js.Unsafe.coerce(get(v, "length"))));
  let at = i => Js.Unsafe.get(v, i);
  let fields: list((option(string), option(Typ.t))) =
    switch (Option.map(ty, ~f=(t: Typ.t) => t.term)) {
    | Some(Prod(tys)) when List.length(tys) == n =>
      List.map(tys, ~f=entry =>
        switch (Typ.match_tup_label(entry)) {
        | Some((l, t)) => (Some(l), Some(t))
        | None => (None, Some(TupleEntry.value(entry)))
        }
      )
    /* no product of this length expected: the labels the array keeps by
       index ($l, Runtime's tup), or none */
    | _ =>
      let ls = get(v, "$l");
      List.map(List.range(0, n), ~f=i =>
        if (is_null(ls) || is_null(Js.Unsafe.get(ls, i))) {
          (None, None);
        } else {
          (
            Some(
              HazelJit.label_of_key(
                Js.to_string(Js.Unsafe.coerce(Js.Unsafe.get(ls, i))),
              ),
            ),
            None,
          );
        }
      );
    };
  let comps =
    List.mapi(
      fields,
      ~f=(i, (l, t)) => {
        let e = of_js(~foreign, ~seen, ts, t, at(i));
        switch (l) {
        | Some(l) => G.Exp.labeled(l, e)
        | None => Grammar.Unlabeled(e)
        };
      },
    );
  G.Exp.tuple_entries(comps);
};

/* ---- back as a diff (^ticket(709), a sub-experiment of ^ticket(694); Matthew, 2026-11-07: "the answer back (of_js) as a
   diff based on the last time we ran it")

   Carrying a whole answer back costs time in its size. When the last run's answer is at hand, in JS and as the Hazel
   value it was carried back as, only what changed needs carrying: diff, in JS, compares the two answers, and patch
   applies what it says to the last Hazel value, keeping every part that did not change as it was (the same OCaml
   values, shared). What diff compares first is identity: the compiled code builds a new answer functionally, so a part
   it did not touch (a list's tail after the element it replaced, a field it did not set) is the same JS object, and
   diff stops there without looking inside.

   The diff language, as JS values:
     null             the same (nothing to carry)
     {n: v}           new: v, carried back whole (of_js), at the type expected there
     {c: d}           the same constructor, its argument changed by d
     {t: [[i, d]..]}  a tuple of the same length, component i changed by d (the others the same)
     {l: [op..]}      a list, edited in order from its head; after the last op, the rest is the old list's own tail:
                        {k: n} keep the next n elements, {e: d} change the next by d, {i: v} insert v here,
                        {x: 1} drop the next, {a: list} the old list ended: append list's elements, new,
                        {cut: 1} the new list ends here
   A list is walked from its head, so a change at position k costs time in k, not in the list's length; and keeping
   runs costs nothing per element on the Hazel side but walking the OCaml list. */
let diff_js: Lazy.t(Js.Unsafe.any) =
  lazy(
    Js.Unsafe.eval_string(
      {|(function diff(a, b) {
  if (Object.is(a, b)) return null;
  if (a === null || b === null || typeof a !== "object" || typeof b !== "object") return {n: b};
  if (Array.isArray(a)) {
    if (!Array.isArray(b) || a.length !== b.length) return {n: b};
    var ch = [];
    for (var i = 0; i < a.length; i++) {
      if ((a.$l ? a.$l[i] : null) !== (b.$l ? b.$l[i] : null)) return {n: b};
      var d = diff(a[i], b[i]);
      if (d !== null) ch.push([i, d]);
    }
    return ch.length ? {t: ch} : null;
  }
  if (Object.hasOwn(a, "c")) {
    if (!Object.hasOwn(b, "c") || a.c !== b.c || Object.hasOwn(a, "v") !== Object.hasOwn(b, "v")) return {n: b};
    if (!Object.hasOwn(a, "v")) return null;
    var dc = diff(a.v, b.v);
    return dc === null ? null : {c: dc};
  }
  if (Object.hasOwn(a, "h")) {
    if (!Object.hasOwn(b, "h")) return {n: b};
    var ops = [], keep = 0;
    for (;;) {
      if (a === b) break;
      if (a === null) { if (keep) ops.push({k: keep}); keep = 0; ops.push({a: b}); break; }
      if (b === null) { if (keep) ops.push({k: keep}); keep = 0; ops.push({cut: 1}); break; }
      if (b.t === a) { if (keep) ops.push({k: keep}); keep = 0; ops.push({i: b.h}); b = b.t; continue; }
      if (a.t === b) { if (keep) ops.push({k: keep}); keep = 0; ops.push({x: 1}); a = a.t; continue; }
      var de = diff(a.h, b.h);
      if (de === null) keep++;
      else { if (keep) ops.push({k: keep}); keep = 0; ops.push({e: de}); }
      a = a.t; b = b.t;
    }
    return ops.length ? {l: ops} : null;
  }
  return {n: b};
})|},
    )
  );
let diff = (a: Js.Unsafe.any, b: Js.Unsafe.any): Js.Unsafe.any =>
  Js.Unsafe.fun_call(Lazy.force(diff_js), [|a, b|]);

let js_list = (v: Js.Unsafe.any): list(Js.Unsafe.any) => {
  let n =
    int_of_float(Js.float_of_number(Js.Unsafe.coerce(get(v, "length"))));
  List.map(List.range(0, n), ~f=i => Js.Unsafe.get(v, i));
};
let int_of = (v: Js.Unsafe.any): int =>
  int_of_float(Js.float_of_number(Js.Unsafe.coerce(v)));

/* A diff applied to the last answer's Hazel value. A diff that does not fit the value (it was not made from this
   value's answer) is Unsupported. */
let rec patch =
        (ts: types, ty: option(Typ.t), old: Exp.t, d: Js.Unsafe.any): Exp.t =>
  if (is_null(d)) {
    old;
  } else {
    let ty = Option.bind(ty, ~f=shape(ts, 0));
    if (has(d, "n")) {
      let v = get(d, "n");
      /* (^ticket(715)) a number with no type to read it by, where a number was: read as that one was, so a whole Float
         stays a Float */
      switch (ty, typeof(v), Exp.term_of(old)) {
      | (None, "number", Atom(Float(_))) =>
        G.Exp.float(Js.float_of_number(Js.Unsafe.coerce(v)))
      | (None, "number", Atom(SInt(_))) =>
        G.Exp.sint(int_of_float(Js.float_of_number(Js.Unsafe.coerce(v))))
      | _ => of_js(ts, ty, v)
      };
    } else {
      switch (Exp.term_of(old)) {
      | Parens(e)
      | Asc(e, _) => patch(ts, ty, e, d)
      | Ap(Forward, { term: Constructor(name, _), _ } as c, arg)
          when has(d, "c") =>
        let arg_ty =
          switch (
            Option.bind(
              Option.join(Stdlib.Hashtbl.find_opt(ts.ctors, name)),
              ~f=shape(ts, 0),
            )
          ) {
          | Some({ term: Arrow(a, _), _ }) => Some(a)
          | _ => None
          };
        G.Exp.ap(Forward, c, patch(ts, arg_ty, arg, get(d, "c")));
      | Tuple(items) when has(d, "t") =>
        let changes =
          js_list(get(d, "t"))
          |> List.map(~f=p =>
               (int_of(Js.Unsafe.get(p, 0)), Js.Unsafe.get(p, 1))
             );
        let tys =
          switch (Option.map(ty, ~f=(t: Typ.t) => t.term)) {
          | Some(Prod(tys)) when List.length(tys) == List.length(items) =>
            List.map(tys, ~f=entry => Some(TupleEntry.value(entry)))
          | _ => List.map(items, ~f=_ => None)
          };
        G.Exp.tuple_entries(
          List.mapi(List.zip_exn(items, tys), ~f=(i, (entry, t)) =>
            switch (List.Assoc.find(changes, ~equal=Int.equal, i)) {
            | None => entry
            | Some(di) => TupleEntry.map(e => patch(ts, t, e, di), entry)
            }
          ),
        );
      | ListLit((xs, lty)) when has(d, "l") =>
        let elt =
          switch (Option.map(ty, ~f=(t: Typ.t) => t.term)) {
          | Some(List(t)) => Some(t)
          | _ => None
          };
        let rec walk_js = (v, acc) =>
          is_null(v)
            ? acc
            : walk_js(get(v, "t"), [of_js(ts, elt, get(v, "h")), ...acc]);
        /* acc: the new list's elements so far, reversed; xs: what is left of the old list */
        let rec go = (ops, xs, acc) =>
          switch (ops) {
          | [] => List.rev_append(acc, xs)
          | [op, ...ops] =>
            if (has(op, "k")) {
              let rec keep = (n, xs, acc) =>
                n == 0
                  ? (xs, acc)
                  : (
                    switch (xs) {
                    | [x, ...xs] => keep(n - 1, xs, [x, ...acc])
                    | [] => unsupported("patch: kept past the list's end")
                    }
                  );
              let (xs, acc) = keep(int_of(get(op, "k")), xs, acc);
              go(ops, xs, acc);
            } else if (has(op, "e")) {
              switch (xs) {
              | [x, ...xs] =>
                go(ops, xs, [patch(ts, elt, x, get(op, "e")), ...acc])
              | [] => unsupported("patch: changed past the list's end")
              };
            } else if (has(op, "i")) {
              go(ops, xs, [of_js(ts, elt, get(op, "i")), ...acc]);
            } else if (has(op, "x")) {
              switch (xs) {
              | [_, ...xs] => go(ops, xs, acc)
              | [] => unsupported("patch: dropped past the list's end")
              };
            } else if (has(op, "a")) {
              List.rev(walk_js(get(op, "a"), acc));
            } else if (has(op, "cut")) {
              List.rev(acc);
            } else {
              unsupported("patch: an edit it does not know");
            }
          };
        G.Exp.list_lit(~ty=lty, go(js_list(get(d, "l")), xs, []));
      | _ => unsupported("patch: the diff does not fit the value")
      };
    };
  };

/* ---- running compiled code */

/* A compiled term's value: its source run as new Function("$R", src)(runtime) */
let instantiate = (src: string): Js.Unsafe.any =>
  Js.Unsafe.fun_call(
    Js.Unsafe.pure_js_expr(
      "(function (src, R) { return new Function('$R', src)(R); })",
    ),
    [|jstr(src), Lazy.force(runtime)|],
  );

/* What a JS exception says */
let message = (exn: exn): string =>
  switch (Js_error.of_exn(exn)) {
  | Some(e) => Js_error.message(e)
  | None => Exn.to_string(exn)
  };

/* A livelit's view, compiled: the definition (its elaborated module) compiled once and run, its view member kept, with
   the types the way back reads by */
type view = {
  revision: int,
  fn: Js.Unsafe.any,
  /* the definition's module, compiled: its other members (update, ^ticket(715)) */
  members: Js.Unsafe.any,
  types,
};

let now = (): float =>
  Js.float_of_number(
    Js.Unsafe.meth_call(
      Js.Unsafe.get(Js.Unsafe.global, "performance"),
      "now",
      [||],
    ),
  );

let serial = ref(0);
let revision = (view: view) => view.revision;

/* A definition can run arbitrary dependencies before it returns its
   view. Bound that work just like a view or update, including on the
   first draw when no interpreter fallback has run. */
let main_thread_ms = 50.;
let main_thread_fuel = 50_000_000;
/* f () with that budget on the compiled code's runtime, taken off after, whatever happens */
let with_budget = (f: unit => 'a): 'a => {
  let r = Lazy.force(runtime);
  let off = () => ignore(Js.Unsafe.meth_call(r, "unlimit", [||]));
  ignore(
    Js.Unsafe.meth_call(
      r,
      "limit",
      [|
        Js.Unsafe.inject(main_thread_fuel),
        Js.Unsafe.inject(main_thread_ms),
      |],
    ),
  );
  switch (f()) {
  | v =>
    off();
    v;
  | exception exn =>
    off();
    raise(exn);
  };
};

let compile_view =
    (~env: Environment.t(Exp.t), def: Exp.t): result(view, string) => {
  let t0 = now();
  switch (HazelJit.compile_full(~env, def)) {
  | exception (HazelJit.Unsupported(why)) => Error(why)
  | c =>
    let t1 = now();
    switch (with_budget(() => instantiate(c.src))) {
    | exception exn =>
      Error("the compiled definition did not run: " ++ message(exn))
    | m =>
      let t2 = now();
      let js_ms = t2 -. t1;
      note_compile(
        ~what="a livelit's definition",
        ~to_js_ms=t1 -. t0,
        ~js_ms,
        ~chars=String.length(c.src),
        ~nodes=() =>
        nodes_of(def)
      );
      let fn = get(m, "view");
      if (typeof(fn) != "function") {
        Error("the definition has no view member");
      } else if (has(fn, "$missing")) {
        Error(
          "its view did not compile: "
          ++ Js.to_string(Js.Unsafe.coerce(get(fn, "$missing"))),
        );
      } else {
        Ok({
          fn,
          revision: {
            incr(serial);
            serial^;
          },
          members: m,
          types: types_of(~env, c),
        });
      };
    };
  };
};

/* Each definition compiled once (eval_view's): the last few definitions, by their term, each with its compiled view or
   why it has none. A view whose answer once failed to come back is not tried again. */
let cache: ref(list((Exp.t, result(view, string)))) = ref([]);
let same_def = (a: Exp.t, b: Exp.t): bool =>
  phys_equal(a, b) || Exp.fast_equal(a, b);
let view_of_def =
    (~env: Environment.t(Exp.t), def: Exp.t): result(view, string) =>
  switch (List.find(cache^, ~f=((d, _)) => same_def(d, def))) {
  | Some((_, r)) => r
  | None =>
    let r = compile_view(~env, def);
    cache := [(def, r), ...List.filteri(cache^, ~f=(i, _) => i < 15)];
    r;
  };
let give_up = (def: Exp.t, why: string): unit =>
  cache :=
    List.map(cache^, ~f=((d, r)) =>
      same_def(d, def) ? (d, Error(why)) : (d, r)
    );

/* A compiled command owns its continuations. Run foreign reads and
   writes in JS so an update's work stays compiled. Publish writes only
   after the returned model has crossed the boundary successfully. */
let command_tag = cmd =>
  typeof(cmd) == "object"
  && !is_null(cmd)
  && has(cmd, "c")
  && has(cmd, "v")
  && typeof(get(cmd, "c")) == "string"
    ? Js.to_string(Js.Unsafe.coerce(get(cmd, "c")))
    : unsupported("expected a command with a payload");

let pair = v =>
  if (is_array(v) && int_of(get(v, "length")) == 2) {
    (Js.Unsafe.get(v, 0), Js.Unsafe.get(v, 1));
  } else {
    unsupported("expected a pair in a foreign command");
  };

let foreign_parts = r => {
  if (command_tag(r) != "ForeignRef") {
    unsupported("expected a ForeignRef");
  };
  let (id, init) = pair(get(r, "v"));
  if (typeof(id) != "string") {
    unsupported("expected a foreign id");
  };
  (Js.to_string(Js.Unsafe.coerce(id)), init);
};

let run_commands = (~writes, original) => {
  let read = (id, init) =>
    switch (Option.bind(writes, ~f=t => Stdlib.Hashtbl.find_opt(t, id))) {
    | Some((_, value)) => value
    | None =>
      switch (ForeignStore.find(id)) {
      | Some(old) => to_js(old)
      | None => init
      }
    };
  let rec walk = (~modifier=None, cmd, waiting) => {
    let tag = command_tag(cmd);
    let payload = get(cmd, "v");
    switch (tag) {
    | "%Pure" when Option.is_some(writes) =>
      switch (waiting) {
      | [] => cmd
      | _ => unsupported("a JS computation inside Bind")
      }
    | "Pure" =>
      switch (waiting) {
      | [] => cmd
      | [k, ...more] => resume(k, payload, more)
      }
    | "Bind" =>
      let (first, k) = pair(payload);
      walk(first, [k, ...waiting]);
    | "GetForeign" =>
      let (r, k) = pair(payload);
      let (id, init) = foreign_parts(r);
      let modifier =
        has(cmd, "$modifier") ? Some(get(cmd, "$modifier")) : None;
      resume(~modifier, k, read(id, init), waiting);
    | "SetForeign" =>
      let (args, k) = pair(payload);
      let (r, value) = pair(args);
      let (id, _) = foreign_parts(r);
      switch (writes) {
      | None => unsupported("a view cannot write foreign data")
      | Some(t) =>
        Stdlib.Hashtbl.replace(t, id, (modifier, value));
        resume(k, inject(Js.array([||])), waiting);
      };
    /* A view may require editor handlers for splices. In that case
       give the original command to the existing reader. No writes
       have occurred, since a view can only read. */
    | _ when Option.is_none(writes) => original
    | _ => unsupported("unsupported compiled command " ++ tag)
    };
  }
  and resume = (~modifier=None, k, value, waiting) =>
    typeof(k) == "function"
      ? walk(~modifier, Js.Unsafe.fun_call(k, [|value|]), waiting)
      : unsupported("expected a command continuation");
  walk(original, []);
};

/* (^ticket(714)) The two halves of run_view, apart: the compiled view called on the model, its answer left in JS (to draw
   straight from: HazelJitDOM); and that answer carried back as a Hazel value, when something asks for one */
/* Why a compiled view did not run: its model could not be carried into JS (Model: that model's fault, and a later one
   may be carried, so the definition is kept), or the compiled code itself failed (Call).
   (^report(46), 2026-11-07: the Witch slide's ^picture drew first from the model as written, before the program's run,
   which holds the splice's code, skinned(dressed(outfit)), not a value. That refusal gave up on the definition for
   good, so after the run, with the picture in the model, the view still ran on the interpreter: 88 ms in Firefox.) */
type call_failure =
  | Model(string)
  | Call(string);
let call_view_why =
    (v: view, model: Exp.t): result(Js.Unsafe.any, call_failure) =>
  switch (to_js(model)) {
  | exception (HazelJit.Unsupported(why)) => Error(Model(why))
  | exception exn => Error(Model(message(exn)))
  | m =>
    switch (
      {
        let cmd = Js.Unsafe.fun_call(v.fn, [|m|]);
        run_commands(~writes=None, cmd);
      }
    ) {
    | js => Ok(js)
    | exception (HazelJit.Unsupported(why)) => Error(Call(why))
    | exception exn => Error(Call(message(exn)))
    }
  };
let answer_of = (v: view, js: Js.Unsafe.any): result(Exp.t, string) =>
  switch (of_js(v.types, None, js)) {
  | e => Ok(e)
  | exception (HazelJit.Unsupported(why)) => Error(why)
  | exception exn => Error(message(exn))
  };

/* Use the same compiled module as the view. The driver receives only
   the bound callback, never the module or a member chosen by the slide.
   Each mount gets its own binding, even when its view came from cache. */
let surface =
    (v: view, deliver: Js.Unsafe.any): result(Js.Unsafe.any, string) =>
  try({
    let fn = get(v.members, "surface");
    if (!has(v.members, "surface") || typeof(fn) != "function") {
      Error("the definition has no surface function");
    } else if (has(fn, "$missing")) {
      Error(
        "its surface did not compile: "
        ++ Js.to_string(Js.Unsafe.coerce(get(fn, "$missing"))),
      );
    } else if (typeof(deliver) != "function"
               || typeof(get(deliver, "bindings")) != "function") {
      Error("invalid surface delivery binding");
    } else {
      let respond =
        Js.Unsafe.meth_call(
          Lazy.force(runtime),
          "bindSurface",
          [|fn, deliver|],
        );
      typeof(respond) == "function"
        ? Ok(respond) : Error("invalid surface callback");
    };
  }) {
  | HazelJit.Unsupported(why) => Error(why)
  | exn => Error(message(exn))
  };

/* The same data boundary as a model preserves tuple labels, lists and
   integer precision. Closures and external handles cannot pass through. */
let surface_snapshot = (value: Exp.t): result(Js.Unsafe.any, string) =>
  switch (to_js(value)) {
  | data => Ok(data)
  | exception (HazelJit.Unsupported(why)) => Error(why)
  | exception exn => Error(message(exn))
  };

/* A replacement can change type even when the JS value is identical.
   For foreign_modify use the callback's result annotation or a known
   arithmetic result. Without evidence, of_js rejects ambiguous numbers. */
let modifier_result = (ts: types, f) => {
  let rec result = e =>
    switch (Exp.term_of(e)) {
    | Parens(inner) => result(inner)
    | Asc(_, ty) => Some(ty)
    | Atom(Int(_))
    | BinOp(Int(Plus | Minus | Times | Divide | Power), _, _) =>
      Some(G.Typ.int())
    | Atom(Float(_))
    | BinOp(Float(Plus | Minus | Times | Divide | Power), _, _) =>
      Some(G.Typ.float())
    /* Other expressions need their own type evidence. */
    | _ => None
    };
  if (typeof(f) != "function" || !has(f, "$k")) {
    None;
  } else {
    switch (Stdlib.Hashtbl.find_opt(ts.funs, int_of(get(f, "$k")))) {
    | Some(({ term: Fun(_, body, _, _), _ }, _)) => result(body)
    /* Only a known Hazel function provides a body to inspect. */
    | Some(_)
    | None => None
    };
  };
};

/* Returning a model still leaves the editor free to reject its syntax.
   Hand the caller the writes to commit only after that check. */
let prepare_update =
    (v: view, model: Exp.t, action: Exp.t)
    : result((Exp.t, unit => unit), string) => {
  let update = get(v.members, "update");
  if (typeof(update) != "function") {
    Error("the definition has no update member");
  } else if (has(update, "$missing")) {
    Error(
      "its update did not compile: "
      ++ Js.to_string(Js.Unsafe.coerce(get(update, "$missing"))),
    );
  } else {
    switch (
      {
        let before = to_js(model);
        let cmd =
          Js.Unsafe.fun_call(
            Js.Unsafe.fun_call(update, [|before|]),
            [|to_js(action)|],
          );
        let pending = Stdlib.Hashtbl.create(4);
        let staged =
          List.mem(
            ["%Bind", "%Call", "%Host"],
            command_tag(cmd),
            ~equal=String.equal,
          );
        let answer =
          staged
            ? Js.Unsafe.meth_call(Lazy.force(runtime), "stageJS", [|cmd|])
            : run_commands(~writes=Some(pending), cmd);
        let ty = Stdlib.Hashtbl.find_opt(v.types.aliases, "Model");
        let result =
          patch(v.types, ty, model, diff(before, get(answer, "v")));
        let converted =
          Stdlib.Hashtbl.fold(
            (id, (modifier, value), acc) => {
              let ty = Option.bind(modifier, ~f=modifier_result(v.types));
              let updated = of_js(~foreign=true, v.types, ty, value);
              [(id, updated), ...acc];
            },
            pending,
            [],
          );
        (
          result,
          () => {
            if (staged) {
              ignore(Js.Unsafe.meth_call(answer, "commit", [||]));
            };
            List.iter(converted, ~f=((id, value)) =>
              ForeignStore.set(id, value)
            );
          },
        );
      }
    ) {
    | m => Ok(m)
    | exception (HazelJit.Unsupported(why)) => Error(why)
    | exception exn => Error(message(exn))
    };
  };
};

let call_update = (v, model, action) =>
  Result.map(
    prepare_update(v, model, action),
    ~f=((result, commit)) => {
      commit();
      result;
    },
  );
