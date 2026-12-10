/* hazel-jit's boundary (^ticket(694), slice 3): a Hazel value carried into the JS that compiled code works on, a JS value
   carried back as a Hazel value, and a livelit's view run that way.

   Into JS (to_js): numbers, booleans and strings as JS's; a list as a segment of an array ({$a, $i}, null for [];
   ^ticket(909)), and back from cells, a segment, or cells ending in a segment; a tuple as an array,
   each labeled component also a property by its label, and one whose every component is labeled a plain object (^ticket(847));
   a constructor as {$c} or {$c, $v} (keys no record has: decision 2 of ^report(54)). A value of another form (a
   function in a model, say) is not carried: Unsupported, and the caller runs the interpreter as before.

   Back from JS (of_js): the same, the other way; and a JS number, which does not say whether it was an Int or a Float,
   is read by the type expected where it sits. The types come from the compiled term (HazelJit.compiled): each
   constructor's type as elaboration gave it, so a constructor's argument is read at its argument's type, and the term's
   type aliases, so a type that names another is seen through. Where no type is known (Unknown, a type variable), a whole
   number is an Int and any other a Float. A JS function in the answer (an event handler that takes a payload, say, or a
   ViewCmd's continuation) comes back as a Hazel closure when the compiled code made it: each compiled function carries
   the index of its Hazel function and the values it captured ($R.fn), and comes back as that function closed over those
   values. A recursive one, or one hazel-jit did not make, is Unsupported, and the view runs on the interpreter. */

/* The setting (Settings: Compiled views): on, a livelit's view runs as JS compiled from its Hazel */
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
   module (js_ms); with the source's size and the term's nodes. Kept, the last 400, in globalThis.hazelJit.compiles for
   a check in a browser to read; nothing else reads it. */
let compile_note: Lazy.t(Js_of_ocaml.Js.Unsafe.any) =
  lazy(
    Js_of_ocaml.Js.Unsafe.eval_string(
      {|(function (what, to_js_ms, js_ms, chars, nodes) {
  var s = globalThis.hazelJit || (globalThis.hazelJit = { counts: {}, why: {} });
  var c = s.compiles || (s.compiles = []);
  if (c.length < 400) c.push({ what: what, to_js_ms: to_js_ms, js_ms: js_ms, chars: chars, nodes: nodes });
})|},
    )
  );
let note_compile =
    (~what: string, ~to_js_ms: float, ~js_ms: float, ~chars: int, ~nodes: int)
    : unit =>
  Js_of_ocaml.Js.Unsafe.fun_call(
    Lazy.force(compile_note),
    Js_of_ocaml.Js.Unsafe.(
      [|
        inject(Js_of_ocaml.Js.string(what)),
        inject(Js_of_ocaml.Js.number_of_float(to_js_ms)),
        inject(Js_of_ocaml.Js.number_of_float(js_ms)),
        inject(Js_of_ocaml.Js.number_of_float(float_of_int(chars))),
        inject(Js_of_ocaml.Js.number_of_float(float_of_int(nodes))),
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

/* (^report(46)'s next step 3: which time does a page see for a compiled view?) Each livelit view the app draws leaves,
   under its livelit's name, a way to run it again on the same model, bypassing the app's memo of the last answer: as
   the app runs it compiled (the model in, the call, its commands run, the drawing), the compiled view without its
   drawing, and on the interpreter (the definition and the view evaluated, its command run, HazelDOM's drawing).
   globalThis.hazelJit.bench(name, n) times each n times, after 3 untimed, and puts the counts back as they were. For a
   check in a browser to call; nothing in the app does. */
let bench_js: Lazy.t(Js_of_ocaml.Js.Unsafe.any) =
  lazy(
    Js_of_ocaml.Js.Unsafe.eval_string(
      {|(function (key, compiled, view_only, interpreted) {
  var s = globalThis.hazelJit || (globalThis.hazelJit = { counts: {}, why: {} });
  s.views = s.views || {};
  s.views[key] = { compiled: compiled, view_only: view_only, interpreted: interpreted, drawn: ((s.views[key] || {}).drawn || 0) + 1 };
  /* (a browser's clock may tick in whole milliseconds, Firefox's here: each sample is a loop of calls at least 25 ms
     long, divided by its count) */
  s.bench = s.bench || function (key, n) {
    var v = s.views[key];
    if (!v) return null;
    var keep = JSON.stringify({ counts: s.counts, why: s.why });
    var time = function (f) {
      var said = "", t0 = performance.now();
      for (var i = 0; i < 3; i++) said = String(f());
      var per = Math.max((performance.now() - t0) / 3, 0.01), reps = Math.max(1, Math.ceil(25 / per));
      var ts = [];
      for (var i = 0; i < n; i++) {
        var t1 = performance.now();
        for (var r = 0; r < reps; r++) f();
        ts.push((performance.now() - t1) / reps);
      }
      ts.sort(function (a, b) { return a - b; });
      return { median: ts[n >> 1], fastest: ts[0], slowest: ts[n - 1], reps: reps, said: said, all: ts };
    };
    var out = { key: key, n: n, drawn: v.drawn, compiled: time(v.compiled), view_only: time(v.view_only), interpreted: time(v.interpreted) };
    var k = JSON.parse(keep); s.counts = k.counts; s.why = k.why;
    return out;
  };
})|},
    )
  );
/* each run says how it ran: "compiled", or why not */
let register_bench =
    (
      key: string,
      ~compiled: unit => string,
      ~view_only: unit => string,
      ~interpreted: unit => string,
    )
    : unit => {
  let wrap = (f: unit => string) =>
    Js_of_ocaml.Js.Unsafe.inject(
      Js_of_ocaml.Js.wrap_callback(() => Js_of_ocaml.Js.string(f())),
    );
  Js_of_ocaml.Js.Unsafe.fun_call(
    Lazy.force(bench_js),
    [|
      Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.string(key)),
      wrap(compiled),
      wrap(view_only),
      wrap(interpreted),
    |],
  );
};

open Js_of_ocaml;

/* The ids the way back gives the terms it makes: FreshGrammar's, each its own. (^ticket(694), 2026-11-07, for measuring
   only) While shared_ids is set, every term it makes gets one shared, invalid id instead, as CallMemo's keys do, to see
   what making ids costs it. */
let shared_ids = ref(false);
let shared_tag = IdTagged.IdTag.mk_internal([Id.invalid]);
module G =
  Grammar.Factory({
    type t = IdTagged.IdTag.t;
    let default_value = () =>
      shared_ids^ ? shared_tag : IdTagged.IdTag.fresh();
  });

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
/* (^ticket(909)) a list's elements: its cells' heads, then, if it ends in a segment (a node whose $a is an array), the
   segment's; every node is {$h, $n, $a, $i}, a cell's $a undefined */
let elements = (v: Js.Unsafe.any): list(Js.Unsafe.any) => {
  let int = (x: Js.Unsafe.any) =>
    int_of_float(Js.float_of_number(Js.Unsafe.coerce(x)));
  let is_undefined = (x: Js.Unsafe.any): bool =>
    Js.Unsafe.equals(x, Js.undefined);
  let rec go = (v, acc) =>
    if (is_null(v)) {
      List.rev(acc);
    } else if (!is_undefined(get(v, "$a"))) {
      let a = get(v, "$a");
      List.rev_append(
        acc,
        List.map(
          List.range(int(get(v, "$i")), int(get(a, "length"))), ~f=k =>
          Js.Unsafe.get(a, k)
        ),
      );
    } else {
      go(get(v, "$n"), [get(v, "$h"), ...acc]);
    };
  go(v, []);
};

/* ---- into JS */

let cons = (h: Js.Unsafe.any, t: Js.Unsafe.any): Js.Unsafe.any =>
  Js.Unsafe.obj([|("$h", h), ("$n", t)|]);

/* (^ticket(769); Matthew, 2026-11-25: "arguments with holes. JIT code with holes.") What compiled code cannot hold (a
   hole, an indeterminate term such as ? + 1, a function of the interpreter's) crosses as an opaque object, {$opaque: k},
   the term itself kept here at k: compiled code may move it, never open it (the checked version asks HazelJit.Runtime's
   op, no and deep first), and of_js gives back the very term that went in, so a probe or a fill sees what it would have
   seen. A hole's cast, (? : Int), is kept with it, as the interpreter's answer shows it. On only for a mixed call
   (HazelJitMixed.call, between opaque_begin and opaque_end); elsewhere, a livelit's view or a page, such a value is
   Unsupported as before. */
let opaque_on = ref(false);
let opaque_terms: Stdlib.Hashtbl.t(int, Exp.t) = Stdlib.Hashtbl.create(8);
/* (a call with no hole leaves the table empty, and clearing an empty table is skipped: nothing allocated per call) */
let opaque_begin = (): unit => {
  if (Stdlib.Hashtbl.length(opaque_terms) > 0) {
    Stdlib.Hashtbl.clear(opaque_terms);
  };
  opaque_on := true;
};
let opaque_end = (): unit => {
  opaque_on := false;
  if (Stdlib.Hashtbl.length(opaque_terms) > 0) {
    Stdlib.Hashtbl.clear(opaque_terms);
  };
};
let opaque_count = (): int => Stdlib.Hashtbl.length(opaque_terms);
let opaque = (v: Exp.t): Js.Unsafe.any => {
  let k = Stdlib.Hashtbl.length(opaque_terms);
  Stdlib.Hashtbl.replace(opaque_terms, k, v);
  Js.Unsafe.obj([|("$opaque", number(float_of_int(k)))|]);
};
let is_opaque = (v: Js.Unsafe.any): bool =>
  String.equal(typeof(v), "object") && !is_null(v) && has(v, "$opaque");
let opaque_key = (v: Js.Unsafe.any): int =>
  int_of_float(Js.float_of_number(Js.Unsafe.coerce(get(v, "$opaque"))));
/* (^ticket(769), step 2) set while an answer from code with a hole compiled in it comes back: its holes are opaque too,
   held by negative keys in HazelJit.hole_terms */
let holes_back = ref(false);

/* (^ticket(915), trial/915-cells-interp) While a page's call goes the old way (HazelLibCore's jit_function, slow), each
   typed array the page gave is held in the interpreter's table by a handle (BuiltinsAct), a constructor %arr:N. This
   gives compiled code the page's own array for a handle's name, so it reads and writes it in place, as the converters
   pass it on the fast way. None outside such a call: a handle is then a constructor, as before. */
let page_array: ref(option(string => option(Js.Unsafe.any))) = ref(None);

let rec to_js = (v: Exp.t): Js.Unsafe.any =>
  switch (Exp.term_of(v)) {
  | Parens(v) => to_js(v)
  | Asc(inner, _) =>
    let js = to_js(inner);
    /* (^ticket(769)) a hole with its cast: the cast kept with it */
    if (opaque_on^ && is_opaque(js)) {
      Stdlib.Hashtbl.replace(opaque_terms, opaque_key(js), v);
    };
    js;
  /* (^ticket(757)) as the compiled code holds it: a number while safe, a BigInt past that */
  | Atom(Int(n))
  | Atom(Nat(n)) =>
    HazelJit.safe_int(n)
      ? number(Bigint.to_float(n))
      : Js.Unsafe.fun_call(
          Js.Unsafe.js_expr("BigInt"),
          [|jstr(Bigint.to_string(n))|],
        )
  | Atom(SInt(n)) => number(float_of_int(n))
  | Atom(Float(f)) => number(f)
  /* (^ticket(716)) a negative number as the syntax has it, a minus before it: a model read from the program's text, before
     its run has a value (current = -1, found by the browser check on the Polygons slide) */
  | UnOp(Int(Minus) | Float(Minus), e) =>
    let n = to_js(e);
    String.equal(typeof(n), "number")
      ? number(-. Js.float_of_number(Js.Unsafe.coerce(n)))
      : String.equal(typeof(n), "bigint")
          ? Js.Unsafe.fun_call(Js.Unsafe.js_expr("(x => -x)"), [|n|])
          /* (^ticket(769)) a minus before a hole: indeterminate, carried whole */
          : opaque_on^
              ? opaque(v)
              : unsupported(
                  "a value hazel-jit does not carry into JS: a minus before a non-number",
                );
  | Atom(Bool(b)) => inject(Js.bool(b))
  | Atom(String(s)) => jstr(s)
  /* (^ticket(909)) a list literal as a segment of an array, {$a, $i}, as compiled code makes one */
  | ListLit([]) => inject(Js.null)
  | ListLit([v0, ..._] as vs) =>
    Js.Unsafe.obj([|
      ("$h", to_js(v0)),
      ("$n", inject(Js.undefined)),
      ("$a", inject(Js.array(Array.of_list(List.map(vs, ~f=to_js))))),
      ("$i", inject(Js.number_of_float(0.))),
    |])
  | Cons(h, t) => cons(to_js(h), to_js(t))
  | Tuple(vs) => tuple(vs)
  | TupLabel(_) => tuple([v])
  | Constructor(name, _) =>
    switch (Option.bind(page_array^, ~f=find => find(name))) {
    | Some(a) => a
    /* an interpreter array's or object's handle: compiled code would read the bare constructor as the array or object
       itself (fields of it gave (c = "%obj:7"), size of it NaN), so it does not cross, and a mixed call falls back */
    | None
        when
          String.is_prefix(name, ~prefix=BuiltinsAct.handle_prefix)
          || String.is_prefix(name, ~prefix=BuiltinsAct.obj_prefix) =>
      unsupported("an interpreter array or object, " ++ name)
    | None => Js.Unsafe.obj([|("$c", jstr(name))|])
    }
  | Ap(Forward, {term: Constructor(name, _), _}, arg) =>
    Js.Unsafe.obj([|("$c", jstr(name)), ("$v", to_js(arg))|])
  /* (^ticket(769)) in a mixed call, anything else is carried opaque */
  | _ when opaque_on^ => opaque(v)
  | _ =>
    let s = Exp.show(v);
    unsupported(
      "a value hazel-jit does not carry into JS: "
      ++ (
        String.length(s) > 80 ? String.sub(s, ~pos=0, ~len=80) ++ "..." : s
      ),
    );
  }
and tuple = (vs: list(Exp.t)): Js.Unsafe.any => {
  let parts =
    List.map(vs, ~f=(v: Exp.t) =>
      switch (Exp.match_tup_label(v), Exp.term_of(v)) {
      | (Some((l, v)), _) => (Some(l), to_js(v))
      /* (^ticket(761)) an explicitly unlabeled entry, (_=v), is the entry itself (HazelJit.is_nonlabel) */
      | (None, TupLabel(l, v)) when HazelJit.is_nonlabel(l) => (
          None,
          to_js(v),
        )
      | (None, _) => (None, to_js(v))
      }
    );
  /* (^ticket(847), idea A) every entry labeled: a plain object, its keys in order, as compiled code holds a record */
  if (!List.is_empty(parts)
      && List.for_all(parts, ~f=((l, _)) => Option.is_some(l))) {
    let o = Js.Unsafe.obj([||]);
    List.iter(parts, ~f=((l, js)) =>
      switch (l) {
      | Some(l) => Js.Unsafe.set(o, Js.string(HazelJit.label_key(l)), js)
      | None => ()
      }
    );
    inject(o);
  } else {
    let arr = Js.array(Array.of_list(List.map(parts, ~f=snd)));
    List.iter(parts, ~f=((l, js)) =>
      switch (l) {
      | Some(l) => Js.Unsafe.set(arr, Js.string(HazelJit.label_key(l)), js)
      | None => ()
      }
    );
    /* (^ticket(851)) the labels by index under the runtime's symbol, as $R.tup keeps them, so a pattern by position in
       compiled code can tell a labeled entry */
    if (List.exists(parts, ~f=((l, _)) => Option.is_some(l))) {
      Js.Unsafe.set(
        arr,
        Js.Unsafe.js_expr("Symbol.for(\"hazel-jit.labels\")"),
        Js.array(
          Array.of_list(
            List.map(parts, ~f=((l, _)) =>
              switch (l) {
              | Some(l) => inject(Js.string(HazelJit.label_key(l)))
              | None => inject(Js.null)
              }
            ),
          ),
        ),
      );
    };
    inject(arr);
  };
};

/* ---- back from JS */

type types = {
  ctors: Stdlib.Hashtbl.t(string, option(Typ.t)),
  aliases: Stdlib.Hashtbl.t(string, Typ.t),
  funs: Stdlib.Hashtbl.t(int, (Exp.t, list(string))),
};

let types_of = (c: HazelJit.compiled): types => {
  ctors: c.ctors,
  aliases: c.aliases,
  funs: c.funs,
};

/* A type seen through parens, aliases (a few deep) and rec; None when it says nothing about a value's shape */
let rec shape = (ts: types, depth: int, t: Typ.t): option(Typ.t) =>
  switch (t.term) {
  | Parens(t)
  | Rec(_, t) => shape(ts, depth, t)
  | Var(x) when depth < 8 =>
    switch (Stdlib.Hashtbl.find_opt(ts.aliases, TyVar.written(x))) {
    | Some(t) => shape(ts, depth + 1, t)
    | None => None
    }
  | Var(_)
  | Unknown(_) => None
  | _ => Some(t)
  };

/* (2026-11-07) a whole number that fits an int (31 bits under js_of_ocaml) directly; only a bigger one by its digits,
   through Printf and Bigint.of_string, which cost every number about 2 us */
let whole = (f: float): Bigint.t =>
  Float.(abs(f) < 1073741824.0)
    ? Bigint.of_int(int_of_float(f))
    : Bigint.of_string(Printf.sprintf("%.0f", f));

/* ~seen: the functions being carried back, outermost first: one met again inside itself is a recursive function (or
   one that captures itself through another), which a Hazel closure cannot hold as a plain value */
let rec of_js =
        (~seen=[], ts: types, ty: option(Typ.t), v: Js.Unsafe.any): Exp.t =>
  /* (^ticket(769)) an opaque value: the very term that went in */
  if ((opaque_count() > 0 || holes_back^) && is_opaque(v)) {
    let k = opaque_key(v);
    k < 0
      ? Stdlib.Hashtbl.find(HazelJit.hole_terms, k)
      : Stdlib.Hashtbl.find(opaque_terms, k);
  } else {
    let ty = Option.bind(ty, ~f=shape(ts, 0));
    switch (typeof(v)) {
    | "number" =>
      let f = Js.float_of_number(Js.Unsafe.coerce(v));
      switch (Option.map(ty, ~f=(t: Typ.t) => t.term)) {
      | Some(Atom(Float)) => G.Exp.float(f)
      | Some(Atom(SInt)) => G.Exp.sint(int_of_float(f))
      | Some(Atom(Nat)) => G.Exp.nat(whole(f))
      | Some(Atom(Int)) => G.Exp.big_int(whole(f))
      /* no type to go by (shape gives None for a type variable or an unknown type), or one shape does not see
         through: a whole number is an Int, any other a Float */
      | None
      | Some(
          Unknown(_) | Var(_) | Parens(_) | Rec(_) | Poly(_) | Projector(_) |
          ProdProjection(_) |
          ProdExtension(_),
        ) =>
        Float.is_integer(f) ? G.Exp.big_int(whole(f)) : G.Exp.float(f)
      /* a type no number has: the compiled code went wrong, and the call is the interpreter's */
      | Some(
          Atom(Bool | String) | DrvQuoteTy(_) | List(_) | Named(_) | Arrow(_) |
          Sum(_) |
          Prod(_) |
          ExplicitNonlabel |
          Label(_) |
          TupLabel(_) |
          ProofOf(_) |
          Sig(_),
        ) =>
        unsupported("a JS number where the type is not a number's")
      };
    /* (^ticket(757)) an Int or a Nat past a safe integer */
    | "bigint" =>
      let n =
        Bigint.of_string(
          Js.to_string(
            Js.Unsafe.fun_call(Js.Unsafe.js_expr("String"), [|v|]),
          ),
        );
      switch (Option.map(ty, ~f=(t: Typ.t) => t.term)) {
      | Some(Atom(Nat)) => G.Exp.nat(n)
      | None
      | Some(
          Atom(Int) | Unknown(_) | Var(_) | Parens(_) | Rec(_) | Poly(_) |
          Projector(_) |
          ProdProjection(_) |
          ProdExtension(_),
        ) =>
        G.Exp.big_int(n)
      /* a BigInt is only ever an Int or a Nat past a safe integer */
      | Some(
          Atom(Float | SInt | Bool | String) | DrvQuoteTy(_) | List(_) |
          Named(_) |
          Arrow(_) |
          Sum(_) |
          Prod(_) |
          ExplicitNonlabel |
          Label(_) |
          TupLabel(_) |
          ProofOf(_) |
          Sig(_),
        ) =>
        unsupported("a JS BigInt where the type is not an Int's or a Nat's")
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
        /* (a recursive function captures itself before it is made: its own capture is still undefined, so it is the
           function itself, bound again by a FixF around its term, as the interpreter's recursive functions are) */
        let unmade = i =>
          String.equal(typeof(Js.Unsafe.get(caps, i)), "undefined");
        let selves =
          is_null(caps) ? [] : List.filteri(names, ~f=(i, _) => unmade(i));
        let values =
          is_null(caps)
            ? []
            : List.filter_mapi(names, ~f=(i, x) =>
                unmade(i)
                  ? None
                  : Some((
                      x,
                      of_js(
                        ~seen=[v, ...seen],
                        ts,
                        None,
                        Js.Unsafe.get(caps, i),
                      ),
                    ))
              );
        let env = Environment.of_bindings(values);
        switch (selves) {
        | [] => G.Exp.closure(env, term)
        | [self] =>
          G.Exp.closure(env, G.Exp.fix_f(G.Pat.var(self), term, None))
        | _ =>
          unsupported(
            "functions that call each other, captured before they were made",
          )
        };
      };
    | "function" =>
      unsupported(
        "a function in the answer that hazel-jit did not make (a builtin, say)",
      )
    | "object" when is_null(v) => G.Exp.list_lit([])
    | "object" when is_array(v) => of_tuple(~seen, ts, ty, v)
    | "object" when is_record(ty, v) => of_record(~seen, ts, ty, v)
    | "object" when has(v, "$c") =>
      let name = Js.to_string(Js.Unsafe.coerce(get(v, "$c")));
      /* (ticket 768: the astrology rules' answer in mixed mode, CI run 44339771193) a constructor met in compiled code
         under annotations that are not fast_equal has none in the table, and came back bare, so the interpreter kept the
         declared result's cast around it as an ascription: Sun : Body, where its own value is Sun with Body's sum as its
         annotation. With none in the table, the sum it is expected at gives it, as the interpreter's value carries it:
         the sum itself, or for one with an argument, an arrow from the argument's type to the sum. */
      let t =
        switch (Option.join(Stdlib.Hashtbl.find_opt(ts.ctors, name))) {
        | Some(t) => Some(t)
        | None =>
          switch (ty) {
          | Some({term: Sum(vs), _} as sum) =>
            switch (
              List.find(vs, ~f=(v: ConstructorMap.variant(Typ.t)) =>
                switch (v) {
                | ConstructorMap.Variant(c, _, _) => String.equal(c, name)
                | ConstructorMap.BadEntry(_) => false
                }
              )
            ) {
            | Some(ConstructorMap.Variant(_, _, None)) => Some(sum)
            | Some(ConstructorMap.Variant(_, _, Some(arg))) =>
              Some(Typ.fresh(Arrow(arg, sum)))
            | _ => None
            }
          | _ => None
          }
        };
      let ann = Option.map(t, ~f=t => Some(t));
      if (has(v, "$v")) {
        let arg_ty =
          switch (Option.bind(t, ~f=shape(ts, 0))) {
          | Some({term: Arrow(a, _), _}) => Some(a)
          | _ => None
          };
        G.Exp.ap(
          Forward,
          G.Exp.constructor(name, ann),
          of_js(~seen, ts, arg_ty, get(v, "$v")),
        );
      } else {
        G.Exp.constructor(name, ann);
      };
    | "object" when has(v, "$h") =>
      let elt =
        switch (Option.map(ty, ~f=(t: Typ.t) => t.term)) {
        | Some(List(t)) => Some(t)
        | _ => None
        };
      G.Exp.list_lit(
        List.map(elements(v), ~f=x => of_js(~seen, ts, elt, x)),
      );
    | t => unsupported("a JS " ++ t ++ " in the answer")
    };
  }
/* (^ticket(847), idea A) a plain object as a record: when the expected type is a product with every entry labeled; with
   no type, when it is not a list's node ($h) nor a constructor ($c), keys no record has (decision 2) */
and is_record = (ty: option(Typ.t), v: Js.Unsafe.any): bool =>
  switch (Option.map(ty, ~f=(t: Typ.t) => t.term)) {
  | Some(Prod([_, ..._] as tys)) =>
    List.for_all(tys, ~f=t => Option.is_some(Typ.match_tup_label(t)))
  /* (Cyrus's review of #2859, bug 3: a typed array, a cell or an opaque value, an action's, was read as a record, and an
     array a compiled function gave back came back as a labeled tuple) not records, as Runtime.isrec has it: so of_js
     reports them unsupported, and the call is the interpreter's */
  | Some(Prod([]) | List(_) | Sum(_) | Named(_)) => false
  | _ =>
    Js.to_bool(
      Js.Unsafe.fun_call(
        Js.Unsafe.pure_js_expr(
          {|(t => !Array.isArray(t) && !("$h" in t) && !("$c" in t) && !("$opaque" in t) && !ArrayBuffer.isView(t) && !("$cell" in t))|},
        ),
        [|v|],
      ),
    )
  }
and of_record =
    (~seen, ts: types, ty: option(Typ.t), v: Js.Unsafe.any): Exp.t => {
  let keys =
    Js.to_array(
      Js.Unsafe.meth_call(
        Js.Unsafe.get(Js.Unsafe.global, "Object"),
        "keys",
        [|v|],
      ),
    )
    |> Array.to_list
    |> List.map(~f=k => Js.to_string(k));
  let typed: list((string, Typ.t)) =
    switch (Option.map(ty, ~f=(t: Typ.t) => t.term)) {
    | Some(Prod(tys)) =>
      List.filter_map(tys, ~f=(t: Typ.t) => Typ.match_tup_label(t))
    | _ => []
    };
  G.Exp.tuple(
    List.map(
      keys,
      ~f=k => {
        let l = HazelJit.label_of_key(k);
        let t = List.Assoc.find(typed, ~equal=String.equal, l);
        G.Exp.tup_label(G.Exp.label(l), of_js(~seen, ts, t, get(v, k)));
      },
    ),
  );
}
/* A JS array as a tuple: by the expected product type, its labels and each component's type; with none, the labels the
   array carries (a property holding the very value at an index is that index's label) */
and of_tuple = (~seen, ts: types, ty: option(Typ.t), v: Js.Unsafe.any): Exp.t => {
  let n =
    int_of_float(Js.float_of_number(Js.Unsafe.coerce(get(v, "length"))));
  let at = i => Js.Unsafe.get(v, i);
  let fields: list((option(string), option(Typ.t))) =
    switch (Option.map(ty, ~f=(t: Typ.t) => t.term)) {
    | Some(Prod(tys)) when List.length(tys) == n =>
      List.map(tys, ~f=(t: Typ.t) =>
        switch (Typ.match_tup_label(t)) {
        | Some((l, t)) => (Some(l), Some(t))
        | None => (None, Some(t))
        }
      )
    | _ =>
      let keys =
        Js.to_array(
          Js.Unsafe.meth_call(
            Js.Unsafe.get(Js.Unsafe.global, "Object"),
            "keys",
            [|v|],
          ),
        )
        |> Array.to_list
        |> List.map(~f=k => Js.to_string(k))
        /* (2026-11-07) a label is a key that is not an index; int_of_string_opt said so by raising and catching an
           exception for every label, about 4 us each under js_of_ocaml */
        |> List.filter(~f=k =>
             String.is_empty(k) || !String.for_all(k, ~f=Char.is_digit)
           );
      let used = ref([]);
      /* in index order, since each match uses its key up (Core's List.init
         calls f from the last index down) */
      List.map(List.range(0, n), ~f=i =>
        switch (
          List.find(keys, ~f=k =>
            !List.mem(used^, k, ~equal=String.equal)
            && Js.Unsafe.equals(get(v, k), at(i))
          )
        ) {
        | Some(k) =>
          used := [k, ...used^];
          (Some(HazelJit.label_of_key(k)), None);
        | None => (None, None)
        }
      );
    };
  let comps =
    List.mapi(
      fields,
      ~f=(i, (l, t)) => {
        let e = of_js(~seen, ts, t, at(i));
        switch (l) {
        | Some(l) => G.Exp.tup_label(G.Exp.label(l), e)
        | None => e
        };
      },
    );
  G.Exp.tuple(comps);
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
  if (a === b) return null;
  if (a === null || b === null || typeof a !== "object" || typeof b !== "object") return {n: b};
  if (Array.isArray(a)) {
    if (!Array.isArray(b) || a.length !== b.length) return {n: b};
    var ch = [];
    for (var i = 0; i < a.length; i++) { var d = diff(a[i], b[i]); if (d !== null) ch.push([i, d]); }
    return ch.length ? {t: ch} : null;
  }
  if (Array.isArray(b)) return {n: b};
  var rec = function (t) { return !("$h" in t) && !("$c" in t); };
  // (^ticket(847)) a record: field by field, by index in its keys' order (the tuple's entries' order), as a tuple
  if (rec(a) || rec(b)) {
    if (!(rec(a) && rec(b))) return {n: b};
    var ka = Object.keys(a), kb = Object.keys(b);
    if (ka.length !== kb.length) return {n: b};
    var chr = [];
    for (var j = 0; j < ka.length; j++) { if (ka[j] !== kb[j]) return {n: b}; var dr = diff(a[ka[j]], b[kb[j]]); if (dr !== null) chr.push([j, dr]); }
    return chr.length ? {t: chr} : null;
  }
  if (Object.hasOwn(a, "$c")) {
    if (!Object.hasOwn(b, "$c") || a.$c !== b.$c || Object.hasOwn(a, "$v") !== Object.hasOwn(b, "$v")) return {n: b};
    if (!Object.hasOwn(a, "$v")) return null;
    var dc = diff(a.$v, b.$v);
    return dc === null ? null : {c: dc};
  }
  /* (^ticket(909)) a list's node is a cell or a segment of an array, {$h, $n, $a, $i}, walked alike: a segment's tail is
     the segment from $i + 1, and the same array from the same index is the same list */
  var isList = function (x) { return Object.hasOwn(x, "$h"); };
  var H = function (x) { return x.$h; };
  var T = function (x) { return x.$a === undefined ? x.$n : (x.$i + 1 < x.$a.length ? {$h: x.$a[x.$i + 1], $n: undefined, $a: x.$a, $i: x.$i + 1} : null); };
  var same = function (x, y) { return x === y || (x !== null && y !== null && x.$a !== undefined && x.$a === y.$a && x.$i === y.$i); };
  if (isList(a)) {
    if (!isList(b)) return {n: b};
    var ops = [], keep = 0;
    for (;;) {
      if (same(a, b)) break;
      if (a === null) { if (keep) ops.push({k: keep}); keep = 0; ops.push({a: b}); break; }
      if (b === null) { if (keep) ops.push({k: keep}); keep = 0; ops.push({cut: 1}); break; }
      if (same(T(b), a)) { if (keep) ops.push({k: keep}); keep = 0; ops.push({i: H(b)}); b = T(b); continue; }
      if (same(T(a), b)) { if (keep) ops.push({k: keep}); keep = 0; ops.push({x: 1}); a = T(a); continue; }
      var de = diff(H(a), H(b));
      if (de === null) keep++;
      else { if (keep) ops.push({k: keep}); keep = 0; ops.push({e: de}); }
      a = T(a); b = T(b);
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
  List.init(n, ~f=i => Js.Unsafe.get(v, i));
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
      | Ap(Forward, {term: Constructor(name, _), _} as c, arg)
          when has(d, "c") =>
        let arg_ty =
          switch (
            Option.bind(
              Option.join(Stdlib.Hashtbl.find_opt(ts.ctors, name)),
              ~f=shape(ts, 0),
            )
          ) {
          | Some({term: Arrow(a, _), _}) => Some(a)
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
            List.map(tys, ~f=(t: Typ.t) =>
              switch (Typ.match_tup_label(t)) {
              | Some((_, t)) => Some(t)
              | None => Some(t)
              }
            )
          | _ => List.map(items, ~f=_ => None)
          };
        G.Exp.tuple(
          List.mapi(List.zip_exn(items, tys), ~f=(i, (e: Exp.t, t)) =>
            switch (List.Assoc.find(changes, ~equal=Int.equal, i)) {
            | None => e
            | Some(di) =>
              switch (Exp.term_of(e)) {
              | TupLabel(l, inner) =>
                G.Exp.tup_label(l, patch(ts, t, inner, di))
              | _ => patch(ts, t, e, di)
              }
            }
          ),
        );
      | ListLit(xs) when has(d, "l") =>
        let elt =
          switch (Option.map(ty, ~f=(t: Typ.t) => t.term)) {
          | Some(List(t)) => Some(t)
          | _ => None
          };
        /* (^ticket(909)) cells, a segment, or cells ending in a segment */
        let walk_js = (v, acc) =>
          List.fold_left(elements(v), ~init=acc, ~f=(acc, x) =>
            [of_js(ts, elt, x), ...acc]
          );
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
        G.Exp.list_lit(go(js_list(get(d, "l")), xs, []));
      | _ => unsupported("patch: the diff does not fit the value")
      };
    };
  };

/* ---- running compiled code */

/* The runtime ($R), made once */
let runtime: Lazy.t(Js.Unsafe.any) =
  lazy(Js.Unsafe.eval_string("(" ++ HazelJit.Runtime.source ++ ")"));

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
  fn: Js.Unsafe.any,
  /* the definition's module, compiled: its other members (update, ^ticket(715)) */
  members: Js.Unsafe.any,
  types,
  compile_ms: float,
};

let now = (): float =>
  Js.float_of_number(
    Js.Unsafe.meth_call(
      Js.Unsafe.get(Js.Unsafe.global, "performance"),
      "now",
      [||],
    ),
  );

let compile_view =
    (~env: Environment.t(Exp.t), def: Exp.t): result(view, string) => {
  let t0 = now();
  switch (HazelJit.compile_full(~env, def)) {
  | exception (HazelJit.Unsupported(why)) => Error(why)
  | c =>
    let t1 = now();
    switch (instantiate(c.src)) {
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
        ~nodes=nodes_of(def),
      );
      let fn = get(m, "view");
      if (!String.equal(typeof(fn), "function")) {
        Error("the definition has no view member");
      } else if (has(fn, "$missing")) {
        Error(
          "its view did not compile: "
          ++ Js.to_string(Js.Unsafe.coerce(get(fn, "$missing"))),
        );
      } else {
        Ok({
          fn,
          members: m,
          types: types_of(c),
          compile_ms: t2 -. t0,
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
    switch (Js.Unsafe.fun_call(v.fn, [|m|])) {
    | js => Ok(js)
    | exception (HazelJit.Unsupported(why)) => Error(Call(why))
    | exception exn => Error(Call(message(exn)))
    }
  };
let call_view = (v: view, model: Exp.t): result(Js.Unsafe.any, string) =>
  switch (call_view_why(v, model)) {
  | Ok(js) => Ok(js)
  | Error(Model(why) | Call(why)) => Error(why)
  };
let answer_of = (v: view, js: Js.Unsafe.any): result(Exp.t, string) =>
  switch (of_js(v.types, None, js)) {
  | e => Ok(e)
  | exception (HazelJit.Unsupported(why)) => Error(why)
  | exception exn => Error(message(exn))
  };

/* (^ticket(715), ^report(45)'s next step 2) The definition's update, compiled, on a model and an action: when it answers
   Pure(new model), the new model carried back as a diff against the model it was given (patch: every part it did not
   change is that model's own, the same Hazel value), read by the definition's Model type when it names one. Any other
   command, or a diff that does not fit, is Error: the caller runs the update on the interpreter, as before. */
let call_update =
    (v: view, model: Exp.t, action: Exp.t): result(Exp.t, string) => {
  let update = get(v.members, "update");
  if (!String.equal(typeof(update), "function")) {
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
        if (String.equal(typeof(cmd), "object")
            && !is_null(cmd)
            && has(cmd, "$c")
            && String.equal(
                 Js.to_string(Js.Unsafe.coerce(get(cmd, "$c"))),
                 "Pure",
               )
            && has(cmd, "$v")) {
          let ty =
            Option.map(
              Stdlib.Hashtbl.find_opt(v.types.aliases, "Model"),
              ~f=(t: Typ.t) =>
              t
            );
          patch(v.types, ty, model, diff(before, get(cmd, "$v")));
        } else {
          unsupported("an update command other than Pure");
        };
      }
    ) {
    | m => Ok(m)
    | exception (HazelJit.Unsupported(why)) => Error(why)
    | exception exn => Error(message(exn))
    };
  };
};

/* The view of a model: the model into JS, the view called, its answer back */
let run_view = (v: view, model: Exp.t): result(Exp.t, string) =>
  switch (of_js(v.types, None, Js.Unsafe.fun_call(v.fn, [|to_js(model)|]))) {
  | e => Ok(e)
  | exception (HazelJit.Unsupported(why)) => Error(why)
  | exception exn => Error(message(exn))
  };
