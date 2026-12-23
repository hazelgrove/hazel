open Language;
open Model;

type def = { name: string, params: list(string), body: Model.t };
let rec free = (t: Model.t) => switch (t) {
  | Var(x) => [x]
  | Rec(x, t) => List.filter(free(t), ~f=y => !String.equal(x, y))
  | Abs(xs, t) | Poly(xs, t) => List.filter(free(t), ~f=y => !List.mem(xs, y, ~equal=String.equal))
  | _ => let r = ref([]); ignore(map(t => { r := free(t) @ r^; t }, t)); r^
};
/* [name] as a closed type: the definitions it uses written into it */
let rec close = (defs, scope, name) =>
  if (List.mem(scope, name, ~equal=String.equal)) { Var(name) }
  else {
    let d = List.find_exn(defs, ~f=d => String.equal(d.name, name));
    let scope = [name, ...scope];
    let rec go = (t: Model.t) => switch (t) {
      | Var(x) when List.exists(defs, ~f=d => String.equal(d.name, x)) => close(defs, scope, x)
      | _ => map(go, t)
    };
    let body = go(d.body);
    let ty: Model.t = List.is_empty(d.params) ? body : Abs(d.params, body);
    /* as statics does: a definition that does not come back to itself is no `rec` */
    List.mem(free(ty), name, ~equal=String.equal) ? Rec(name, ty) : ty;
  };
/* aliases, each naming the ones before it: only if none is used before it is defined */
let alias_ctx = defs => {
  let names = List.map(defs, ~f=d => d.name);
  let ok = List.for_alli(defs, ~f=(i, d) => List.for_all(free(d.body), ~f=x =>
    !List.mem(names, x, ~equal=String.equal) || List.mem(List.take(names, i + 1), x, ~equal=String.equal)));
  !ok ? None : Some(List.fold(defs, ~init=Ctx.empty, ~f=(ctx, d) => {
    let body: Model.t = List.is_empty(d.params) ? d.body : Abs(d.params, d.body);
    let recursive = List.mem(free(d.body), d.name, ~equal=String.equal);
    let ty = Bridge.to_typ(recursive ? Rec(d.name, body) : body);
    Ctx.extend_alias(ctx, Bridge.v(d.name), TPat.rep_id(Bridge.binder(d.name)),
      ~typ_kind=TypKind.of_param_count(List.length(d.params)), ty);
  }));
};

let counts: Hashtbl.t(string, int) = Hashtbl.create((module String));
let shown: Hashtbl.t(string, int) = Hashtbl.create((module String));
let max_show = ref(4);
let quiet_labels = ref(false);
let count = c => Hashtbl.incr(counts, c);
let report = (c, defs, a, b, extra) => {
  count(c);
  let has = x => String.is_substring(c, ~substring=x);
  if (has("OPEN") || quiet_labels^ && (has("MISSED") || has("too much") || has("missed") || has("NORMALIZED") || has("DEPENDS"))) { Hashtbl.set(shown, ~key=c, ~data=100) };
  Hashtbl.incr(shown, c);
  if (Hashtbl.find_exn(shown, c) <= max_show^) {
    Printf.printf("%s\n", c);
    List.iter(defs, ~f=d => Printf.printf("    %s(%s) = %s\n", d.name, String.concat(~sep=",", d.params), show(d.body)));
    Printf.printf("    %s  ~  %s   %s\n%!", show(a), show(b), extra);
  };
};
let vs = fun | Yes => "yes" | No => "no" | Open => "open";
let slow = ref(50.);
exception Out_of_time;
let start = Time_float.now();
let tick = () => if (Float.(Time_float.Span.to_sec(Time_float.diff(Time_float.now(), start)) > 52.)) { raise(Out_of_time) };

let trace = Option.is_some(Sys.getenv("TRACE"));
let step = (what, defs, a, b) => if (trace) { Printf.eprintf("%s | %s | %s ~ %s\n%!", what, String.concat(~sep="; ", List.map(defs, ~f=d => d.name ++ "(" ++ String.concat(~sep=",", d.params) ++ ")=" ++ show(d.body))), show(a), show(b)) };
let check = (~tag="", ~ctx, ~defs, a: Model.t, b: Model.t) => {
  /* closed for the reference; for the code as they are in ctx */
  let env = List.map(defs, ~f=d => (d.name, close(defs, [], d.name)));
  let closed = t => subst(env, t);
  let (ca, cb) = (closed(a), closed(b));
  let (ta, tb) = switch (ctx) { | Some(_) => (Bridge.to_typ(a), Bridge.to_typ(b)) | None => (Bridge.to_typ(ca), Bridge.to_typ(cb)) };
  let ctx = Option.value(ctx, ~default=Ctx.empty);
  let report = (c, extra) => report(tag ++ c, defs, a, b, extra);
  count(tag ++ "pairs"); tick();
  step(tag ++ "ref", defs, a, b);
  switch (consistent(ca, cb)) {
  | exception Loop => count(tag ++ "loops")
  | ref_c =>
    step(tag ++ "meet", defs, a, b);
    let t0 = Core.Time_float.now();
    let m = Typ.meet(ctx, ta, tb);
    let m' = Typ.meet(ctx, tb, ta);
    let dt = Time_float.Span.to_ms(Time_float.diff(Time_float.now(), t0));
    if (Float.(dt > slow^)) { slow := dt; Printf.printf("slowest %s%.0f ms: %s ~ %s with %s\n%!", tag, dt, show(a), show(b), String.concat(~sep="; ", List.map(defs, ~f=d => d.name ++ "=" ++ show(d.body)))); };
    step(tag ++ "after meet", defs, a, b);
    count(tag ++ "ref " ++ vs(ref_c) ++ " code " ++ (Option.is_some(m) ? "some" : "none"));
    switch (ref_c, m) {
    | (No, Some(_)) => report("UNSOUND meet", "")
    | (Yes, None) => report("MISSED meet", "")
    | (Open, Some(m)) => report("OPEN-SOME", show(Bridge.of_typ(m)))
    | _ => ()
    };
    if (!Bool.equal(Option.is_some(m), Option.is_some(m'))) { report("ASYMMETRIC", ""); };
    Option.iter(m, ~f=m => {
      let cm = closed(Bridge.of_typ(m));
      switch (is_meet(cm, ca, cb)) {
      | exception Loop => count(tag ++ "meet with loops")
      | exception Ill_kinded => report("ILL-KINDED MEET", show(Bridge.of_typ(m)))
      | No => report("WRONG MEET", show(Bridge.of_typ(m)))
      | Yes => ()
      | Open => count(tag ++ "meet open")
      };
      Option.iter(m', ~f=m' => {
        let cm' = closed(Bridge.of_typ(m'));
        switch (equal(cm, cm')) {
        | No => report("MEET NOT SYMMETRIC", show(cm) ++ " / " ++ show(cm'))
        | exception _ => ()
        | _ => ()
        }});
    });
    List.iter([("", a, ca, ta, cb, tb), ("(flipped)", b, cb, tb, ca, ta)], ~f=((f, _, ca, ta, cb, tb)) => {
      let p = Typ.is_more_precise(ctx, ta, tb);
      let r = precise(ca, cb);
      count(tag ++ "ref precise " ++ vs(r) ++ " code " ++ Bool.to_string(p));
      switch (r, p) {
      | (No, true) => report("UNSOUND precise" ++ f, "")
      | (Yes, false) => report("MISSED precise" ++ f, Option.is_none(m) ? "(no meet)" : "")
      | (Open, true) => report("OPEN precise", "")
      | _ => ()
      };
    });
    step(tag ++ "eq", defs, a, b);
    let e = Typ.equal_up_to_aliases(ctx, ta, tb);
    let r = equal(ca, cb);
    count(tag ++ "ref equal " ++ vs(r) ++ " code equal_up_to_aliases " ++ Bool.to_string(e));
    step(tag ++ "normalize", defs, a, b);
    let n = Typ.fast_equal(Typ.normalize(ctx, ta), Typ.normalize(ctx, tb));
    if (e && !n) { report("EQUAL BUT NOT NORMALIZED EQUAL", "") };
    if (!e && n) { report("equal_up_to_aliases missed", "") };
    if (e && Poly.equal(r, No)) { report("UNSOUND equal", ""); };
  };
};

let check_usage = (~defs) => List.iter(defs, ~f=d => {
  let env = List.map(defs, ~f=d => (d.name, close(defs, [], d.name)));
  let f = List.Assoc.find_exn(env, d.name, ~equal=String.equal);
  let u = Typ.usage(Ctx.empty, Bridge.to_typ(f));
  List.iteri(d.params, ~f=(i, _) => {
    let at = t => App(f, List.mapi(d.params, ~f=(j, _) => i == j ? t : Model.Rigid(j)));
    let matters = Option.value(List.nth(u.params, i), ~default=u.rest);
    switch (equal(at(Base("Int")), at(Base("Bool")))) {
    | exception Loop => count("usage: loops")
    | r =>
      count("usage: ref same " ++ vs(r) ++ ", code matters " ++ Bool.to_string(matters));
      switch (r, matters) {
      | (No, false) => report("USAGE UNSOUND", defs, Var(d.name), Hole, Int.to_string(i))
      | (Open, true) when (switch (equal(~limit=6000, at(Base("Int")), at(Base("Bool")))) { | exception Loop => false | r => Poly.equal(r, No) }) => count("usage: open, code matters true: the longer search finds the difference")
      | (Open, true) => report("USAGE open but matters", defs, Var(d.name), Hole, Int.to_string(i))
      | (Yes, true) => report("USAGE too much", defs, Var(d.name), Hole, Int.to_string(i))
      | _ => ()
      };
    };
  });
});

/* All types of a size over these leaves, unary and binary formers */
let grow = (~leaves, ~unary, ~binary, n) => {
  let t = Array.create(~len=n + 1, []);
  t[1] = leaves;
  for (s in 2 to n) {
    let u = List.concat_map(unary, ~f=f => List.map(t[s - 1], ~f));
    let b = List.concat_map(List.range(1, s - 1), ~f=i =>
      List.concat_map(binary, ~f=f => List.concat_map(t[i], ~f=x => List.map(t[s - 1 - i], ~f=y => f(x, y)))));
    t[s] = u @ b;
  };
  List.concat(Array.to_list(t));
};
let app = (f, x) => App(Var(f), [x]);
let body = p => Sum([("N", None), ("C", Some(p))], false);

/* the same question asked in other words: names, order and aliases */
let rec rename = (m, t: Model.t): Model.t => {
  let r = x => List.Assoc.find(m, x, ~equal=String.equal) |> Option.value(~default=x);
  switch (t) {
  | Var(x) => Var(r(x))
  | Poly(xs, t) => Poly(List.map(xs, ~f=r), rename(m, t))
  | Abs(xs, t) => Abs(List.map(xs, ~f=r), rename(m, t))
  | Rec(x, t) => Rec(r(x), rename(m, t))
  | _ => map(rename(m), t)
  };
};
let answers = (ctx, a, b) => {
  let (a, b) = (Bridge.to_typ(a), Bridge.to_typ(b));
  (Typ.is_consistent(ctx, a, b), Typ.is_more_precise(ctx, a, b), Typ.is_more_precise(ctx, b, a));
};
let says = ((c, p, q)) => String.concat(~sep=",", List.map([c, p, q], ~f=Bool.to_string));
let variants = (~defs, ~alias, a, b) => {
  step("variants", defs, a, b);
  let ask = (defs, a, b) => {
    let env = List.map(defs, ~f=d => (d.name, close(defs, [], d.name)));
    answers(Ctx.empty, subst(env, a), subst(env, b));
  };
  let base = ask(defs, a, b);
  let same = (what, other) => { count("variant " ++ what);
    if (!Poly.equal(base, other)) { report("DEPENDS ON " ++ what, defs, a, b, says(base) ++ " / " ++ says(other)) }};
  let ren = m => { let m = m; (List.map(defs, ~f=d => {name: rename(m, Var(d.name)) |> (fun | Var(x) => x | _ => assert(false)), params: List.map(d.params, ~f=x => switch (rename(m, Var(x))) { | Var(x) => x | _ => x }), body: rename(m, d.body)}), rename(m, a), rename(m, b)) };
  let (d, a', b') = ren([("F", "G"), ("G", "F"), ("a", "b"), ("b", "a")]);
  same("NAMES", ask(d, a', b'));
  let (d, a', b') = ren([("F", "R"), ("G", "S"), ("a", "u"), ("b", "w"), ("H", "K")]);
  same("NAMES", ask(d, a', b'));
  /* all definitions of one name: each closed type has its own scope */
  Option.iter(alias, ~f=ctx => same("ALIASES", answers(ctx, a, b)));
  let (c, p, q) = ask(defs, b, a);
  same("ORDER OF THE TWO", (c, q, p));
  /* wrapped in Id and Fst */
  let wrap = (t: Model.t) => switch (t) { | Var("_") => t | _ => App(Abs(["z", "w"], Var("w")), [Hole, t]) };
  let rec all = (t: Model.t) => switch (t) { | App(f, ts) => App(f, List.map(ts, ~f=t => wrap(all(t)))) | _ => map(all, t) };
  same("WRITING", ask(List.map(defs, ~f=d => {...d, body: map(all, d.body)}), all(a), all(b)));
};

let near = (seed, n, size, mode) => {
  let labels = mode == 1;
  let funs = mode == 2;
  quiet_labels := labels;
  let st = Random.State.make([|seed|]);
  let int = Random.State.int(st);
  let pick = xs => List.nth_exn(xs, int(List.length(xs)));
  for (_ in 1 to n) {
    let k = funs ? 2 : 1 + int(2);
    let curried = funs && int(2) == 0;
    let call = (f, args) => switch (args) {
      | [x, y] when curried => App(App(Var(f), [x]), [y])
      | [x, y] when funs => switch (int(3)) { | 0 => App(App(Var(f), [Var("_"), y]), [x]) | 1 => App(App(Var(f), [x, Var("_")]), [y]) | _ => App(Var(f), args) }
      | _ => App(Var(f), args) };
    let names = labels ? ["F", "G"] : ["F", "G", "H"];
    let params = List.take(["a", "b"], k);
    let rec ty = (vars, s): Model.t =>
      if (s <= 1) {
        let vars = labels ? List.map(vars, ~f=v => switch (int(3), v) { | (0, _) => v | (n, Model.Var("a" | "b")) => Dot(v, n == 1 ? "x" : "y") | _ => v }) : vars;
        pick([Hole, Base("Int")] @ vars @ vars @ vars) }
      else {
        let sub = () => ty(vars, 1 + int(s - 1));
        switch (int(labels ? 11 : 9)) {
        | 0 | 1 | 2 | 3 => call(pick(names), List.init(k, ~f=_ => int(2) == 0 ? ty(vars, 1) : sub()))
        | 4 => List(sub())
        | 5 | 6 => Prod([sub(), sub()])
        | 7 => Poly(["p"], ty([Var("p"), ...vars], s - 1))
        | 8 => Sum([("L", None), ("R", Some(sub()))], int(2) == 0)
        | 9 => Record([("x", sub()), ("y", sub())])
        | _ => Dot(Record([("x", sub()), ("y", sub())]), "x")
        };
      };
    /* [t] with some of it unknown, and some calls of another function */
    let rec blur = (h, t: Model.t): Model.t =>
      if (int(h) == 0 && !Poly.equal(t, Model.Var("_"))) { Hole } else {
        switch (t) {
        | Var(x) when List.mem(names, x, ~equal=String.equal) => Var(pick(names))
        | Var("_") => t
        | App((Var(_) | App(Var(_), _)) as f, ts) => App(switch (f) { | App(g, us) => App(blur(1000000, g), List.map(us, ~f=blur(h))) | _ => blur(1000000, f) }, List.map(ts, ~f=blur(h)))
        | Abs(_) => t
        | _ => map(blur(h), t)
        } };
    let base = ty(List.map(params, ~f=x => Model.Var(x)), size);
    let defs = List.map(names, ~f=name => curried ? {name, params: ["a"], body: Model.Abs(["b"], body(blur(8, base)))} : {name, params, body: body(blur(8, base))});
    if (!curried) { check_usage(~defs) };
    let alias = alias_ctx(defs);
    for (_ in 1 to 3) {
      let args = List.init(k, ~f=_ => { let t = ty([], 2); labels ? Record([("x", t), ("y", ty([], 2))]) : t });
      let q = () => call(pick(names), List.map(args, ~f=blur(4)));
      let (a, b) = (q(), q());
      let one = t => switch (int(4)) { | 0 => body(blur(8, subst([("a", List.hd_exn(args)), ...(k == 2 ? [("b", List.last_exn(args))] : [])], base))) | _ => t };
      let (a, b) = (a, one(b));
      let guard = (what, f) => try(f()) { | Out_of_time => raise(Out_of_time) | e => report(what ++ "EXCEPTION", defs, a, b, String.prefix(Exn.to_string(e), 80)) };
      guard("", () => check(~ctx=None, ~defs, a, b));
      Option.iter(alias, ~f=_ => guard("[alias] ", () => check(~tag="[alias] ", ~ctx=alias, ~defs, a, b)));
      guard("[variants] ", () => variants(~defs, ~alias, a, b));
    };
  };
};

let enumerate = (size, stride, offset) => {
  let payloads = v => grow(
    ~leaves=[Hole, Base("Int"), Var(v)],
    ~unary=[app("F"), app("G"), x => List(x)],
    ~binary=[(x, y) => Prod([x, y])], size);
  let (ps, qs) = (payloads("a"), payloads("a"));
  Printf.printf("%d payloads\n%!", List.length(ps));
  let args = [Base("Int"), Base("Bool"), Hole];
  let ts = List.concat_map(args, ~f=x => [app("F", x), app("G", x)]);
  List.iteri(ps, ~f=(i, p) => List.iteri(qs, ~f=(j, q) => if ((i * 7919 + j) % stride == offset) {
    let defs = [{name: "F", params: ["a"], body: body(p)}, {name: "G", params: ["a"], body: body(q)}];
    check_usage(~defs);
    let alias = alias_ctx(defs);
    List.iteri(ts, ~f=(k, a) => List.iteri(ts, ~f=(l, b) => if (k <= l) {
      check(~ctx=None, ~defs, a, b);
      Option.iter(alias, ~f=_ => check(~tag="[alias] ", ~ctx=alias, ~defs, a, b));
    }));
  }));
};

let random = (seed, n, size, rich) => {
  let st = Random.State.make([|seed|]);
  let pick = xs => List.nth_exn(xs, Random.State.int(st, List.length(xs)));
  for (_ in 1 to n) {
    let arity = List.map(["F", "G"], ~f=f => (f, 1 + Random.State.int(st, 2)));
    let rec ty = (vars, s): Model.t =>
      if (s <= 1) { pick([Hole, Base("Int"), Base("Bool")] @ vars @ vars) }
      else {
        let sub = () => ty(vars, 1 + Random.State.int(st, s - 1));
        switch (Random.State.int(st, rich ? 13 : 8)) {
        | 0 | 1 | 2 | 3 | 4 =>
          let (f, k) = pick(arity);
          App(Var(f), List.init(k, ~f=_ => sub()));
        | 5 => List(sub())
        | 6 => Prod([sub(), sub()])
        | 7 => Arrow(sub(), sub())
        | 8 => let x = pick(["p", "q", "a", "F"]);
          /* a bound name may hide a parameter, and never a function that is called below it */
          let x = String.equal(x, "F") ? "a" : x;
          Poly([x], ty([Var(x), ...List.filter(vars, ~f=v => !Poly.equal(v, Model.Var(x)))], s - 1))
        | 9 => Sum([("L", None), ("R", Some(sub()))], Random.State.bool(st))
        | 10 => Poly(["p", "q"], ty([Var("p"), Var("q"), ...vars], s - 1))
        | 11 => App(Abs(["z", "w"], ty([Var("z"), Var("w"), ...vars], s - 1)), [sub(), sub()])
        | _ => let r = ty([Var("X"), ...vars], s - 1); Rec("X", Sum([("L", None), ("R", Some(r))], false))
        };
      };
    let defs = List.map(arity, ~f=((name, k)) => {
      let params = List.take(["a", "b"], k);
      {name, params, body: body(ty(List.map(params, ~f=x => Model.Var(x)), size))};
    });
    check_usage(~defs);
    let alias = alias_ctx(defs);
    for (_ in 1 to 4) {
      let (a, b) = (ty([], 3), ty([], 3));
      let (a, b) = switch (Random.State.int(st, 3)) {
        | 0 => (a, b)
        | 1 => (App(Var("F"), List.init(List.Assoc.find_exn(arity, "F", ~equal=String.equal), ~f=_ => ty([], 2))),
                App(Var("G"), List.init(List.Assoc.find_exn(arity, "G", ~equal=String.equal), ~f=_ => ty([], 2))))
        | _ => (App(Var("F"), List.init(List.Assoc.find_exn(arity, "F", ~equal=String.equal), ~f=_ => ty([], 2))),
                App(Var("F"), List.init(List.Assoc.find_exn(arity, "F", ~equal=String.equal), ~f=_ => ty([], 2))))
      };
      check(~ctx=None, ~defs, a, b);
      check(~ctx=None, ~defs, a, a);
      Option.iter(alias, ~f=_ => check(~tag="[alias] ", ~ctx=alias, ~defs, a, b));
    };
  };
};

/* definitions that pass a variable of a `poly` on, smallest first */
let polys = (size, stride, offset) => {
  let rec ok = (vars, t: Model.t) => switch (t) {
    | Var("F" | "G") => true
    | Var(x) => List.mem(vars, x, ~equal=String.equal)
    | Poly(xs, t) => ok(xs @ vars, t)
    | _ => let r = ref(true); ignore(map(t => { r := r^ && ok(vars, t); t }, t)); r^ };
  let rec has_poly = (t: Model.t) => switch (t) { | Poly(_) => true | _ => let r = ref(false); ignore(map(t => { r := r^ || has_poly(t); t }, t)); r^ };
  let ps = grow(~leaves=[Hole, Base("Int"), Var("a"), Var("p")],
      ~unary=[app("F"), app("G"), x => List(x), x => Poly(["p"], x)],
      ~binary=[(x, y) => Prod([x, y])], size) |> List.filter(~f=ok(["a"]));
  Printf.printf("%d payloads\n%!", List.length(ps));
  let n = ref(0);
  List.iter(ps, ~f=p => List.iter(ps, ~f=q => if (has_poly(p) || has_poly(q)) {
    n := n^ + 1;
    if (n^ % stride == offset) {
    tick();
    let defs = [{name: "F", params: ["a"], body: body(p)}, {name: "G", params: ["a"], body: body(q)}];
    let env = List.map(defs, ~f=d => (d.name, close(defs, [], d.name)));
    let alias = alias_ctx(defs);
    List.iter([(app("F", Base("Int")), app("G", Base("Int"))), (app("F", Base("Int")), app("F", Base("Bool")))], ~f=((a, b)) => {
      let go = (tag, ctx, ta, tb) => {
        count(tag ++ "pairs");
        TypWalk.work := 0;
        switch (Typ.meet(ctx, ta, tb)) {
        | exception Stack_overflow => report(tag ++ "CRASH", defs, a, b, Int.to_string(TypWalk.work^))
        | exception e => report(tag ++ "EXCEPTION", defs, a, b, Exn.to_string(e))
        | m =>
          if (TypWalk.work^ > 30000) { report(tag ++ "MUCH WORK", defs, a, b, Int.to_string(TypWalk.work^)) };
          switch (consistent(subst(env, a), subst(env, b)), m) {
          | exception Loop => ()
          | (No, Some(_)) => report(tag ++ "UNSOUND meet", defs, a, b, "")
          | (Yes, None) => report(tag ++ "MISSED meet", defs, a, b, "")
          | (r, m) => count(tag ++ "ref " ++ vs(r) ++ " code " ++ (Option.is_some(m) ? "some" : "none"))
          };
        };
      };
      go("", Ctx.empty, Bridge.to_typ(subst(env, a)), Bridge.to_typ(subst(env, b)));
      Option.iter(alias, ~f=ctx => go("[alias] ", ctx, Bridge.to_typ(a), Bridge.to_typ(b)));
    });
  }}));
};
let shifts = (three) => {
  let names = three ? ["F", "G", "H"] : ["F", "G"];
  let v = x => Model.Var(x);
  let argss = [[v("b"), v("p")], [v("a"), v("p")], [v("a"), Prod([v("b"), v("p")])], [v("a"), List(v("b"))], [v("b"), List(v("a"))]];
  let one = args => List.concat_map(names, ~f=f => [Model.Poly(["p"], App(v(f), args)), Prod([v("b"), Poly(["p"], App(v(f), args))])]);
  List.iter(argss, ~f=args => { let ps = one(args);
    List.iter(ps, ~f=p => List.iter(ps, ~f=q => List.iter(three ? ps : [p], ~f=r => {
      tick();
      let bodies = List.take([p, q, r], List.length(names));
      let defs = List.map2_exn(names, bodies, ~f=(name, p) => {name, params: ["a", "b"], body: body(p)});
      let env = List.map(defs, ~f=d => (d.name, close(defs, [], d.name)));
      let alias = alias_ctx(defs);
      let at = f => App(v(f), [Base("Int"), Base("Bool")]);
      List.iter([(at("F"), at("G")), (at(List.last_exn(names)), at("G"))], ~f=((a, b)) => {
        let go = (tag, ctx, ta, tb) => {
          count(tag ++ "pairs"); TypWalk.work := 0;
          let t0 = Time_float.now();
          let m = switch (Typ.meet(ctx, ta, tb)) {
            | exception Stack_overflow => report(tag ++ "CRASH", defs, a, b, Int.to_string(TypWalk.work^)); "crash"
            | exception e => report(tag ++ "EXCEPTION", defs, a, b, Exn.to_string(e)); "exn"
            | Some(_) => "some" | None => "none" };
          let ms = Time_float.Span.to_ms(Time_float.diff(Time_float.now(), t0));
          if (Float.(ms > 300.)) { report(tag ++ "SLOW", defs, a, b, Printf.sprintf("%.0f ms, work %d, %s", ms, TypWalk.work^, m)) };
          count(tag ++ "ref " ++ (switch (consistent(subst(env, a), subst(env, b))) { | exception Loop => "loop" | r => vs(r) }) ++ " code " ++ m);
        };
        go("", Ctx.empty, Bridge.to_typ(subst(env, a)), Bridge.to_typ(subst(env, b)));
        Option.iter(alias, ~f=ctx => go("[alias] ", ctx, Bridge.to_typ(a), Bridge.to_typ(b)));
      });
    })))});
};
/* KINDS, found by unification: a parameter has kind Type, a `rec` has the kind of its body. */
type kind = | KType | KAny | KArrow(int, kind) | KVar(ref(option(kind)));
exception Bad_kind;
exception Infinite_kind;
let kinds = (seed, size) => {
  let rec force = k => switch (k) { | KVar({contents: Some(k)}) => force(k) | _ => k };
  let rec occurs = (r, k) => switch (force(k)) { | KVar(r') => phys_equal(r, r') | KArrow(_, k) => occurs(r, k) | _ => false };
  let rec unify = (k1, k2) => switch (force(k1), force(k2)) {
    | (KVar(r), KVar(r')) when phys_equal(r, r') => ()
    | (KVar(r), k) | (k, KVar(r)) => if (occurs(r, k)) { raise(Infinite_kind) }; r := Some(k)
    | (KAny, _) | (_, KAny) => ()
    | (KType, KType) => ()
    | (KArrow(n, k), KArrow(m, k')) when n == m => unify(k, k')
    | _ => raise(Bad_kind) };
  let pending = ref([]);
  /* a loop by its writing alone: `rec R -> abs a -> R(a)(a)` */
  let rec own_head = (x, t: Model.t) => switch (t) { | Var(y) => String.equal(x, y) | App(f, _) => own_head(x, f) | Abs(ys, t) => !List.mem(ys, x, ~equal=String.equal) && own_head(x, t) | Rec(y, t) => !String.equal(x, y) && own_head(x, t) | _ => false };
  let rec kind = (env, t: Model.t) => {
    let proper = t => unify(kind(env, t), KType);
    switch (t) {
    | Hole => KAny
    | Var(x) => List.Assoc.find(env, x, ~equal=String.equal) |> Option.value(~default=KAny)
    | Rec(x, t) when own_head(x, t) => raise(Infinite_kind)
    | Rec(x, t) when (switch (force(kind([(x, KAny), ...env], t))) { | KAny => true | _ => false }) => KAny
    | Rec(x, t) => let k = KVar(ref(None)); let k' = kind([(x, k), ...env], t); unify(k, k'); k'
    | Abs(xs, t) => KArrow(List.length(xs), kind(List.map(xs, ~f=x => (x, KType)) @ env, t))
    | Poly(xs, t) => unify(kind(List.map(xs, ~f=x => (x, KType)) @ env, t), KType); KType
    | App(f, ts) =>
      let deferred = List.count(ts, ~f=Poly.equal(Model.Var("_")));
      let left = k => deferred == 0 ? k : KArrow(deferred, k);
      let kf = kind(env, f);
      /* What a hole is applied to is no part of the type: only judged if the callee turns out to be a function. */
      List.iter(ts, ~f=t => if (!Poly.equal(t, Model.Var("_"))) { let k = kind(env, t); pending := [(kf, k), ...pending^] });
      switch (force(kf)) { | KAny => KAny
      | kf => let r = KVar(ref(None)); unify(kf, KArrow(List.length(ts), r)); left(r) }
    | _ => ignore(map(t => { proper(t); t }, t)); KType
    } };
  let st = Random.State.make([|seed|]);
  let int = Random.State.int(st);
  let pick = xs => List.nth_exn(xs, int(List.length(xs)));
  let v = x => Model.Var(x);
  let defs = [{name: "F", params: ["a"], body: body(Prod([v("a"), App(v("F"), [v("a")])]))},
    {name: "G", params: ["a", "b"], body: Prod([v("a"), v("b")])},
    {name: "K", params: ["a"], body: Abs(["b"], Prod([v("a"), v("b")]))},
    {name: "I", params: [], body: Base("Int")}];
  let ctx = Option.value_exn(alias_ctx(defs));
  let ctx = Ctx.extend_alias(ctx, Bridge.v("K"), Util.Id.mk(), ~typ_kind=TypKind.Arrow([Type], Arrow([Type], Type)), Bridge.to_typ(Abs(["a"], Abs(["b"], Prod([v("a"), v("b")])))));
  let env = [("F", KArrow(1, KType)), ("G", KArrow(2, KType)), ("K", KArrow(1, KArrow(1, KType))), ("I", KType)];
  let rec ty = (vars, s): Model.t => if (s <= 1) { pick([Hole, Base("Int"), v("F"), v("G"), v("K"), v("I")] @ vars @ vars @ vars) } else {
    let sub = () => ty(vars, 1 + int(s - 1));
    let fresh = () => pick(["a", "b", "R"]);
    let bind = xs => List.map(xs, ~f=v) @ List.filter(vars, ~f=y => !List.mem(List.map(xs, ~f=v), y, ~equal=Poly.equal));
    switch (int(10)) {
    | 0 | 1 | 2 => App(sub(), [sub()])
    | 3 | 4 => App(sub(), [int(4) == 0 ? v("_") : sub(), int(4) == 0 ? v("_") : sub()])
    | 5 => let x = fresh(); Abs([x], ty(bind([x]), s - 1))
    | 6 => Abs(["a", "b"], ty(bind(["a", "b"]), s - 1))
    | 7 => let x = fresh(); Rec(x, ty(bind([x]), s - 1))
    | 8 => Prod([sub(), sub()])
    | _ => let x = fresh(); Poly([x], ty(bind([x]), s - 1))
    } };
  let report = (c, a, extra) => report(c, [], a, a, extra);
  let judge = (t, want_type) => switch ({ pending := []; let k = kind(env, t); List.iter(pending^, ~f=((kf, k)) => switch (force(kf)) { | KArrow(_) => unify(k, KType) | _ => () }); k }) { | exception Bad_kind => "bad" | exception Infinite_kind => "infinite" | k => switch (force(k)) { | KArrow(_) when want_type => "bad" | _ => "ok" } };
  while (true) { tick();
    let t = ty([], size);
    let h = Bridge.to_typ(t);
    count("types");
    TypWalk.work := 0;
    switch (Kinding.erase_kind_errors(ctx, h)) {
    | exception Out_of_time => raise(Out_of_time)
    | exception e => report("KIND EXCEPTION", t, Exn.to_string(e))
    | e =>
      let e' = Bridge.of_typ(e);
      let unchanged = Poly.equal(t, e');
      let before = judge(t, true); let after = judge(e', true);
      count("ref " ++ before ++ (unchanged ? ", unchanged" : ", changed") ++ ", after " ++ after);
      switch (before, unchanged, after) {
      | ("ok", false, _) => report("GOOD TYPE CHANGED", t, show(e'))
      | (_, _, "bad") => report("BAD KIND LET THROUGH", t, show(e'))
      | _ => () };
      if (!Typ.fast_equal(Kinding.erase_kind_errors(ctx, e), e)) { report("ERASE NOT IDEMPOTENT", t, show(e') ++ " then " ++ show(Bridge.of_typ(Kinding.erase_kind_errors(ctx, e)))) };
      switch (Typ.normalize(ctx, e)) {
      | exception Out_of_time => raise(Out_of_time)
      | exception ex => report("NORMALIZE EXCEPTION", e', Exn.to_string(ex))
      | n => switch (judge(Bridge.of_typ(n), true)) { | "bad" => report("NORMAL FORM ILL-KINDED", e', show(Bridge.of_typ(n))) | _ => () } };
      switch (Typ.meet(ctx, e, e)) { | exception ex => report("MEET EXCEPTION", e', Exn.to_string(ex)) | None => report("NOT ITS OWN MEET", e', "") | Some(_) => () };
    };
  };
};
/* G is F with a call or two written out, so F(x) and G(x) are one type */
let unrolled = (seed, size, mode) => {
  /* mode 0: with poly; 1: without; 2: the calls keep or permute the arguments (regular) */
  let st = Random.State.make([|seed|]);
  let int = Random.State.int(st);
  let pick = xs => List.nth_exn(xs, int(List.length(xs)));
  let v = x => Model.Var(x);
  let slowest = ref(100.);
  while (true) { tick();
    let k = 1 + int(2);
    let params = List.take(["a", "b"], k);
    let rec ty = (vars, s): Model.t => if (s <= 1) { pick([Hole, Base("Int")] @ vars @ vars @ vars) } else {
      let sub = () => ty(vars, 1 + int(s - 1));
      switch (int(mode == 0 ? 8 : 6)) {
      | 0 | 1 | 2 => App(v("F"), mode == 2 ? List.init(k, ~f=_ => pick(int(5) == 0 ? [Hole, Base("Int")] : List.map(params, ~f=v))) : List.init(k, ~f=_ => sub()))
      | 3 => List(sub()) | 4 | 5 => Prod([sub(), sub()])
      | _ => Poly(["p"], ty([v("p"), ...vars], s - 1)) } };
    let base = body(ty(List.map(params, ~f=v), size));
    let rec write_out = (t: Model.t): Model.t => switch (t) {
      | App(Var("F"), args) when int(2) == 0 =>
        /* no capture: the body's own `p` is renamed */
        subst(List.zip_exn(params, args), rename([("p", "q" ++ Int.to_string(int(1000)))], base))
      | _ => map(write_out, t) };
    let g = rename([("F", "G")], write_out(write_out(base)));
    let defs = [{name: "F", params, body: base}, {name: "G", params, body: g}];
    let alias = Option.value_exn(alias_ctx(defs));
    let args = List.init(k, ~f=_ => pick([Model.Hole, Base("Int"), Base("Bool")]));
    let (a, b) = (App(v("F"), args), App(v("G"), args));
    let (ta, tb) = (Bridge.to_typ(a), Bridge.to_typ(b));
    count("pairs"); TypWalk.work := 0;
    let t0 = Time_float.now();
    let m = switch (Typ.meet(alias, ta, tb)) { | exception Out_of_time => raise(Out_of_time) | exception _ => "crash" | None => "none" | Some(_) => "some" };
    let ms = Time_float.Span.to_ms(Time_float.diff(Time_float.now(), t0));
    if (Float.(ms > slowest^) && !String.equal(m, "crash")) { slowest := ms; report("SLOW", defs, a, b, Printf.sprintf("%.0f ms, %s, %d met", ms, m, TypWalk.work^)) };
    let env = List.map(defs, ~f=d => (d.name, close(defs, [], d.name)));
    switch (consistent(subst(env, a), subst(env, b))) {
    | exception Loop => count("loops")
    | r => count("ref " ++ vs(r) ++ " code " ++ m);
      switch (r, m) { | (Yes, "none") => report("MISSED meet", defs, a, b, "") | (No, _) => report("REFERENCE WRONG?", defs, a, b, "")
      | (_, "crash") => report("CRASH", defs, a, b, vs(r)) 
      | (Yes, _) => switch (Typ.is_more_precise(alias, ta, tb), Typ.is_more_precise(alias, tb, ta)) { | (true, true) => () | _ => report("EQUAL, BUT NOT PRECISE BOTH WAYS", defs, a, b, "") | exception _ => () }
      | _ => () } };
  };
};
let one = () => {
  let v = x => Model.Var(x); let i = Base("Int"); let h = Hole;
  let f = (n, x, y) => App(v(n), [x, y]);
  let (a, b) = (v("a"), v("b"));
  let run = (what, bodies, x, y) => {
    let defs = List.map(bodies, ~f=((name, p)) => {name, params: ["a", "b"], body: body(p)});
    let env = List.map(defs, ~f=d => (d.name, close(defs, [], d.name)));
    if (String.equal(what, "slow")) {
      List.iter(env, ~f=((n, t)) => Printf.printf("type %s = %s in\n", n, show(t)));
      Printf.printf("let x : %s = N in\nlet y : %s = x in\n1\n", show(x), show(y));
    };
    TypWalk.work := 0;
    let t0 = Time_float.now();
    let m = switch (Typ.meet(Ctx.empty, Bridge.to_typ(subst(env, x)), Bridge.to_typ(subst(env, y)))) { | exception _ => "crash" | None => "none" | Some(_) => "some" };
    Printf.printf("## %s: %s, %d met, %s\n%!", what, m, TypWalk.work^, Time_float.Span.to_string(Time_float.diff(Time_float.now(), t0)));
  };
  run("slow", [("F", Prod([Prod([f("F", a, b), a]), f("G", h, a)])), ("G", Prod([Prod([f("F", a, b), h]), f("H", b, a)])), ("H", Prod([Prod([f("H", a, b), a]), f("G", b, a)]))],
    f("G", f("H", h, i), f("F", i, h)), f("F", f("H", i, i), f("H", i, h)));
  run("slow2", [("F", Prod([Prod([f("G", b, b), a]), Prod([b, f("G", i, a)])])), ("G", Prod([Prod([f("F", b, b), a]), Prod([b, f("H", i, a)])])), ("H", Prod([Prod([f("F", b, b), a]), Prod([b, f("G", i, a)])]))],
    f("F", f("H", h, i), f("H", i, i)), f("F", f("G", h, i), f("G", i, i)));
  run("doubling", [("F", Prod([a, f("H", Prod([a, h]), b)])), ("G", h), ("H", Prod([a, f("F", Prod([a, a]), b)]))],
    f("H", h, f("H", h, h)), body(Prod([h, f("H", h, f("G", h, h))])));
};
let order = () => {
  let v = x => Model.Var(x); let i = Base("Int"); let h = Hole;
  let ask = (what, defs, ts) => {
    let ctx = Option.value_exn(alias_ctx(defs));
    let env = List.map(defs, ~f=d => (d.name, close(defs, [], d.name)));
    Printf.printf("## %s\n", what);
    List.iter(ts, ~f=a => List.iter(ts, ~f=b => if (!phys_equal(a, b)) {
      let (x, y) = (Bridge.to_typ(a), Bridge.to_typ(b));
      Printf.printf("  %s <= %s: code %b, reference %s\n", show(a), show(b), Typ.is_more_precise(ctx, x, y), vs(precise(subst(env, a), subst(env, b)))); }));
  };
  let d = (name, p) => {name, params: ["a"], body: body(p)};
  ask("transitive", [d("G", Prod([app("G", h), h])), d("H", Prod([app("H", h), v("a")]))],
    [app("G", h), body(Prod([app("G", h), h])), app("H", h)]);
  let ctx = Ctx.empty; let hole = Typ.temp(Unknown(Internal)); ignore(hole);
  let t = Bridge.to_typ(App(Rec("R", Hole), [v("_")]));
  Printf.printf("## (rec R -> ?)(_) ~ Int: %b; ?(_) ~ Int: %b; (rec R -> ?)(Bool) ~ Int: %b\n", Typ.is_consistent(ctx, t, Bridge.to_typ(i)),
    Typ.is_consistent(ctx, Bridge.to_typ(App(Hole, [v("_")])), Bridge.to_typ(i)), Typ.is_consistent(ctx, Bridge.to_typ(App(Rec("R", Hole), [Base("Bool")])), Bridge.to_typ(i)));
};
let small = (size, stride, offset) => {
  let rec down = (t: Model.t): Small.t => switch (t) { | Hole => Hole | Base(c) => Base(c) | Rigid(n) => Const(n) | Var(x) => Var(x) | List(t) => List(down(t))
    | Prod(ts) => Prod(List.map(ts, ~f=down)) | Sum(cs, _) => Sum(List.map(cs, ~f=((c, t)) => (c, Option.map(t, ~f=down)))) | Poly(xs, t) => Poly(xs, down(t))
    | Abs(xs, t) => Abs(xs, down(t)) | App(f, ts) => App(down(f), List.map(ts, ~f=down)) | Rec(x, t) => Rec(x, down(t)) | _ => assert(false) };
  let ps = grow(~leaves=[Hole, Base("Int"), Var("a")], ~unary=[app("F"), app("G"), x => List(x), x => Poly(["p"], x)], ~binary=[(x, y) => Prod([x, y])], size);
  let n = ref(0);
  List.iter(ps, ~f=p => List.iter(ps, ~f=q => { n := n^ + 1; if (n^ % stride == offset) { tick();
    let defs = [{name: "F", params: ["a"], body: body(p)}, {name: "G", params: ["a"], body: body(q)}];
    let env = List.map(defs, ~f=d => (d.name, close(defs, [], d.name)));
    let ts = List.concat_map([Base("Int"), Base("Bool"), Hole], ~f=x => [subst(env, app("F", x)), subst(env, app("G", x))]);
    List.iter(ts, ~f=a => List.iter(ts, ~f=b => {
      let (x, y, tx, ty) = (down(a), down(b), Bridge.to_typ(a), Bridge.to_typ(b));
      let s = fun | Small.Yes => "yes" | No => "no" | Open => "open";
      let c = Small.compare(~precise=false, x, y);
      let c' = Typ.is_consistent(Ctx.empty, tx, ty);
      count("consistent: reference " ++ s(c) ++ ", code " ++ Bool.to_string(c'));
      let p = Small.compare(~precise=true, x, y);
      count("precise: reference " ++ s(p) ++ ", code " ++ Bool.to_string(Typ.is_more_precise(Ctx.empty, tx, ty)));
    })) } }));
};
let deep = () => {
  let v = x => Model.Var(x);
  let two = (f) => {name: f, params: ["a", "b"], body: body(Poly(["p"], body(Poly(["q"], App(v(f), [v("p"), v("q")])))))};
  let defs = [two("F"), two("G")];
  let ctx = Option.value_exn(alias_ctx(defs));
  let a = body(Poly(["p"], App(v("F"), [Base("Bool"), v("p")])));
  let b = App(v("G"), [Base("Int"), Base("Bool")]);
  let env = List.map(defs, ~f=d => (d.name, close(defs, [], d.name)));
  Printf.printf("reference: %s\n%!", vs(consistent(subst(env, a), subst(env, b))));
  List.iter([(a, b), (b, a)], ~f=((a, b)) => {
  TypWalk.work := 0;
  let t0 = Time_float.now();
  let m = switch (Typ.meet(ctx, Bridge.to_typ(a), Bridge.to_typ(b))) { | exception Stack_overflow => "stack overflow" | None => "none" | Some(_) => "some" };
  Printf.printf("%s ~ %s: %s, %d types met, %s\n%!", show(a), show(b), m, TypWalk.work^, Time_float.Span.to_string(Time_float.diff(Time_float.now(), t0)));
  });
};
let probe = () => {
  let p = (what, ctx, ty) => Printf.printf("%s\n   = %s\n", what, show(Bridge.of_typ(Typ.normalize(ctx, ty))));
  let defs = [{name: "F", params: ["a"], body: body(List(Dot(Var("a"), "y")))}, {name: "G", params: ["a"], body: body(List(Dot(Var("a"), "y")))}];
  let ctx = Option.value_exn(alias_ctx(defs));
  let r = Record([("x", Record([("x", Hole), ("y", Base("Int"))])), ("y", List(Base("Int")))]);
  let t1 = App(Var("G"), [r]);
  let t2 = body(List(Dot(r, "y")));
  p(show(t1), ctx, Bridge.to_typ(t1)); p(show(t2), ctx, Bridge.to_typ(t2));
  p("dot", ctx, Bridge.to_typ(Dot(r, "y")));
  print_endline(Typ.show(Typ.normalize(ctx, Bridge.to_typ(t1)))); 
  print_endline(Typ.show(Typ.normalize(ctx, Bridge.to_typ(t2)))); 
};
let () = {
  let argv = Sys.get_argv();
  let arg = i => Int.of_string(argv[i]);
  try(switch (argv[1]) {
  | "enum" => enumerate(arg(2), arg(3), arg(4))
  | "random" => random(arg(2), arg(3), arg(4), false)
  | "near" => near(arg(2), 1000000, arg(3), arg(4))
  | "polys" => polys(arg(2), arg(3), arg(4))
  | "shifts" => shifts(arg(2) == 3)
  | "kinds" => kinds(arg(2), arg(3))
  | "unrolled" => unrolled(arg(2), arg(3), arg(4))
  | "one" => one()
  | "order" => order()
  | "small" => small(arg(2), arg(3), arg(4))
  | "deep" => deep()
  | "probe" => probe()
  | "rich" => random(arg(2), arg(3), arg(4), true)
  | _ => ()
  }) { | Out_of_time => print_endline("(out of time)") };
  Hashtbl.to_alist(counts) |> List.sort(~compare=Poly.compare) |> List.iter(~f=((c, n)) => Printf.printf("%8d %s\n", n, c));
};
