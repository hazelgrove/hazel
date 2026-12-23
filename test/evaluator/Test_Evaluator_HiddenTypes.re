open Util;
open Language;
open Haz3lcore;

/* Random programs about modules that hide a type, judged by a small checker and
   evaluator of their own that knows each module by one name. */

/* What a module hides. */
type def =
  | Whole
  | Truth
  | Both;

/* The modules. `B`, `P.Inner` and `R.Inner` are other names for `A`, and
   `R.Own` is one for `P.Own`. `Q` seals `A` or `O` again, so that its type is
   its own. */
type modul =
  | A
  | O
  | Own
  | Q;

type ty =
  | Int
  | Bool
  | Hidden(modul)
  | Pair(ty, ty)
  | Arrow(ty, ty);

let equal_ty: (ty, ty) => bool = Poly.equal;

/* One of the names a module has. */
type name = {
  modul,
  nth: int,
};

/* A type, with the names its modules go by. */
type written =
  | Int
  | Bool
  | Hidden(name)
  | Pair(written, written)
  | Arrow(written, written);

type exp =
  | Num(int)
  | Truth(bool)
  | Var(int)
  | Start(name)
  | Next(name, exp)
  | Read(name, exp)
  | Plus(exp, exp)
  | Not(exp)
  | MkPair(exp, exp)
  | First(exp)
  | Second(exp)
  | If(exp, exp, exp)
  | Fun(int, written, exp)
  | Call(exp, exp)
  | Annotated(exp, written)
  /* Through a variable of unknown type. */
  | Through(exp, written);

type program = {
  a: def,
  o: def,
  own: def,
  q_seals_a: bool,
  named: bool,
  by_let: bool,
  /* `let x0 = … in let x1 = … in`, each with or without its type. */
  defs: list((exp, option(written))),
  result: exp,
};

/* Printing */

let hiding = "{ type T; let start : T; let next : T -> T; let read : T -> Int }";
let literal =
  fun
  | Whole => "{ type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n }"
  | Truth => "{ type T = Bool; let start = true; let next(b) = !b; let read(b) = if b then 1 else 0 }"
  | Both => "{ type T = (Int, Bool); let start = (0, true); let next(p) = let (n, b) = p in (n + 1, !b); let read(p) = let (n, b) = p in n }";

/* The same modules, but that every definition has `Float` or `Secret` in it,
   which are nowhere else in a program. */
let secret =
  fun
  | Whole => "{ type P = Float; type T = P; let start = 0.5; let next = fun (n : T) -> n +. 1.; let read(n) = if n >. 1. then 1 else 0 }"
  | Truth => "{ type T = + SecretNone + SecretMore(Float, T); let start = SecretNone; let next(l) = SecretMore(0.5, l); let read(l) = case l | SecretNone => 0 | SecretMore(_, _) => 1 end }"
  | Both => "{ type T = (Int, Float); let start = (0, 0.5); let next = fun (p : T) -> let (n, x) = p in (n + 1, x); let read(p) = let (n, x) = p in n }";

let names: modul => list(string) =
  fun
  | A => ["A", "B", "P.Inner", "R.Inner", "(A)"]
  | O => ["O"]
  | Own => ["P.Own", "R.Own"]
  | Q => ["Q"];

/* Every way to print a program: `~first` calls each module by the first of its
   names. The result is read below modules that take the names [shadowed] from
   those of the program. */
let print = (~first: bool, ~literal=literal, ~shadowed=[], p: program): string => {
  let cased = s => p.by_let ? String.lowercase(s) : s;
  let sprintf = Printf.sprintf;
  let name = ({ modul, nth }) =>
    List.nth_exn(names(modul), first ? 0 : nth) |> cased;
  let rec ty: written => string =
    fun
    | Int => "Int"
    | Bool => "Bool"
    | Hidden(m) => name(m) ++ ".T"
    | Pair(l, r) => sprintf("(%s, %s)", ty(l), ty(r))
    | Arrow(l, r) => sprintf("(%s -> %s)", ty(l), ty(r));
  let rec exp =
    fun
    | Num(n) => string_of_int(n)
    | Truth(b) => string_of_bool(b)
    | Var(x) => sprintf("x%d", x)
    | Start(m) => name(m) ++ ".start"
    | Next(m, e) => sprintf("%s.next(%s)", name(m), exp(e))
    | Read(m, e) => sprintf("%s.read(%s)", name(m), exp(e))
    | Plus(l, r) => sprintf("(%s + %s)", exp(l), exp(r))
    | Not(e) => sprintf("(!(%s))", exp(e))
    | MkPair(l, r) => sprintf("(%s, %s)", exp(l), exp(r))
    | First(e) => sprintf("(let (l, r) = %s in l)", exp(e))
    | Second(e) => sprintf("(let (l, r) = %s in r)", exp(e))
    | If(c, l, r) =>
      sprintf("(if %s then %s else %s)", exp(c), exp(l), exp(r))
    | Fun(x, t, e) => sprintf("(fun (x%d : %s) -> %s)", x, ty(t), exp(e))
    | Call(f, e) => sprintf("(%s)(%s)", exp(f), exp(e))
    | Annotated(e, t) => sprintf("(%s : %s)", exp(e), ty(t))
    | Through(e, t) =>
      sprintf("(let h : ? = %s in (h : %s))", exp(e), ty(t));
  let signature = p.named ? "S" : hiding;
  let binds = p.by_let ? "let" : "module";
  let bind = (~sealed, x, e) =>
    sprintf(
      "%s %s%s = %s",
      binds,
      cased(x),
      sealed ? " : " ++ signature : "",
      e,
    );
  let modules = [
    bind(~sealed=true, "A", literal(p.a)),
    bind(~sealed=true, "O", literal(p.o)),
    bind(~sealed=false, "B", cased("A")),
    bind(
      ~sealed=false,
      "P",
      sprintf(
        "{ %s; %s }",
        bind(~sealed=false, "Inner", cased("A")),
        bind(~sealed=true, "Own", literal(p.own)),
      ),
    ),
    bind(~sealed=false, "R", cased("P")),
    bind(~sealed=true, "Q", cased(p.q_seals_a ? "A" : "O")),
  ];
  let defs =
    List.mapi(p.defs, ~f=(x, (e, t)) =>
      sprintf(
        "let x%d%s = %s",
        x,
        Option.value_map(t, ~default="", ~f=t => " : " ++ ty(t)),
        exp(e),
      )
    );
  (p.named ? ["type S = " ++ hiding] : [])
  @ modules
  @ defs
  @ (
    List.is_empty(shadowed)
      ? [exp(p.result)]
      : [sprintf("let result = %s", exp(p.result))]
        @ List.map(shadowed, ~f=m =>
            bind(~sealed=false, m, "{ let other = 0 }")
          )
        @ ["(result + 1, result)"]
  )
  |> String.concat(~sep=" in ");
};

/* The checker */

let rec meaning: written => ty =
  fun
  | Int => Int
  | Bool => Bool
  | Hidden(m) => Hidden(m.modul)
  | Pair(l, r) => Pair(meaning(l), meaning(r))
  | Arrow(l, r) => Arrow(meaning(l), meaning(r));

/* The type of [e]; None when something in it is at the wrong type. */
let rec type_of = (xs: list((int, ty)), e: exp): option(ty) => {
  open OptUtil.Syntax;
  let at = (e, ty: ty) => {
    let* found = type_of(xs, e);
    equal_ty(found, ty) ? Some() : None;
  };
  switch (e) {
  | Num(_) => Some(Int)
  | Truth(_) => Some(Bool)
  | Var(x) => List.Assoc.find(xs, x, ~equal=Int.equal)
  | Start(m) => Some(Hidden(m.modul))
  | Next(m, e) =>
    let+ () = at(e, Hidden(m.modul));
    (Hidden(m.modul): ty);
  | Read(m, e) =>
    let+ () = at(e, Hidden(m.modul));
    (Int: ty);
  | Plus(l, r) =>
    let* () = at(l, Int);
    let+ () = at(r, Int);
    (Int: ty);
  | Not(e) =>
    let+ () = at(e, Bool);
    (Bool: ty);
  | MkPair(l, r) =>
    let* l = type_of(xs, l);
    let+ r = type_of(xs, r);
    (Pair(l, r): ty);
  | First(e) =>
    let* ty = type_of(xs, e);
    switch (ty) {
    | Pair(l, _) => Some(l)
    | Int
    | Bool
    | Hidden(_)
    | Arrow(_) => None
    };
  | Second(e) =>
    let* ty = type_of(xs, e);
    switch (ty) {
    | Pair(_, r) => Some(r)
    | Int
    | Bool
    | Hidden(_)
    | Arrow(_) => None
    };
  | If(c, l, r) =>
    let* () = at(c, Bool);
    let* ty = type_of(xs, l);
    let+ () = at(r, ty);
    ty;
  | Fun(x, t, e) =>
    let+ result = type_of([(x, meaning(t)), ...xs], e);
    (Arrow(meaning(t), result): ty);
  | Call(f, e) =>
    let* ty = type_of(xs, f);
    switch (ty) {
    | Arrow(from, to_) =>
      let+ () = at(e, from);
      to_;
    | Int
    | Bool
    | Hidden(_)
    | Pair(_) => None
    };
  | Annotated(e, t) =>
    let+ () = at(e, meaning(t));
    meaning(t);
  | Through(e, t) =>
    let+ _ = type_of(xs, e);
    meaning(t);
  };
};

let type_of_program = (p: program): option(ty) => {
  open OptUtil.Syntax;
  let rec go = (x, xs, defs) =>
    switch (defs) {
    | [] => type_of(xs, p.result)
    | [(e, t), ...defs] =>
      let e =
        switch (t) {
        | None => e
        | Some(t) => Annotated(e, t)
        };
      let* ty = type_of(xs, e);
      go(x + 1, [(x, ty), ...xs], defs);
    };
  go(0, [], p.defs);
};

/* The evaluator */

type value =
  | VInt(int)
  | VBool(bool)
  | VPair(value, value)
  | VFun(value => value)
  /* A cast that failed, or what is stuck on one. */
  | Failed;

/* A value and whether any cast failed on the way. */
let value_of = (p: program): (value, bool) => {
  let any = ref(false);
  let failed = () => {
    any := true;
    Failed;
  };
  /* A hidden type is unknown when the program runs. */
  let rec cast = (v: value, ty: ty): value =>
    switch (ty, v) {
    | (_, Failed) => Failed
    | (Hidden(_), _)
    | (Int, VInt(_))
    | (Bool, VBool(_)) => v
    | (Pair(l, r), VPair(v1, v2)) => VPair(cast(v1, l), cast(v2, r))
    | (Arrow(l, r), VFun(f)) => VFun(v => cast(f(cast(v, l)), r))
    | (Int | Bool | Pair(_) | Arrow(_), _) => failed()
    };
  let def_of = m =>
    switch (m) {
    | A => p.a
    | O => p.o
    | Own => p.own
    | Q => p.q_seals_a ? p.a : p.o
    };
  /* A module's function takes a value of the type the module defines. */
  let taken = (m, v): value =>
    cast(
      v,
      switch (def_of(m)) {
      | Whole => Int
      | Truth => Bool
      | Both => Pair(Int, Bool)
      },
    );
  let succ = v =>
    switch (v) {
    | VInt(n) => VInt(n + 1)
    | _ => Failed /* The value was cast to Int. */
    };
  let negation = v =>
    switch (v) {
    | VBool(b) => VBool(!b)
    | _ => Failed /* The value was cast to Bool. */
    };
  let rec go = (xs, e) =>
    switch (e) {
    | Num(n) => VInt(n)
    | Truth(b) => VBool(b)
    | Var(x) => List.Assoc.find_exn(xs, x, ~equal=Int.equal)
    | Start({ modul, _ }) =>
      switch (def_of(modul)) {
      | Whole => VInt(0)
      | Truth => VBool(true)
      | Both => VPair(VInt(0), VBool(true))
      }
    | Next({ modul, _ }, e) =>
      switch (def_of(modul), taken(modul, go(xs, e))) {
      | (Whole, v) => succ(v)
      | (Truth, v) => negation(v)
      | (Both, VPair(n, b)) => VPair(succ(n), negation(b))
      | (Both, _) => Failed
      }
    | Read({ modul, _ }, e) =>
      switch (def_of(modul), taken(modul, go(xs, e))) {
      | (Whole, v) => v
      | (Truth, VBool(b)) => VInt(b ? 1 : 0)
      | (Both, VPair(n, _)) => n
      | (Truth | Both, _) => Failed
      }
    | Plus(l, r) =>
      switch (go(xs, l), go(xs, r)) {
      | (VInt(l), VInt(r)) => VInt(l + r)
      | _ => Failed /* The program is well typed. */
      }
    | Not(e) => negation(go(xs, e))
    | MkPair(l, r) =>
      let l = go(xs, l);
      VPair(l, go(xs, r));
    | First(e) =>
      switch (go(xs, e)) {
      | VPair(l, _) => l
      | _ => Failed /* The program is well typed. */
      }
    | Second(e) =>
      switch (go(xs, e)) {
      | VPair(_, r) => r
      | _ => Failed /* The program is well typed. */
      }
    | If(c, l, r) =>
      switch (go(xs, c)) {
      | VBool(b) => go(xs, b ? l : r)
      | _ => Failed /* The program is well typed. */
      }
    | Fun(x, t, e) =>
      VFun(v => go([(x, cast(v, meaning(t))), ...xs], e))
    | Call(f, e) =>
      let f = go(xs, f);
      let v = go(xs, e);
      switch (f) {
      | VFun(f) => f(v)
      | _ => Failed /* The program is well typed. */
      };
    | Annotated(e, t)
    | Through(e, t) => cast(go(xs, e), meaning(t))
    };
  let xs =
    List.foldi(p.defs, ~init=[], ~f=(x, xs, (e, _)) =>
      [(x, go(xs, e)), ...xs]
    );
  let v = go(xs, p.result);
  (v, any^);
};

/* What Hazel's evaluator gives, but for what a function does. An ascription left
   is a cast that failed. */
let rec value_of_exp = (e: Exp.t): option(value) =>
  switch (e.term) {
  | Parens(e) => value_of_exp(e)
  | Atom(Int(n)) => Some(VInt(Bigint.to_int_exn(n)))
  | Atom(Bool(b)) => Some(VBool(b))
  | Tuple([l, r]) =>
    open OptUtil.Syntax;
    let* l = value_of_exp(l);
    let+ r = value_of_exp(r);
    VPair(l, r);
  | Fun(_)
  | Closure(_, { term: Fun(_), _ }) => Some(VFun(v => v))
  | _ when Test_Evaluator_Prelude.has_failed_cast(e) => Some(Failed)
  /* A cast of a number to a function is spent on the argument and the result
     when it is applied, which leaves the number applied. */
  | Ap(_) => Some(Failed)
  /* The programs end in no other value. */
  | _ => None
  };

let rec equal_value = (v1, v2) =>
  switch (v1, v2) {
  | (VInt(n1), VInt(n2)) => n1 == n2
  | (VBool(b1), VBool(b2)) => Bool.equal(b1, b2)
  | (VPair(l1, r1), VPair(l2, r2)) =>
    equal_value(l1, l2) && equal_value(r1, r2)
  | (VFun(_), VFun(_))
  | (Failed, Failed) => true
  | (VInt(_) | VBool(_) | VPair(_) | VFun(_) | Failed, _) => false
  };
let rec has_failed =
  fun
  | Failed => true
  | VPair(l, r) => has_failed(l) || has_failed(r)
  | VInt(_)
  | VBool(_)
  | VFun(_) => false;

/* Random programs */

let below = (n, rs) => Stdlib.Random.State.int(rs, n);
let pick = (xs, rs) => List.nth_exn(xs, below(List.length(xs), rs));

let random_name = (modul, rs) => {
  modul,
  nth: below(List.length(names(modul)), rs),
};
let random_module = rs => pick([A, A, O, Own, Q], rs);

let rec random_type = (depth, rs): ty =>
  switch (below(depth == 0 ? 5 : 7, rs)) {
  | 0 => Int
  | 1 => Bool
  | 2
  | 3
  | 4 => Hidden(random_module(rs))
  | 5 => Pair(random_type(depth - 1, rs), random_type(depth - 1, rs))
  | _ => Arrow(random_type(depth - 1, rs), random_type(depth - 1, rs))
  };

let rec write = (ty: ty, rs): written =>
  switch (ty) {
  | Int => Int
  | Bool => Bool
  | Hidden(m) => Hidden(random_name(m, rs))
  | Pair(l, r) => Pair(write(l, rs), write(r, rs))
  | Arrow(l, r) => Arrow(write(l, rs), write(r, rs))
  };

/* An expression of type [ty]; one time in [slip], where given, it is one of
   another type instead. */
let rec random_exp = (~slip: option(int), ~fresh, xs, depth, ty: ty, rs): exp => {
  let slips =
    Option.value_map(slip, ~default=false, ~f=n => below(n, rs) == 0);
  let ty = slips ? random_type(1, rs) : ty;
  let sub = (~xs=xs, ty) => random_exp(~slip, ~fresh, xs, depth - 1, ty, rs);
  let lambda = (l: ty, r: ty) => {
    let x = fresh();
    Fun(x, write(l, rs), sub(~xs=[(x, l), ...xs], r));
  };
  let known =
    List.filter(xs, ~f=((_, t)) => equal_ty(t, ty))
    |> List.map(~f=((x, _)) => Var(x));
  let basic = (): exp =>
    switch (ty) {
    | Int => Num(below(9, rs))
    | Bool => Truth(Stdlib.Random.State.bool(rs))
    | Hidden(m) => Start(random_name(m, rs))
    | Pair(l, r) => MkPair(sub(l), sub(r))
    | Arrow(l, r) => lambda(l, r)
    };
  let grown = (): exp =>
    switch (ty) {
    | Int =>
      if (below(3, rs) == 0) {
        Plus(sub(Int), sub(Int));
      } else {
        let m = random_module(rs);
        Read(random_name(m, rs), sub(Hidden(m)));
      }
    | Bool => Not(sub(Bool))
    | Hidden(m) => Next(random_name(m, rs), sub(ty))
    | Pair(_)
    | Arrow(_) => basic()
    };
  if (depth <= 0) {
    List.is_empty(known) ? basic() : pick(known, rs);
  } else {
    switch (below(12, rs)) {
    | 0 => Annotated(sub(ty), write(ty, rs))
    | 1
    | 2 => Through(sub(random_type(1, rs)), write(ty, rs))
    | 3 => Through(sub(ty), write(ty, rs))
    | 4 => If(sub(Bool), sub(ty), sub(ty))
    | 5 => First(MkPair(sub(ty), sub(random_type(0, rs))))
    | 6 => Second(sub(Pair(random_type(0, rs), ty)))
    | 7 =>
      let l = random_type(0, rs);
      Call(sub(Arrow(l, ty)), sub(l));
    | 8
    | 9 when !List.is_empty(known) => pick(known, rs)
    | _ => grown()
    };
  };
};

let random_program = (~slip, rs): program => {
  let next = ref(10);
  let fresh = () => {
    next := next^ + 1;
    next^;
  };
  let def = () => pick([Whole, Truth, Both], rs);
  let (defs, xs) =
    List.fold(
      List.range(0, 1 + below(3, rs)),
      ~init=([], []),
      ~f=((defs, xs), x) => {
        let ty = random_type(1, rs);
        let e = random_exp(~slip, ~fresh, xs, 2, ty, rs);
        let t = Stdlib.Random.State.bool(rs) ? Some(write(ty, rs)) : None;
        ([(e, t), ...defs], [(x, ty), ...xs]);
      },
    );
  let result_type: ty =
    Pair(
      Hidden(random_module(rs)),
      pick([Int, Bool, Hidden(A)]: list(ty), rs),
    );
  {
    a: def(),
    o: def(),
    own: def(),
    q_seals_a: Stdlib.Random.State.bool(rs),
    named: Stdlib.Random.State.bool(rs),
    by_let: Stdlib.Random.State.bool(rs),
    defs: List.rev(defs),
    result: random_exp(~slip, ~fresh, xs, 2, result_type, rs),
  };
};

/* What Hazel makes of a program. */
type reading = {
  marks: list(Mark.t),
  /* The type of the result, where the modules are in scope. */
  ty: string,
  value: Lazy.t(Exp.t),
};

let rec innermost = (e: Exp.t): Exp.t =>
  switch (e.term) {
  | Let(_, _, body)
  | ModuleExp(_, _, body)
  | TyAlias(_, _, body) => innermost(body)
  | _ => e /* The result, which is no definition. */
  };

/* Typing a program in, as the other tests do, takes longer than all the rest. */
let parse = (source: string): Exp.t =>
  switch (
    FastParse.of_text(
      ~materialize=Triggers.invoked_projector,
      ~collect_refractors=true,
      ~root=Sort.Exp,
      source,
    )
  ) {
  | Some(seg) => MakeTerm.go(seg).term
  | None => QCheck.Test.fail_reportf("not parsed")
  };

let read = (source: string): reading => {
  let exp = parse(source);
  let (map, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
  {
    marks:
      Test_Statics_Prelude.errors(map)
      |> List.concat_map(~f=((_, ms)) => ms),
    ty:
      switch (Statics.Map.lookup_exp(Exp.rep_id(innermost(exp)), map)) {
      | Some({ ctx, elab_syn_ty, _ }) =>
        Typ.pretty_print(Typ.normalize(ctx, elab_syn_ty))
      | None => QCheck.Test.fail_reportf("no type")
      },
    value: lazy(Test_Evaluator_Prelude.evaluate(elab)),
  };
};

let shown = (v: Exp.t) => Test_Evaluator_Prelude.printed_with_ascriptions(v);

let property = (~name, ~count, ~slip, holds) =>
  QCheck_alcotest.to_alcotest(
    QCheck.Test.make(
      ~name,
      ~count,
      QCheck.make(random_program(~slip), ~print=print(~first=false)),
      holds,
    ),
  );

/* What a program shows of the types in it, outside the modules that hide them */

/* The written names of the modules, which [print] can write in lower case. */
let module_of_root = (root: string): option(modul) =>
  switch (String.capitalize(root)) {
  | "A" => Some(A)
  | "O" => Some(O)
  | "P" => Some(Own)
  | "Q" => Some(Q)
  | _ => None
  };

let has_signature = (ty: Typ.t): bool => {
  let found = ref(false);
  let _: Typ.t =
    Typ.map_term(
      ~f_typ=
        (continue, ty) =>
          switch (ty.term) {
          | Sig(_) =>
            found := true;
            ty;
          /* Any other type may have one in it. */
          | _ => continue(ty)
          },
      ty,
    );
  found^;
};

/* The hidden types in [ty], by their paths. */
let hidden_in = (ctx: Ctx.t, ty: Typ.t): list(Typ.t) => {
  let found = ref([]);
  let _: Typ.t =
    Typ.map_term(
      ~f_typ=
        (continue, ty) =>
          switch (Typ.hidden_path(ctx, ty)) {
          | Some(path) =>
            found := [path, ...found^];
            ty;
          | None => continue(ty)
          },
      Typ.normalize(ctx, ty),
    );
  found^;
};

/* Whether a name of the module that has the hidden type [path] is read as one
   of that module where [ctx] is in scope. */
let is_nameable = (ctx: Ctx.t, path: Typ.t): bool => {
  let reads = (name: string) =>
    switch (String.split(name, ~on='.')) {
    | [root, ...labels] =>
      Ctx.newest_type_or_value_written(ctx, root)
      |> Option.bind(~f=x =>
           Typ.hidden_path(
             ctx,
             Typ.project(Var(x) |> Typ.temp, labels @ ["T"])
             |> Typ.weak_head_normalize(ctx),
           )
         )
      |> Option.exists(~f=Typ.fast_equal(path))
    | [] => false
    };
  Typ.long_path_root(path)
  |> Option.bind(~f=root => module_of_root(TyVar.written(root)))
  |> Option.exists(~f=m =>
       List.exists(names(m), ~f=name =>
         reads(name) || reads(String.lowercase(name))
       )
     );
};

/* [secrets] are what gives a definition away. */
let shows = (~secrets=["Float", "Secret"], what: string, text: string): unit =>
  if (List.exists(secrets, ~f=substring =>
        String.is_substring(text, ~substring)
      )) {
    QCheck.Test.fail_reportf("%s shows what is hidden: %s", what, text);
  };

/* The ids of the term that are in no module literal. */
let outside = (exp: Exp.t): (Id.t => bool) => {
  let inside = Stdlib.Hashtbl.create(256);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | Module(_) =>
            Stdlib.Hashtbl.iter(
              (id, ()) => Stdlib.Hashtbl.replace(inside, id, ()),
              DefStaticsCheck.ids_in(e),
            );
            e;
          /* Any other expression can have one in it. */
          | _ => continue(e)
          },
      exp,
    );
  let written = DefStaticsCheck.ids_in(exp);
  id => Stdlib.Hashtbl.mem(written, id) && !Stdlib.Hashtbl.mem(inside, id);
};

/* [e] as the stepper and a result show it, but for the module literals. */
let shown_outside = (e: Exp.t): string =>
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | Module(_) => {
            ...e,
            term: Module([]),
          }
        | _ => continue(e)
        },
    e,
  )
  |> Test_Evaluator_Prelude.printed_with_ascriptions;

/* What statics shows: on hover, in messages, in the context inspector and as
   completions. */
let check_statics = (exp: Exp.t, map: Statics.Map.t): unit => {
  let outside = outside(exp);
  let size = ctx => List.length(Ctx.entries(ctx));
  let completed = Hash_set.create((module Int));
  /* What reads as the type it shows, and where: parsing takes long. */
  let read_back = Stdlib.Hashtbl.create(64);
  let reads_as = (ctx, ty, text) => {
    let here = (text, size(ctx));
    Stdlib.Hashtbl.mem(read_back, here)
    || Typ.equal_up_to_aliases(ctx, Test_Statics_Naming.read(ctx, text), ty)
    && {
      Stdlib.Hashtbl.replace(read_back, here, ());
      true;
    };
  };
  let check_type = (what, ctx, ty) => {
    let text = ErrorPrint.Print.typ(~ctx, ty);
    let what = what ++ " type";
    shows(what, text);
    let tagged = String.exists(text, ~f=c => Char.(c == '~' || c == '\''));
    let nameless =
      List.exists(hidden_in(ctx, ty), ~f=path => !is_nameable(ctx, path));
    /* In what `P` is, `type T = P.Inner.T` says nothing (Naming), so there a
       type with no other name is tagged. */
    if (!Bool.equal(tagged, nameless) && !(tagged && has_signature(ty))) {
      QCheck.Test.fail_reportf(
        "%s is %s: %s",
        what,
        nameless
          ? "shown by a name that means another type"
          : "tagged, though it has a name",
        text,
      );
    };
    /* A label's type is shown as the label. */
    let is_label =
      switch (Typ.term_of(ty)) {
      | Label(_) => true
      | _ => false
      };
    if (!tagged && !is_label && !reads_as(ctx, ty, text)) {
      QCheck.Test.fail_reportf("%s is shown as another: %s", what, text);
    };
  };
  Id.Map.iteri(map, ~f=(~key as id, ~data as info: Info.t) =>
    if (outside(id)) {
      let ctx = Info.ctx_of(info);
      let what = Cls.show(Info.cls_of(info));
      List.iter(Info.types_of(info), ~f=check_type(what, ctx));
      switch (Info.marks_of(info)) {
      | [] => ()
      | marks =>
        shows(what ++ " message", ErrorPrint.string_of_marks(info, marks))
      };
      switch (info) {
      /* Asked once for all that is in scope, as it takes long. */
      | InfoExp(_) when !Hash_set.mem(completed, size(ctx)) =>
        Hash_set.add(completed, size(ctx));
        List.iter(TyDiCtx.suggest_variable(info), ~f=({ content, _ })
          /* `Float` is also a constructor of Json, which is suggested. */
          => shows(~secrets=["Secret"], what ++ " completion", content));
      /* Where a type is written, the base types are suggested. */
      | _ => ()
      };
    }
  );
  switch (Statics.Map.lookup_exp(Exp.rep_id(innermost(exp)), map)) {
  | Some({ ctx, _ }) =>
    Ctx.added(ctx, Builtins.ctx_init(Some(Int)))
    |> List.iter(
         ~f=
           fun
           | Ctx.VarEntry({ typ, _ }) =>
             check_type("context entry", ctx, typ)
           | TVarEntry(_)
           | ConstructorEntry(_)
           | LivelitEntry(_) => (),
       )
  | None => QCheck.Test.fail_reportf("no info of the result")
  };
};

/* What running it shows, at the end and at each step on the way. A running
   program has the values themselves, and shows them (docs/modules.md), so a
   constructor may be seen, but no type: every definition has `Float` in it. */
let check_running = (elab: Exp.t): unit => {
  let shows = shows(~secrets=["Float"]);
  shows("result", shown_outside(Test_Evaluator_Prelude.evaluate(elab)));
  let rec go = (n, e) => {
    shows("step " ++ string_of_int(n), shown_outside(e));
    if (n < 60) {
      Option.iter(Test_Evaluator_Prelude.single_step(e), ~f=go(n + 1));
    };
  };
  go(0, elab);
};

let secret_program = (rs): (program, list(string)) => (
  random_program(~slip=Some(12), rs),
  pick([[], ["A"], ["A", "B"], ["P", "R"], ["A", "B", "P", "R"]], rs),
);
let print_secret = ((p, shadowed)) =>
  print(~first=false, ~literal=secret, ~shadowed, p);

let hides = (~count) =>
  QCheck_alcotest.to_alcotest(
    QCheck.Test.make(
      ~name="A hidden type's definition is seen nowhere outside its module",
      ~count,
      QCheck.make(secret_program, ~print=print_secret),
      p => {
        let exp = parse(print_secret(p));
        let (map, elab) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        check_statics(exp, map);
        check_running(elab);
        true;
      },
    ),
  );

/* A tag as in `A~077` without the id of the binder, which changes. */
let without_site = (shown: string): string =>
  String.split(shown, ~on='~')
  |> List.mapi(~f=(i, part) =>
       i == 0
         ? part
         : String.lstrip(part, ~drop=c =>
             Char.is_digit(c) || Char.is_alpha(c) && Char.is_lowercase(c)
           )
     )
  |> String.concat(~sep="~");

/* A program, the type of what it ends in, as shown there, and its result. */
let shown_where_hidden =
  Alcotest.test_case(
    "A hidden type shows by its path, and in a result by its name", `Quick, () =>
    List.iter(
      [
        (
          "module A : { type T; let f : T -> T } = { type T = Float; let f = fun x -> x } in A.f(true : ?)",
          "A.T",
          "true:T",
        ),
        /* An alias of an alias of the same module. */
        (
          "module A : { type T; let f : T -> T } = { type P = Float; type T = P; let f = fun x -> x } in A.f(true : ?)",
          "A.T",
          "true:T",
        ),
        /* Its parts have no name. */
        (
          "module A : { type T; let f : T -> T } = { type T = (Int, Float); let f = fun (x : T) -> let (a, b) = x in x } in A.f((1, true) : ?)",
          "A.T",
          "(1, true:?)",
        ),
        /* In a nested module, and under the name of another. */
        (
          "module P = { module A : { type T; let f : T -> T } = { type T = Float; let f = fun x -> x } } in module B = P.A in (P.A.f(true : ?), B.f(false : ?))",
          "(P.A.T, B.T)",
          "(true:T, false:T)",
        ),
        /* What `A` means there is another module. */
        (
          "module A : { type T; let f : T -> T } = { type T = Float; let f = fun x -> x } in let y = A.f(true : ?) in module A = { let z = 1 } in y",
          "A~.T",
          "true:T",
        ),
        /* A recursive type with a parameter. */
        (
          "module A : { type T(a); let x : T(Int); let f : T(Int) -> Int } = { type T(a) = + N + L(a, T(a)); let x = L(1, N); let f = fun (l : T(Int)) -> case l | N => 0 | L(n, _) => n end } in (A.x, A.f(A.x))",
          "(A.T(Int), Int)",
          "(L(1, N), 1)",
        ),
      ],
      ~f=((source, type_, result)) => {
        let exp = parse(source);
        let (map, elab) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        switch (Statics.Map.lookup_exp(Exp.rep_id(innermost(exp)), map)) {
        | Some({ ctx, syn_ty, _ }) =>
          Alcotest.(check(string))(
            "type in " ++ source,
            type_,
            ErrorPrint.Print.typ(~ctx, syn_ty) |> without_site,
          )
        | None => Alcotest.fail("no info of the end of " ++ source)
        };
        Alcotest.(check(string))(
          "result of " ++ source,
          result,
          Test_Evaluator_Prelude.printed_with_ascriptions(
            Test_Evaluator_Prelude.evaluate(elab),
          ),
        );
      },
    )
  );

let tests = (
  "Evaluator.HiddenTypes",
  [
    hides(~count=15),
    shown_where_hidden,
    property(
      ~name="Another name for a module changes no type and no result",
      ~count=60,
      ~slip=Some(25),
      p => {
        let (one, other) = (
          read(print(~first=true, p)),
          read(print(~first=false, p)),
        );
        let same = (what, l, r) =>
          String.equal(l, r)
          || QCheck.Test.fail_reportf("%s: %s and %s", what, l, r);
        same("type", one.ty, other.ty)
        && same(
             "number of marks",
             string_of_int(List.length(one.marks)),
             string_of_int(List.length(other.marks)),
           )
        && Option.equal(
             equal_value,
             value_of_exp(Lazy.force(one.value)),
             value_of_exp(Lazy.force(other.value)),
           )
        || QCheck.Test.fail_reportf(
             "values: %s and %s",
             shown(Lazy.force(one.value)),
             shown(Lazy.force(other.value)),
           );
      },
    ),
    property(
      ~name="A hidden type is only itself",
      ~count=100,
      ~slip=Some(12),
      p => {
        let { marks, _ } = read(print(~first=false, p));
        switch (type_of_program(p), marks) {
        | (Some(_), [])
        | (None, [_, ..._]) => true
        | (Some(_), [mark, ..._]) =>
          QCheck.Test.fail_reportf(
            "a mark on a right program: %s",
            Mark.show(mark),
          )
        | (None, []) =>
          QCheck.Test.fail_reportf("no mark on a wrong program")
        };
      },
    ),
    property(
      ~name="A program without marks ends in a value or a failed cast",
      ~count=100,
      ~slip=None,
      p => {
        let { marks, value, _ } = read(print(~first=false, p));
        QCheck.assume(List.is_empty(marks));
        let value = Lazy.force(value);
        let (expected, any_failed) = value_of(p);
        switch (value_of_exp(value)) {
        | None => QCheck.Test.fail_reportf("no value: %s", shown(value))
        /* Where a cast fails can differ: Hazel sees that two casts of a
           function do not fit before it is called. */
        | Some(found) =>
          equal_value(found, expected)
          || any_failed
          && has_failed(found)
          || QCheck.Test.fail_reportf("another value: %s", shown(value))
        };
      },
    ),
  ],
);
