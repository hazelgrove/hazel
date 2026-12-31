open Language;
open Test_Statics_Prelude;

/* Renaming binders through their uses changes no static error. A random
   program is generated once, as a term whose binders each carry two
   names, one for each [side], picked independently: from a small pool,
   so binders shadow each other and types meet bindings of their names
   made later, or apart. Both sides must report the same errors.

   Types, values and facts are bound in one scope, as in a context, but a
   variable names the newest binder of its own sort, so a type and a value
   can share a name: their pools overlap. A type name may be capitalized;
   a value's may not, as an upper-case name in an expression is a
   constructor. Facts have no references in expressions.

   Aliases and `rec` types may be recursive. A `let` is recursive only
   when it defines a function, as statics reads it.

   Not generated: modules, which modules-ii rewrites, sums and
   constructors, and patterns other than names.

   Not drawn from `Programs`, which has no two names for a binder and no
   unbound type name: it does not show one that a later binding captures
   (#2478). */

type side =
  | Left
  | Right;

/* A name on each side. A binder's names are picked on each side on their
   own. A reference has its binder's names. An unbound name has, on each
   side, a name nothing binds there. */
type names = {
  left: string,
  right: string,
};

let on = (side, n: names): string =>
  switch (side) {
  | Left => n.left
  | Right => n.right
  };

type typ =
  | Int
  | Bool
  | Var(names)
  | Arrow(typ, typ)
  | Poly(list(names), typ)
  | TypAbs(list(names), typ)
  | TypParamAp(typ, list(typ))
  | Rec(names, typ);

type exp =
  | One
  | True
  | Var(names)
  | Asc(exp, typ)
  | If(exp, exp, exp)
  | Ap(exp, exp)
  | TypAp(exp, list(typ))
  | TypFun(list(names), exp)
  | Fun(names, typ, exp)
  /* `type a(p1, …) = t in e`: [t] is in [a] and [p1, …]'s scope, so the
     alias may be recursive. */
  | Alias(names, list(names), typ, exp)
  /* `let x : t = d in e`, with [d] one [defines_let] accepts: [x] is not
     in scope in [d]. */
  | Let(names, typ, exp, exp)
  | Theorem(names, exp, exp)
  /* `let f : (t1 -> t2) = fun (x : t1) -> d in e`: [f] is in scope in
     [d]. */
  | LetFun(names, typ, typ, names, exp, exp);

/* Whether statics reads `let x : t = e` as recursive for this [e] (with a
   function annotation), as Exp.is_fun does. */
let rec is_fun: exp => bool =
  fun
  | TypFun(_)
  | Fun(_) => true
  | Asc(e, _) => is_fun(e)
  | One
  | True
  | Var(_)
  | If(_)
  | Ap(_)
  | TypAp(_)
  | Alias(_)
  | Let(_)
  | Theorem(_)
  | LetFun(_) => false;

/* Whether [d] can be a `let`'s definition. A function would make the
   `let` recursive. A variable is left out because `let x = y` makes [x] a
   type alias whenever a type alias named [y] is in scope, as it would be
   for a module [y] (a gap on dev, which modules-ii removes): renaming the
   type changes whether [x] is one. */
let defines_let = (d: exp): bool =>
  switch (d) {
  | Var(_) => false
  | d => !is_fun(d)
  };

/* As the text parser reads `e` printed with every compound part in
   parentheses. */
module Print = {
  module AST = MenhirParser.AST;

  let tpat_of = (side, bs: list(names)): AST.tpat =>
    switch (bs) {
    | [b] => VarTPat(on(side, b))
    /* Any other number of binders is written as a tuple. */
    | bs => TupleTPat(List.map(bs, ~f=b => AST.VarTPat(on(side, b))))
    };

  let rec typ = (side, t: typ): AST.typ =>
    switch (t) {
    | Int => IntType
    | Bool => BoolType
    | Var(a) => TypVar(on(side, a))
    | Arrow(t1, t2) => ParenTyp(ArrowType(typ(side, t1), typ(side, t2)))
    | Poly(bs, t) => ParenTyp(PolyType(tpat_of(side, bs), typ(side, t)))
    | TypAbs(bs, t) =>
      ParenTyp(TypAbsType(tpat_of(side, bs), typ(side, t)))
    | TypParamAp(t, args) =>
      ParenTyp(TypParamAp(typ(side, t), typ_arg(side, args)))
    | Rec(a, t) => ParenTyp(RecType(VarTPat(on(side, a)), typ(side, t)))
    }
  and typ_arg = (side, ts: list(typ)): AST.typ =>
    switch (ts) {
    | [t] => typ(side, t)
    /* Any other number of arguments is written as a tuple. */
    | ts => TypTuple(List.map(ts, ~f=typ(side)))
    };

  let rec exp = (side, e: exp): AST.exp => {
    let (exp, typ) = (exp(side), typ(side));
    let var = x => AST.VarPat(on(side, x));
    let tvar = a => AST.VarTPat(on(side, a));
    let fun_ = (x, t, e) =>
      AST.Fun(ParenPat(AscPat(var(x), typ(t))), e, None);
    switch (e) {
    | One => Atom(Int(Bigint.of_int(1)))
    | True => Atom(Bool(true))
    | Var(x) => Var(on(side, x))
    | Asc(e, t) => ParenExp(Asc(exp(e), typ(t)))
    | If(c, e1, e2) => ParenExp(If(exp(c), exp(e1), exp(e2)))
    | Ap(e1, e2) => ParenExp(ApExp(exp(e1), exp(e2)))
    | TypAp(e, args) => ParenExp(TypAp(exp(e), typ_arg(side, args)))
    | TypFun(bs, e) => ParenExp(TypFun(tpat_of(side, bs), exp(e)))
    | Fun(x, t, e) => ParenExp(fun_(x, t, exp(e)))
    | Alias(a, [], t, e) => ParenExp(TyAlias(tvar(a), typ(t), exp(e)))
    | Alias(a, ps, t, e) =>
      ParenExp(
        TyAlias(
          ParamTPat(on(side, a), List.map(ps, ~f=tvar)),
          typ(t),
          exp(e),
        ),
      )
    | Theorem(x, d, e) => ParenExp(Theorem(var(x), exp(d), exp(e)))
    | Let(x, t, d, e) =>
      ParenExp(Let(AscPat(var(x), typ(t)), exp(d), exp(e)))
    | LetFun(f, t1, t2, x, d, e) =>
      ParenExp(
        Let(
          AscPat(var(f), ParenTyp(ArrowType(typ(t1), typ(t2)))),
          fun_(x, t1, exp(d)),
          exp(e),
        ),
      )
    };
  };
};

/* [e] as written on [side]. */
let term = (side, e: exp): Exp.t =>
  Print.exp(side, e)
  |> MenhirParser.Conversion.Exp.of_menhir_ast
  |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh());

/* What a binder binds. */
type sort =
  | Type
  | Value
  | Fact;

let same_sort = (a: sort, b: sort): bool => Poly.equal(a, b);

/* The names binders of a sort are picked from. */
let pool =
  fun
  | Type => ["x", "y", "T"]
  | Fact
  | Value => ["x", "y"];

/* A binder in scope. */
type bound = {
  sort,
  names,
};

/* The binders in scope, newest first, as a context lists its entries. */
type scope = list(bound);

/* The binders a reference of [sort] can name, newest first. A type
   variable names the newest type of its name, and an expression variable
   the newest value: a binder of one sort hides none of the other. */
let seen = (sort, scope: scope): list(names) =>
  List.filter_map(scope, ~f=b =>
    same_sort(b.sort, sort) ? Some(b.names) : None
  );

module Gen = QCheck.Gen;

/* A generator that may not apply where it is asked, as a reference with
   nothing to name. */
type choice('a) = Stdlib.Random.State.t => option('a);

/* One of [choices], or [leaf] where the one picked does not apply. */
let pick = (rs, choices: list(choice('a)), ~leaf: Gen.t('a)): 'a =>
  switch (Gen.oneof_list(choices, rs, rs)) {
  | Some(a) => a
  | None => leaf(rs)
  };

let some = (g: Gen.t('a)): choice('a) => rs => Some(g(rs));

/* A binder of [sort], named on each side from its pool two times in
   three, else apart. [counter] numbers the names apart. */
let binder_avoiding = (counter, sort, ~avoid_left, ~avoid_right, rs): bound => {
  let pick = avoid => {
    let avail =
      List.filter(pool(sort), ~f=n =>
        !List.mem(avoid, n, ~equal=String.equal)
      );
    if (!List.is_empty(avail) && Gen.int_bound(2, rs) < 2) {
      Gen.oneof_list(avail, rs);
    } else {
      incr(counter);
      "n" ++ string_of_int(counter^);
    };
  };
  let left = pick(avoid_left);
  {
    sort,
    names: {
      left,
      right: pick(avoid_right),
    },
  };
};

let binder = (counter, sort, rs): bound =>
  binder_avoiding(counter, sort, ~avoid_left=[], ~avoid_right=[], rs);

/* [n] binders of [sort] with distinct names on each side, so a multi-binder
   list (`poly a, b`, `type T(a, b)`) never gets a DuplicateVar error on one
   side alone. */
let binders = (counter, sort, n, rs): list(bound) => {
  let rec go = (k, avoid_left, avoid_right, acc) =>
    if (k <= 0) {
      List.rev(acc);
    } else {
      let b = binder_avoiding(counter, sort, ~avoid_left, ~avoid_right, rs);
      go(
        k - 1,
        [b.names.left, ...avoid_left],
        [b.names.right, ...avoid_right],
        [b, ...acc],
      );
    };
  go(n, [], [], []);
};

/* A reference of [sort] to a binder in [scope] that no newer binder it
   can see shares a name with, on either side, so it names the same
   binder on both. */
let reference = (sort, scope): choice(names) =>
  rs => {
    let seen = seen(sort, scope);
    switch (
      List.filteri(seen, ~f=(i, b) =>
        !
          List.exists(List.take(seen, i), ~f=newer =>
            String.equal(newer.left, b.left)
            || String.equal(newer.right, b.right)
          )
      )
    ) {
    | [] => None
    /* Every other list is non-empty, which is all `oneof_list` needs. */
    | bs => Some(Gen.oneof_list(bs, rs))
    };
  };

/* Lowercase free type names may bind implicitly throughout a definition.
   Keep them distinct from explicit binders and identical across sides.
   Uppercase T stays free, so it can still meet a later binder of its name. */
let unbound = (sort, scope): choice(names) =>
  rs => {
    let seen = seen(sort, scope);
    let available = (side, n) =>
      !List.exists(seen, ~f=b => String.equal(on(side, b), n));
    switch (sort) {
    | Fact => None
    | Type =>
      let pool = ["free", "a", "b"];
      let pool =
        available(Left, "T") && available(Right, "T")
          ? ["T", ...pool] : pool;
      let name = Gen.oneof_list(pool, rs);
      Some({
        left: name,
        right: name,
      });
    | Value =>
      let pick = side =>
        Gen.oneof_list(
          ["free", ...List.filter(pool(Value), ~f=available(side))],
          rs,
        );
      let left = pick(Left);
      Some({
        left,
        right: pick(Right),
      });
    };
  };

/* With [closed], no unbound names, and no functions that name themselves:
   whether a `let` is recursive depends on types, so equality, which reads
   syntax, does not scope a function's name over its own definition. */
let rec typ = (~closed, counter, scope, fuel, rs): typ => {
  let leaf = Gen.oneof_list([Int, Bool]);
  let sub = (~scope=scope, rs) => typ(~closed, counter, scope, fuel / 2, rs);
  let var = rs =>
    Option.map(reference(Type, scope, rs), ~f=(a): typ => Var(a));
  let free = rs =>
    Option.map(unbound(Type, scope, rs), ~f=(a): typ => Var(a));
  let arrow = some(rs => Arrow(sub(rs), sub(rs)));
  let multi_binding = (~poly, mk, rs) => {
    let bs = binders(counter, Type, 1 + Gen.int_bound(1, rs), rs);
    /* An expected poly also binds its names in an implicit typfun in the
       checked expression, outside this type's lexical scope. Give poly
       binders a separate pool so that insertion cannot capture an
       expression's type references on just one side. */
    let bs =
      poly
        ? List.map(bs, ~f=b =>
            {
              ...b,
              names: {
                left: "p" ++ b.names.left,
                right: "p" ++ b.names.right,
              },
            }
          )
        : bs;
    let ns = List.map(bs, ~f=b => b.names);
    Some(mk(ns, sub(~scope=List.rev(bs) @ scope, rs)));
  };
  let poly = multi_binding(~poly=true, (bs, t) => Poly(bs, t));
  let typ_abs = multi_binding(~poly=false, (bs, t) => TypAbs(bs, t));
  let typ_param_ap =
    some(rs => {
      let callee = sub(rs);
      let args = List.init(1 + Gen.int_bound(1, rs), ~f=_ => sub(rs));
      TypParamAp(callee, args);
    });
  let rec_ = rs => {
    let a = binder(counter, Type, rs);
    Some(Rec(a.names, sub(~scope=[a, ...scope], rs)));
  };
  let leaves = [some(leaf), var, var, ...closed ? [] : [free]];
  pick(
    rs,
    fuel <= 1
      ? leaves : leaves @ [arrow, arrow, poly, typ_abs, typ_param_ap, rec_],
    ~leaf,
  );
};

/* An expression in [scope]: a function only if [fn], a variable only if
   [var]. A binding's body continues it, so it is not shrunk as a part
   is: chains of bindings are where names are shadowed. */
let rec exp = (~closed, counter, scope, fuel, ~fn=true, ~var=true, rs): exp => {
  let leaf = Gen.oneof_list([One, True]);
  let sub = (~scope=scope, ~fn=true, ~var=true, rs) =>
    exp(~closed, counter, scope, fuel / 2, ~fn, ~var, rs);
  let typ = (~scope=scope, rs) => typ(~closed, counter, scope, fuel / 2, rs);
  let body = (scope, rs) => exp(~closed, counter, scope, fuel - 1, rs);
  /* [scope] under [bs], newest first. */
  let under = (bs: list(bound)) => bs @ scope;
  let reference = rs =>
    Option.map(reference(Value, scope, rs), ~f=x => Var(x));
  let free = rs => Option.map(unbound(Value, scope, rs), ~f=x => Var(x));
  let vars = var ? [reference, reference, ...closed ? [] : [free]] : [];
  let ascribe = some(rs => Asc(sub(~fn, rs), typ(rs)));
  let if_ = some(rs => If(sub(rs), sub(rs), sub(rs)));
  let ap = some(rs => Ap(sub(rs), sub(rs)));
  let typ_ap =
    some(rs => {
      let e = sub(rs);
      let args = List.init(1 + Gen.int_bound(1, rs), ~f=_ => typ(rs));
      TypAp(e, args);
    });
  let typfun =
    some(rs => {
      let bs = binders(counter, Type, 1 + Gen.int_bound(1, rs), rs);
      let ns = List.map(bs, ~f=b => b.names);
      TypFun(ns, body(under(List.rev(bs)), rs));
    });
  let fun_ =
    some(rs => {
      let (x, t) = (binder(counter, Value, rs), typ(rs));
      Fun(x.names, t, body(under([x]), rs));
    });
  let alias =
    some(rs => {
      let a = binder(counter, Type, rs);
      let ps = binders(counter, Type, Gen.int_bound(2, rs), rs);
      let pns = List.map(ps, ~f=b => b.names);
      let t = typ(~scope=under(List.rev(ps) @ [a]), rs);
      Alias(a.names, pns, t, body(under([a]), rs));
    });
  let let_ =
    some(rs => {
      let (x, t) = (binder(counter, Value, rs), typ(rs));
      let d = sub(~fn=false, ~var=false, rs);
      Let(x.names, t, d, body(under([x]), rs));
    });
  let theorem =
    some(rs => {
      let h = binder(counter, Fact, rs);
      /* Static errors must survive a change of fact name too. For semantic
         equality keep it fixed: the prover sees a rule by that name. */
      let h =
        closed
          ? {
            ...h,
            names: {
              ...h.names,
              right: h.names.left,
            },
          }
          : h;
      Theorem(h.names, sub(rs), body(under([h]), rs));
    });
  let let_fun =
    some(rs => {
      let (f, x) = (
        binder(counter, Value, rs),
        binder(counter, Value, rs),
      );
      let (t1, t2) = (typ(rs), typ(rs));
      let d = sub(~scope=under([x, f]), rs);
      LetFun(f.names, t1, t2, x.names, d, body(under([f]), rs));
    });
  pick(
    rs,
    fuel <= 1
      ? [some(leaf), ...vars]
      : List.take(vars, 1)
        @ [ascribe, if_, ap, ap, typ_ap, alias, alias, let_, let_, theorem]
        @ (closed ? [] : [let_fun])
        @ (fn ? [typfun, typfun, fun_] : []),
    ~leaf,
  );
};

let program = (~closed): Gen.t(exp) =>
  rs => exp(~closed, ref(0), [], 6 + Gen.int_bound(8, rs), rs);

/* Each shrink replaces a part by a leaf, or a part by a part of it that is
   in the same scope, so references keep naming the same binders. A `let`'s
   definition stays one [defines_let] accepts. */
module Shrink = {
  open QCheck.Iter;

  let rec shrink_nonempty = (s: QCheck.Shrink.t('a), xs: list('a)) =>
    switch (xs) {
    | [] => empty
    | [x] => s(x) >|= (x => [x])
    | [x, ...rest] =>
      return(rest)
      <+> (s(x) >|= (x => [x, ...rest]))
      <+> (shrink_nonempty(s, rest) >|= (rest => [x, ...rest]))
    };

  let rec typ: QCheck.Shrink.t(typ) =
    fun
    | Int => empty
    | Bool
    | Var(_) => return(Int)
    | Arrow(t1, t2) =>
      of_list([Int, t1, t2])
      <+> (typ(t1) >|= (t1 => Arrow(t1, t2)))
      <+> (typ(t2) >|= (t2 => Arrow(t1, t2)))
    | Poly(bs, t) => return(Int) <+> (typ(t) >|= (t => Poly(bs, t)))
    | TypAbs(bs, t) => return(Int) <+> (typ(t) >|= (t => TypAbs(bs, t)))
    | TypParamAp(t, args) =>
      of_list([Int, t, ...args])
      <+> (typ(t) >|= (t => TypParamAp(t, args)))
      <+> (shrink_nonempty(typ, args) >|= (args => TypParamAp(t, args)))
    | Rec(a, t) => return(Int) <+> (typ(t) >|= (t => Rec(a, t)));

  let rec exp: QCheck.Shrink.t(exp) =
    fun
    | One => empty
    | True
    | Var(_) => return(One)
    | Asc(e, t) =>
      of_list([One, e])
      <+> (exp(e) >|= (e => Asc(e, t)))
      <+> (typ(t) >|= (t => Asc(e, t)))
    | If(c, e1, e2) =>
      of_list([One, c, e1, e2])
      <+> (exp(c) >|= (c => If(c, e1, e2)))
      <+> (exp(e1) >|= (e1 => If(c, e1, e2)))
      <+> (exp(e2) >|= (e2 => If(c, e1, e2)))
    | Ap(e1, e2) =>
      of_list([One, e1, e2])
      <+> (exp(e1) >|= (e1 => Ap(e1, e2)))
      <+> (exp(e2) >|= (e2 => Ap(e1, e2)))
    | TypAp(e, args) =>
      of_list([One, e])
      <+> (exp(e) >|= (e => TypAp(e, args)))
      <+> (shrink_nonempty(typ, args) >|= (args => TypAp(e, args)))
    | TypFun(bs, e) => return(One) <+> (exp(e) >|= (e => TypFun(bs, e)))
    | Fun(x, t, e) =>
      return(One)
      <+> (typ(t) >|= (t => Fun(x, t, e)))
      <+> (exp(e) >|= (e => Fun(x, t, e)))
    | Alias(a, ps, t, e) =>
      return(One)
      <+> (typ(t) >|= (t => Alias(a, ps, t, e)))
      <+> (exp(e) >|= (e => Alias(a, ps, t, e)))
    | Theorem(h, d, e) =>
      of_list([One, d, e])
      <+> (exp(d) >|= (d => Theorem(h, d, e)))
      <+> (exp(e) >|= (e => Theorem(h, d, e)))
    | Let(x, t, d, e) =>
      of_list([One, d])
      <+> (typ(t) >|= (t => Let(x, t, d, e)))
      <+> (filter(defines_let, exp(d)) >|= (d => Let(x, t, d, e)))
      <+> (exp(e) >|= (e => Let(x, t, d, e)))
    | LetFun(f, t1, t2, x, d, e) =>
      return(One)
      <+> (typ(t1) >|= (t1 => LetFun(f, t1, t2, x, d, e)))
      <+> (typ(t2) >|= (t2 => LetFun(f, t1, t2, x, d, e)))
      <+> (exp(d) >|= (d => LetFun(f, t1, t2, x, d, e)))
      <+> (exp(e) >|= (e => LetFun(f, t1, t2, x, d, e)));
};

/* The static errors on a program, each as its kind and the class of the
   term it is on, in a canonical order. */
let errors_in = (map: Statics.Map.t): list(string) =>
  Id.Map.fold(map, ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
    List.map(Info.marks_of(info), ~f=mark =>
      Cls.show(Info.cls_of(info)) ++ ": " ++ Mark.Variants.to_name(mark)
    )
    @ acc
  )
  |> List.sort(~compare=String.compare);
let errors = (e: Exp.t): list(string) => errors_in(statics(e));

let arb_program = (~closed) =>
  QCheck.make(program(~closed), ~shrink=Shrink.exp, ~print=e =>
    "left:  "
    ++ QCheck_Util.show_core_exp(term(Left, e))
    ++ "\nright: "
    ++ QCheck_Util.show_core_exp(term(Right, e))
  );

/* Both halves of #2478 can change the errors. A shadowing type binder
   may go unrenamed, or a later binding may capture an unbound name. */
let qcheck_renaming_keeps_errors =
  QuickAndSlow.law(
    ~count=8000,
    "Renaming binders through their uses keeps static errors",
    arb_program(~closed=false),
    e =>
    List.equal(
      String.equal,
      errors(term(Left, e)),
      errors(term(Right, e)),
    )
  );

/* The two sides of a closed program differ only in the names of its
   binders, so they are one program up to renaming. */
let qcheck_renaming_keeps_equality =
  QuickAndSlow.law(
    ~quick=1000,
    ~count=4000,
    "Programs that differ in their binders' names are equal",
    arb_program(~closed=true),
    e => {
      let (left, right) = (term(Left, e), term(Right, e));
      Equality.semantic.exp(left, right)
      && Equality.semantic.exp(right, left);
    },
  );

let tests = (
  "Statics.AlphaRenaming",
  qcheck_renaming_keeps_errors @ qcheck_renaming_keeps_equality,
);
