open Language;
open Test_Statics_Prelude;

/* Renaming binders through their uses changes no static error. A random
   program is generated once, as a term whose binders each carry two
   names, one for each [side], picked independently: from a small pool,
   so binders shadow each other and types meet bindings of their names
   made later, or apart. Both sides must report the same errors.

   Types and values are bound in one scope, as in a context, but a
   variable names the newest binder of its own sort, so a type and a value
   can share a name: their pools overlap. A type name may be capitalized;
   a value's may not, as an upper-case name in an expression is a
   constructor.

   Aliases and `rec` types may be recursive. A `let` is recursive only
   when it defines a function, as statics reads it.

   Labels are no binders, so they are the same on both sides, though one is
   written like a variable and one like a type.

   Not generated: modules, which modules-ii rewrites, sums and
   constructors, and patterns other than names. */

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
  | Poly(names, typ)
  | Rec(names, typ)
  /* `(x=t1, T=t2)` */
  | Labeled(typ, typ);

type exp =
  | One
  | True
  | Var(names)
  | Asc(exp, typ)
  | If(exp, exp, exp)
  | Ap(exp, exp)
  | TypAp(exp, typ)
  | TypFun(names, exp)
  | Fun(names, typ, exp)
  /* `type a = t in e`: [t] is in [a]'s scope, so the alias may be
     recursive. */
  | Alias(names, typ, exp)
  /* `let x : t = d in e`, with [d] one [defines_let] accepts: [x] is not
     in scope in [d]. */
  | Let(names, typ, exp, exp)
  /* `let f : (t1 -> t2) = fun (x : t1) -> d in e`: [f] is in scope in
     [d]. */
  | LetFun(names, typ, typ, names, exp, exp)
  /* `(x=e1, T=e2)` */
  | Tuple(exp, exp)
  | Dot(exp, string);

/* Whether statics reads `let x : t = e` as recursive for this [e] (with a
   function annotation), as Exp.is_fun does. */
let rec is_fun: exp => bool =
  fun
  | TypFun(_)
  | Fun(_) => true
  | Asc(e, _) => is_fun(e)
  | Tuple(e1, e2) => is_fun(e1) && is_fun(e2)
  | Dot(Tuple(e1, e2), l) => is_fun(String.equal(l, "x") ? e1 : e2)
  | One
  | True
  | Var(_)
  | If(_)
  | Ap(_)
  | TypAp(_)
  | Alias(_)
  | Let(_)
  | LetFun(_)
  | Dot(_) => false;

/* Whether [d] can be a `let`'s definition. A function would make the
   `let` recursive. A variable is left out because `let x = y` makes [x] a
   type alias whenever a type alias named [y] is in scope, as it would be
   for a module [y] (a gap on dev, which modules-ii removes): renaming the
   type changes whether [x] is one. The same goes for `y.x`. */
let defines_let = (d: exp): bool =>
  switch (d) {
  | Var(_)
  | Dot(_) => false
  | d => !is_fun(d)
  };

/* As the text parser reads `e` printed with every compound part in
   parentheses. */
module Print = {
  module AST = MenhirParser.AST;

  let rec typ = (side, t: typ): AST.typ =>
    switch (t) {
    | Int => IntType
    | Bool => BoolType
    | Var(a) => TypVar(on(side, a))
    | Arrow(t1, t2) => ParenTyp(ArrowType(typ(side, t1), typ(side, t2)))
    | Poly(a, t) =>
      ParenTyp(PolyType(VarTPat(on(side, a)), typ(side, t)))
    | Rec(a, t) => ParenTyp(RecType(VarTPat(on(side, a)), typ(side, t)))
    | Labeled(t1, t2) =>
      let entry = (l, t): AST.typ => TupLabelType(LabelType(l), t);
      TupleType([entry("x", typ(side, t1)), entry("T", typ(side, t2))]);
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
    | TypAp(e, t) => ParenExp(TypAp(exp(e), typ(t)))
    | TypFun(a, e) => ParenExp(TypFun(tvar(a), exp(e)))
    | Fun(x, t, e) => ParenExp(fun_(x, t, exp(e)))
    | Alias(a, t, e) => ParenExp(TyAlias(tvar(a), typ(t), exp(e)))
    | Let(x, t, d, e) =>
      ParenExp(Let(AscPat(var(x), typ(t)), exp(d), exp(e)))
    | Tuple(e1, e2) =>
      let entry = (l, e): AST.exp => TupLabel(Label(l), e);
      TupleExp([entry("x", exp(e1)), entry("T", exp(e2))]);
    | Dot(e, l) => ParenExp(Dot(exp(e), Label(l)))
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
  | Value;

let same_sort = (a: sort, b: sort): bool =>
  switch (a, b) {
  | (Type, Type)
  | (Value, Value) => true
  | (Type, Value)
  | (Value, Type) => false
  };

/* The names binders of a sort are picked from. */
let pool =
  fun
  | Type => ["x", "y", "T"]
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
let binder = (counter, sort, rs): bound => {
  let pick = () =>
    if (Gen.int_bound(2, rs) < 2) {
      Gen.oneof_list(pool(sort), rs);
    } else {
      incr(counter);
      "n" ++ string_of_int(counter^);
    };
  let left = pick();
  {
    sort,
    names: {
      left,
      right: pick(),
    },
  };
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
    | bs => Some(Gen.oneof_list(bs, rs))
    };
  };

/* A name of [sort]'s pool that no binder a reference of [sort] can see
   has on that side, or `free`, which nothing binds. */
let unbound = (sort, scope): choice(names) =>
  rs => {
    let seen = seen(sort, scope);
    let free = side =>
      Gen.oneof_list(
        [
          "free",
          ...List.filter(pool(sort), ~f=n =>
               !List.exists(seen, ~f=b => String.equal(on(side, b), n))
             ),
        ],
        rs,
      );
    let left = free(Left);
    Some({
      left,
      right: free(Right),
    });
  };

let rec typ = (counter, scope, fuel, rs): typ => {
  let leaf = Gen.oneof_list([Int, Bool]);
  let sub = (~scope=scope, rs) => typ(counter, scope, fuel / 2, rs);
  let var = rs =>
    Option.map(reference(Type, scope, rs), ~f=(a): typ => Var(a));
  let free = rs =>
    Option.map(unbound(Type, scope, rs), ~f=(a): typ => Var(a));
  let arrow = some(rs => Arrow(sub(rs), sub(rs)));
  let binding = (mk, rs) => {
    let a = binder(counter, Type, rs);
    Some(mk(a.names, sub(~scope=[a, ...scope], rs)));
  };
  let poly = binding((a, t) => Poly(a, t));
  let rec_ = binding((a, t) => Rec(a, t));
  let labeled = some(rs => Labeled(sub(rs), sub(rs)));
  let leaves = [some(leaf), var, var, free];
  pick(
    rs,
    fuel <= 1 ? leaves : leaves @ [arrow, arrow, poly, rec_, labeled],
    ~leaf,
  );
};

/* An expression in [scope]: a function only if [fn], a variable only if
   [var]. A binding's body continues it, so it is not shrunk as a part
   is: chains of bindings are where names are shadowed. */
let rec exp = (counter, scope, fuel, ~fn=true, ~var=true, rs): exp => {
  let leaf = Gen.oneof_list([One, True]);
  let sub = (~scope=scope, ~fn=true, ~var=true, rs) =>
    exp(counter, scope, fuel / 2, ~fn, ~var, rs);
  let typ = (~scope=scope, rs) => typ(counter, scope, fuel / 2, rs);
  let body = (scope, rs) => exp(counter, scope, fuel - 1, rs);
  /* [scope] under [bs], newest first. */
  let under = (bs: list(bound)) => bs @ scope;
  let reference = rs =>
    Option.map(reference(Value, scope, rs), ~f=x => Var(x));
  let free = rs => Option.map(unbound(Value, scope, rs), ~f=x => Var(x));
  let vars = var ? [reference, reference, free] : [];
  let ascribe = some(rs => Asc(sub(~fn, rs), typ(rs)));
  let if_ = some(rs => If(sub(rs), sub(rs), sub(rs)));
  let ap = some(rs => Ap(sub(rs), sub(rs)));
  let typ_ap = some(rs => TypAp(sub(rs), typ(rs)));
  let label = Gen.oneof_list(["x", "T"]);
  let tuple = some(rs => Tuple(sub(~fn, rs), sub(~fn, rs)));
  let dot = some(rs => Dot(sub(rs), label(rs)));
  /* one that has the field */
  let field =
    some(rs => {
      let entry = sub(~fn, ~var);
      Dot(Tuple(entry(rs), entry(rs)), label(rs));
    });
  let typfun =
    some(rs => {
      let a = binder(counter, Type, rs);
      TypFun(a.names, body(under([a]), rs));
    });
  let fun_ =
    some(rs => {
      let (x, t) = (binder(counter, Value, rs), typ(rs));
      Fun(x.names, t, body(under([x]), rs));
    });
  let alias =
    some(rs => {
      let a = binder(counter, Type, rs);
      let t = typ(~scope=under([a]), rs);
      Alias(a.names, t, body(under([a]), rs));
    });
  let let_ =
    some(rs => {
      let (x, t) = (binder(counter, Value, rs), typ(rs));
      let d = sub(~fn=false, ~var=false, rs);
      Let(x.names, t, d, body(under([x]), rs));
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
        @ [ascribe, if_, ap, ap, typ_ap, alias, alias, let_, let_, let_fun]
        @ [tuple, field]
        @ (var ? [dot] : [])
        @ (fn ? [typfun, typfun, fun_] : []),
    ~leaf,
  );
};

let program: Gen.t(exp) = rs =>
  exp(ref(0), [], 6 + Gen.int_bound(8, rs), rs);

/* Each shrink replaces a part by a leaf, or a part by a part of it that is
   in the same scope, so references keep naming the same binders. A `let`'s
   definition stays one [defines_let] accepts. */
module Shrink = {
  open QCheck.Iter;

  let rec typ: QCheck.Shrink.t(typ) =
    fun
    | Int => empty
    | Bool
    | Var(_) => return(Int)
    | Arrow(t1, t2) =>
      of_list([Int, t1, t2])
      <+> (typ(t1) >|= (t1 => Arrow(t1, t2)))
      <+> (typ(t2) >|= (t2 => Arrow(t1, t2)))
    | Poly(a, t) => return(Int) <+> (typ(t) >|= (t => Poly(a, t)))
    | Rec(a, t) => return(Int) <+> (typ(t) >|= (t => Rec(a, t)))
    | Labeled(t1, t2) =>
      of_list([Int, t1, t2])
      <+> (typ(t1) >|= (t1 => Labeled(t1, t2)))
      <+> (typ(t2) >|= (t2 => Labeled(t1, t2)));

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
    | TypAp(e, t) =>
      of_list([One, e])
      <+> (exp(e) >|= (e => TypAp(e, t)))
      <+> (typ(t) >|= (t => TypAp(e, t)))
    | TypFun(a, e) => return(One) <+> (exp(e) >|= (e => TypFun(a, e)))
    | Fun(x, t, e) =>
      return(One)
      <+> (typ(t) >|= (t => Fun(x, t, e)))
      <+> (exp(e) >|= (e => Fun(x, t, e)))
    | Alias(a, t, e) =>
      return(One)
      <+> (typ(t) >|= (t => Alias(a, t, e)))
      <+> (exp(e) >|= (e => Alias(a, t, e)))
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
      <+> (exp(e) >|= (e => LetFun(f, t1, t2, x, d, e)))
    | Tuple(e1, e2) =>
      of_list([One, e1, e2])
      <+> (exp(e1) >|= (e1 => Tuple(e1, e2)))
      <+> (exp(e2) >|= (e2 => Tuple(e1, e2)))
    | Dot(e, l) => of_list([One, e]) <+> (exp(e) >|= (e => Dot(e, l)));
};

/* The static errors on a program, each as its kind and the class of the
   term it is on, in a canonical order. */
let errors = (e: Exp.t): list(string) =>
  Id.Map.fold(
    statics(e), ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
    List.map(Info.marks_of(info), ~f=mark =>
      Cls.show(Info.cls_of(info)) ++ ": " ++ Mark.Variants.to_name(mark)
    )
    @ acc
  )
  |> List.sort(~compare=String.compare);

/* About 0.75ms a program, so 8000 take about 6s. It fails on every seed
   tried with either half of the #2478 fix undone: a shadowing type binder
   not renamed, or an unbound name left for a later binding to capture. */
let qcheck_renaming_keeps_errors =
  QCheck.Test.make(
    ~name="Renaming binders through their uses keeps static errors",
    ~count=8000,
    QCheck.make(program, ~shrink=Shrink.exp, ~print=e =>
      "left:  "
      ++ QCheck_Util.show_core_exp(term(Left, e))
      ++ "\nright: "
      ++ QCheck_Util.show_core_exp(term(Right, e))
    ),
    e =>
    List.equal(
      String.equal,
      errors(term(Left, e)),
      errors(term(Right, e)),
    )
  );

let tests = (
  "Statics.AlphaRenaming",
  [QCheck_alcotest.to_alcotest(qcheck_renaming_keeps_errors)],
);
