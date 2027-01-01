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
   possible constructor. In an expression the newest module or constructor
   of that name wins. In a type the root of `m.T` names the newest value
   of its name, independently of type and constructor bindings.
   Facts have no references in expressions.

   Aliases and `rec` types may be recursive. A `let` is recursive only
   when it defines a function, as statics reads it.

   A module's members keep their labels on both sides and shadow names
   inside the module. The generator draws value and module labels from a
   separate pool. Binding a module always binds the whole module, even in
   `let x = { let x = 1 } in x.x`, which returns 1. Type labels share the
   pool with type variables. A missing reference can name the module
   being defined. Draw that case on both sides together, just like a
   reference to a binder, without putting the module in its own scope.

   Constructors are not renamed: a sum's are named the same on both sides.
   An alias whose definition is a sum, or names one, brings them into
   scope, where a capitalized name in an expression is the newest value
   or constructor of its name, so one may hide a module named like it on
   one side only. A constructor no binding has is read against the type
   it is analyzed at.

   Signatures use fixed member labels outside the binder-name pools.
   Not generated: patterns other than names. */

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
  /* `m.P.T`: a type member of a module, through its module members. */
  | Path(names, list(string))
  | Signature(typ)
  | Arrow(typ, typ)
  | Poly(list(names), typ)
  | TypAbs(list(names), typ)
  | TypParamAp(typ, list(typ))
  | Rec(names, typ)
  /* `+ A + B(t)`: its constructors, each with an argument or none. */
  | Sum(list((string, option(typ))));

type exp =
  | One
  | True
  | Var(names)
  | Ctr(string)
  /* `m.P.p`: a value member of a module, through its module members. */
  | Path(names, list(string))
  | Asc(exp, typ)
  | If(exp, exp, exp)
  | Ap(exp, exp)
  | TypAp(exp, list(typ))
  | TypFun(list(names), exp)
  | Fun(names, typ, exp)
  /* `type a(p1, …) = t in e`: [t] is in [a] and [p1, …]'s scope, so the
     alias may be recursive. */
  | Alias(names, list(names), typ, exp)
  /* `let x : t = d in e`: [d] is not a function, so [x] is not in scope
     in it. */
  | Let(names, typ, exp, exp)
  | Theorem(names, exp, exp)
  /* `let f : (t1 -> t2) = fun (x : t1) -> d in e`: [f] is in scope in
     [d]. */
  | LetFun(names, typ, typ, names, exp, exp)
  /* `module m = { items } in e`, or `let m = { items } in e` if not
     [by_module]. */
  | Module(names, bool, list(item), exp)
  /* `module n = m in e`, or `let n = m in e`, for a module [m]. */
  | Rebind(names, bool, names, exp)
and item =
  /* `type l = t`: as an alias, [t] is in [l]'s scope. */
  | TypeItem(string, typ)
  /* `let l : t = d`, where [d] is not a function. */
  | LetItem(string, typ, exp)
  | ModuleItem(string, list(item));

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
  | Ctr(_)
  | Path(_)
  | If(_)
  | Ap(_)
  | TypAp(_)
  | Alias(_)
  | Let(_)
  | Theorem(_)
  | LetFun(_)
  | Module(_)
  | Rebind(_) => false;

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
    | Path(m, path) =>
      ParenTyp(
        List.fold(path, ~init=AST.TypVar(on(side, m)), ~f=(t, l) =>
          ModuleProjection(t, LabelType(l))
        ),
      )
    | Signature(t) =>
      Sig([
        SigItemType(VarTPat("Entry"), ArrayType(TypVar("More"))),
        SigItemType(
          VarTPat("More"),
          ArrowType(TypVar("Element"), TypVar("Entry")),
        ),
        SigItemType(VarTPat("Element"), typ(side, t)),
        SigItemLet(AscPat(VarPat("p"), TypVar("Element"))),
        SigItemModule(
          AscMPat(
            VarMPat("Q"),
            Sig([
              SigItemType(VarTPat("Inner"), TypVar("Element")),
              SigItemLet(AscPat(VarPat("q"), TypVar("Inner"))),
            ]),
          ),
        ),
      ])
    | Arrow(t1, t2) => ParenTyp(ArrowType(typ(side, t1), typ(side, t2)))
    | Poly(bs, t) => ParenTyp(PolyType(tpat_of(side, bs), typ(side, t)))
    | TypAbs(bs, t) =>
      ParenTyp(TypAbsType(tpat_of(side, bs), typ(side, t)))
    | TypParamAp(t, args) =>
      ParenTyp(TypParamAp(typ(side, t), typ_arg(side, args)))
    | Rec(a, t) => ParenTyp(RecType(VarTPat(on(side, a)), typ(side, t)))
    /* Print the sum directly, as in an alias declaration. */
    | Sum(vs) =>
      SumTyp(
        List.map(vs, ~f=((c, arg)) =>
          AST.Variant(c, Option.map(arg, ~f=typ(side)))
        ),
      )
    }
  and typ_arg = (side, ts: list(typ)): AST.typ =>
    switch (ts) {
    | [t] => typ(side, t)
    /* Any other number of arguments is written as a tuple. */
    | ts => TypTuple(List.map(ts, ~f=typ(side)))
    };

  /* A name in an expression: a capitalized one parses as a constructor. */
  let name = (x: string): AST.exp =>
    switch (x.[0]) {
    | 'A' .. 'Z' => Constructor(x, None)
    | _ => Var(x)
    };

  let rec exp = (side, e: exp): AST.exp => {
    let (exp, typ) = (exp(side), typ(side));
    let var = x => AST.VarPat(on(side, x));
    let tvar = a => AST.VarTPat(on(side, a));
    let fun_ = (x, t, e) =>
      AST.Fun(ParenPat(AscPat(var(x), typ(t))), e, None);
    let bind = (by_module, x, def, e) =>
      by_module
        ? AST.ModuleExp(VarMPat(on(side, x)), def, e)
        : Let(var(x), def, e);
    switch (e) {
    | One => Atom(Int(Bigint.of_int(1)))
    | True => Atom(Bool(true))
    | Var(x) => name(on(side, x))
    | Ctr(c) => Constructor(c, None)
    | Path(m, path) =>
      ParenExp(
        List.fold(path, ~init=name(on(side, m)), ~f=(e, l) =>
          Dot(e, Var(l))
        ),
      )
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
    | Module(m, by_module, items, e) =>
      ParenExp(bind(by_module, m, module_(side, items), exp(e)))
    | Rebind(n, by_module, m, e) =>
      ParenExp(bind(by_module, n, name(on(side, m)), exp(e)))
    };
  }
  and module_ = (side, items): AST.exp =>
    Module(
      List.map(items, ~f=(item): AST.mod_item =>
        switch (item) {
        | TypeItem(l, t) => ModItemType(VarTPat(l), typ(side, t))
        | LetItem(l, t, d) =>
          ModItemLet(AscPat(VarPat(l), typ(side, t)), exp(side, d))
        | ModuleItem(l, items) =>
          ModItemModule(VarMPat(l), module_(side, items))
        }
      ),
    );
};

/* [e] as written on [side]. */
let term = (side, e: exp): Exp.t =>
  Print.exp(side, e)
  |> MenhirParser.Conversion.Exp.of_menhir_ast
  |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh());

/* A module's labels: its type members, each with the constructors an
   alias of it brings into scope, its value members and its modules. */
type members = {
  types: list((string, list(string))),
  values: list(string),
  modules: list((string, members)),
};

/* What a binder binds: a type, with the constructors an alias of it
   brings into scope; a value, which is a module if it has members; or a
   constructor. */
type sort =
  | Type(list(string))
  | Value(option(members))
  | Ctor
  | Fact;

let same_sort = (a: sort, b: sort): bool =>
  switch (a, b) {
  | (Type(_), Type(_))
  | (Value(_), Value(_))
  | (Fact, Fact)
  | (Ctor, Ctor) => true
  | (Fact, Type(_) | Value(_) | Ctor)
  | (Type(_) | Value(_) | Ctor, Fact)
  | (Type(_), Value(_) | Ctor)
  | (Value(_), Type(_) | Ctor)
  | (Ctor, Type(_) | Value(_)) => false
  };

/* The names binders of a sort are picked from. A module bound by `module`
   may be capitalized, as a type may. */
let types = ["x", "y", "T"];
let values = ["x", "y"];
let ctrs = ["A", "B", "T"];
let pool =
  fun
  | Type(_) => types
  | Fact
  | Value(_) => values
  | Ctor => ctrs;
/* A module's value and module labels: see the top. */
let value_labels = ["p", "q"];
let module_labels = ["P", "Q"];

/* A binder in scope. */
type bound = {
  sort,
  names,
};

/* The binders in scope, newest first, as a context lists its entries. */
type scope = list(bound);

/* The binders in [bs] that no newer one shares a name with, on either
   side: a reference to one names the same binder on both. */
let newest = (bs: list(bound)): list(bound) =>
  List.filteri(bs, ~f=(i, b) =>
    !
      List.exists(List.take(bs, i), ~f=newer =>
        String.equal(newer.names.left, b.names.left)
        || String.equal(newer.names.right, b.names.right)
      )
  );

/* The binders a reference of [sort] can see, newest first. A type
   variable names the newest type of its name, and an expression variable
   the newest value: a binder of one sort hides none of the other. */
let seen = (sort, scope: scope): list(bound) =>
  List.filter(scope, ~f=b => same_sort(b.sort, sort));

/* The binders a name in an expression can mean: a capitalized one means
   the newest value or constructor of its name (Ctx.lookup_value). */
let in_exp = (b: bound): bool =>
  switch (b.sort) {
  | Value(_)
  | Ctor => true
  | Fact
  | Type(_) => false
  };

/* A single dot in a type starts from the newest value of its name. */
let in_typ = (b: bound): bool =>
  switch (b.sort) {
  | Value(_) => true
  | Fact
  | Type(_)
  | Ctor => false
  };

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

let one_of = (xs: list('a)): choice('a) =>
  rs =>
    switch (xs) {
    | [] => None
    | xs => Some(Gen.oneof_list(xs, rs))
    };

/* A binder of [sort], named on each side from [pool] two times in three,
   else apart. [counter] numbers the names apart. */
let binder_avoiding =
    (~pool as p=?, counter, sort, ~avoid_left, ~avoid_right, rs): bound => {
  let pick = avoid => {
    let avail =
      List.filter(Option.value(p, ~default=pool(sort)), ~f=n =>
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

let binder = (~pool=?, counter, sort, rs): bound =>
  binder_avoiding(~pool?, counter, sort, ~avoid_left=[], ~avoid_right=[], rs);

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

/* A module item's label, binding it on both sides. */
let label = (sort, l): bound => {
  sort,
  names: {
    left: l,
    right: l,
  },
};

/* A reference of [sort] to a binder in [scope]. */
let reference = (sort, scope): choice(names) => {
  let visible =
    switch (sort) {
    | Fact => []
    | Type(_) => seen(sort, scope)
    | Value(_)
    | Ctor => List.filter(scope, ~f=in_exp)
    };
  one_of(
    List.filter_map(newest(visible), ~f=b =>
      same_sort(b.sort, sort) ? Some(b.names) : None
    ),
  );
};

let being_defined = (defining, side, name) =>
  List.exists(defining, ~f=ns => String.equal(on(side, ns), name));

/* A constructor that means the same on both sides: the newest value or
   constructor of its name, when that is a constructor, or else one
   nothing binds, read against the type it is analyzed at. */
let constructor = (~defining, scope): choice(string) =>
  one_of(
    List.filter(ctrs, ~f=c =>
      switch (
        List.find(List.filter(scope, ~f=in_exp), ~f=b =>
          String.equal(b.names.left, c) || String.equal(b.names.right, c)
        )
      ) {
      | None =>
        Bool.equal(
          being_defined(defining, Left, c),
          being_defined(defining, Right, c),
        )
      | Some({ sort: Ctor, _ }) => true
      | Some({ sort: Type(_) | Value(_) | Fact, _ }) => false
      }
    ),
  );

/* Lowercase free type names may bind implicitly throughout a definition.
   Keep them distinct from explicit binders and identical across sides.
   Uppercase T stays free, so it can still meet a later binder of its name. */
let unbound = (~defining=[], sort, scope): choice(names) =>
  rs => {
    let seen = seen(sort, scope);
    let available = (side, n) =>
      !List.exists(seen, ~f=b => String.equal(on(side, b.names), n));
    switch (sort) {
    | Fact => None
    | Type(_) =>
      let pool = ["free", "a", "b"];
      let pool =
        available(Left, "T") && available(Right, "T")
          ? ["T", ...pool] : pool;
      let name = Gen.oneof_list(pool, rs);
      Some({
        left: name,
        right: name,
      });
    | Value(_)
    | Ctor =>
      /* Draw capitalized names as constructors above. */
      let missing = (side, n) => available(side, n) && !Token.is_ctr(n);
      let self =
        List.filter(defining, ~f=n =>
          missing(Left, n.left) && missing(Right, n.right)
        );
      if (!List.is_empty(self) && Gen.bool(rs)) {
        one_of(self, rs);
      } else {
        let pick = side =>
          Gen.oneof_list(
            [
              "free",
              ...List.filter(pool(sort), ~f=n =>
                   available(side, n) && !being_defined(defining, side, n)
                 ),
            ],
            rs,
          );
        let left = pick(Left);
        Some({
          left,
          right: pick(Right),
        });
      };
    };
  };

/* The labels [want] picks in a module, each as a path through its module
   members. */
let rec paths = (ms: members, ~want: members => list(string)) =>
  List.map(want(ms), ~f=l => [l])
  @ List.concat_map(ms.modules, ~f=((n, ms)) =>
      List.map(paths(ms, ~want), ~f=p => [n, ...p])
    );

/* A path to a label [want] picks, from a module a root can name: one no
   newer binder [root] keeps shares a name with. */
let path = (scope, ~root, ~want): choice((names, list(string))) =>
  one_of(
    List.concat_map(newest(List.filter(scope, ~f=root)), ~f=b =>
      switch (b.sort) {
      | Value(Some(ms)) => List.map(paths(ms, ~want), ~f=p => (b.names, p))
      | Type(_)
      | Value(None)
      | Fact
      | Ctor => []
      }
    ),
  );

/* The constructors an alias of the member at [path] brings into scope. */
let rec member_ctrs = (ms: members, path: list(string)): list(string) =>
  switch (path) {
  | [] => []
  | [l] =>
    List.find(ms.types, ~f=((l', _)) => String.equal(l, l'))
    |> Option.value_map(~default=[], ~f=snd)
  | [n, ...path] =>
    List.find(ms.modules, ~f=((n', _)) => String.equal(n, n'))
    |> Option.value_map(~default=[], ~f=((_, ms)) => member_ctrs(ms, path))
  };

/* The constructors an alias defined as [t], in [scope], brings into
   scope. As for ConstructorStaticsHelpers.constructors, look under both
   recursive binders and type abstractions. A parameter can hide an
   outer alias that would bring constructors into scope. */
let rec ctrs_of = (scope, t: typ): list(string) => {
  let named = (n: names, b: bound) =>
    String.equal(n.left, b.names.left)
    && String.equal(n.right, b.names.right);
  let under = (params, body) => {
    let bound =
      List.rev_map(params, ~f=names =>
        {
          sort: Type([]),
          names,
        }
      );
    ctrs_of(bound @ scope, body);
  };
  switch (t) {
  | Sum(vs) => List.map(vs, ~f=fst)
  | Rec(names, t) => under([names], t)
  | TypAbs(params, t) => under(params, t)
  | Var(a) =>
    switch (List.find(seen(Type([]), scope), ~f=named(a))) {
    | Some({ sort: Type(cs), _ }) => cs
    | Some({ sort: Value(_) | Ctor | Fact, _ })
    | None => []
    }
  | Path(m, path) =>
    switch (List.find(List.filter(scope, ~f=in_typ), ~f=named(m))) {
    | Some({ sort: Value(Some(ms)), _ }) => member_ctrs(ms, path)
    | Some({ sort: Type(_) | Value(None) | Ctor | Fact, _ })
    | None => []
    }
  | Int
  | Bool
  | Arrow(_)
  | Signature(_)
  | TypParamAp(_)
  | Poly(_) => []
  };
};

/* The head that supplies constructors, as in ctrs_of. */
let rec constructor_head: typ => typ =
  fun
  | TypAbs(_, t)
  | Rec(_, t) => constructor_head(t)
  /* Stop at the first node outside the recursive and abstraction prefix. */
  | t => t;

/* The constructor binders for [cs], as a sum's alias binds them. */
let ctr_binders = (cs: list(string)): list(bound) =>
  List.map(cs, ~f=label(Ctor));

/* With [closed], no unbound names, and no functions that name themselves:
   whether a `let` is recursive depends on types, so equality, which reads
   syntax, does not scope a function's name over its own definition. Nor any
   module, as equality does not rename the values that root paths in types. */
let rec typ = (~signatures=true, ~closed, counter, scope, fuel, rs): typ => {
  let leaf = Gen.oneof_list([Int, Bool]);
  let sub = (~scope=scope, rs) =>
    typ(~signatures, ~closed, counter, scope, fuel / 2, rs);
  let var = rs =>
    Option.map(reference(Type([]), scope, rs), ~f=(a): typ => Var(a));
  let path = rs =>
    Option.map(
      path(scope, ~root=in_typ, ~want=ms => List.map(ms.types, ~f=fst), rs),
      ~f=((m, p)): typ =>
      Path(m, p)
    );
  let free = rs =>
    Option.map(unbound(Type([]), scope, rs), ~f=(a): typ => Var(a));
  let arrow = some(rs => Arrow(sub(rs), sub(rs)));
  let multi_binding = (~poly, mk, rs) => {
    let bs = binders(counter, Type([]), 1 + Gen.int_bound(1, rs), rs);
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
    let a = binder(counter, Type([]), rs);
    Some(Rec(a.names, sub(~scope=[a, ...scope], rs)));
  };
  let sum = some(sum(~signatures, ~closed, counter, scope, fuel));
  let leaves = [some(leaf), var, var, path, path, ...closed ? [] : [free]];
  pick(
    rs,
    fuel <= 1
      ? leaves
      : leaves
        @ [
          arrow,
          arrow,
          poly,
          typ_abs,
          typ_param_ap,
          rec_,
          sum,
          ...signatures ? [some(rs => Signature(sub(rs)))] : [],
        ],
    ~leaf,
  );
}
/* A sum of distinct constructors, each with an argument or none. */
and sum = (~signatures=true, ~closed, counter, scope, fuel, rs): typ => {
  let cs = List.take(Gen.shuffle_list(ctrs, rs), 1 + Gen.int_bound(1, rs));
  Sum(
    List.map(cs, ~f=c =>
      (
        c,
        Gen.bool(rs)
          ? Some(typ(~signatures, ~closed, counter, scope, fuel / 2, rs))
          : None,
      )
    ),
  );
};

/* The alias itself is in [scope]. If a use of it alone would read
   as a re-export on either side, put the use under a type former so
   it remains a use of this binder. A re-export has to be drawn in
   the outer scope instead. */
let definition = (~head, ~params=[], ~closed, counter, scope, fuel, rs): typ => {
  let t =
    Gen.int_bound(2, rs) == 0
      ? sum(~closed, counter, scope, fuel, rs)
      : typ(~closed, counter, scope, fuel, rs);
  let reexports = side => {
    let matches = (name, ty: typ) =>
      switch (ty) {
      | Var(x) => String.equal(on(side, name), on(side, x))
      /* Only a literal variable can repeat a binder. */
      | _ => false
      };
    switch (params, t) {
    | ([], _) => matches(head, t)
    | (_, TypParamAp(fn, args)) =>
      matches(head, fn)
      && List.length(params) == List.length(args)
      && List.for_all2_exn(params, args, ~f=matches)
    /* Only a literal application can repeat a parameterized head. */
    | _ => false
    };
  };
  reexports(Left) || reexports(Right) ? Arrow(t, Int) : t;
};

/* An expression in [scope], a function only if [fn]. A binding's body
   continues it, so it is not shrunk as a part is: chains of bindings are
   where names are shadowed. */
let rec exp = (~closed, ~defining, counter, scope, fuel, ~fn=true, rs): exp => {
  let leaf = Gen.oneof_list([One, True]);
  let sub = (~scope=scope, ~fn=true, rs) =>
    exp(~closed, ~defining, counter, scope, fuel / 2, ~fn, rs);
  let typ = (~scope=scope, rs) => typ(~closed, counter, scope, fuel / 2, rs);
  let body = (scope, rs) =>
    exp(~closed, ~defining, counter, scope, fuel - 1, rs);
  /* [scope] under [bs], newest first. */
  let under = (bs: list(bound)) => bs @ scope;
  let var = rs =>
    Option.map(reference(Value(None), scope, rs), ~f=x => Var(x));
  let path = rs =>
    Option.map(
      path(scope, ~root=in_exp, ~want=ms => ms.values, rs), ~f=((m, p)) =>
      Path(m, p)
    );
  let free = rs =>
    Option.map(unbound(~defining, Value(None), scope, rs), ~f=x => Var(x));
  let ctr = rs =>
    Option.map(constructor(~defining, scope, rs), ~f=c => Ctr(c));
  /* `(C : + C + …)`: a constructor at a sum that has it. */
  let tagged = rs =>
    Option.map(constructor(~defining, scope, rs), ~f=c =>
      switch (sum(~closed, counter, scope, fuel / 2, rs)) {
      | Sum(vs) =>
        Asc(
          Ctr(c),
          Sum([
            (c, None),
            ...List.filter(vs, ~f=((c', _)) => !String.equal(c, c')),
          ]),
        )
      | t => Asc(Ctr(c), t)
      }
    );
  let vars = [var, var, path, ctr, ...closed ? [] : [free]];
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
      let bs = binders(counter, Type([]), 1 + Gen.int_bound(1, rs), rs);
      let ns = List.map(bs, ~f=b => b.names);
      TypFun(ns, body(under(List.rev(bs)), rs));
    });
  let fun_ =
    some(rs => {
      let (x, t) = (binder(counter, Value(None), rs), typ(rs));
      Fun(x.names, t, body(under([x]), rs));
    });
  let alias =
    some(rs => {
      let a = binder(counter, Type([]), rs);
      let ps = binders(counter, Type([]), Gen.int_bound(2, rs), rs);
      let pns = List.map(ps, ~f=b => b.names);
      let scope_def = under(List.rev(ps) @ [a]);
      let t =
        definition(
          ~head=a.names,
          ~params=pns,
          ~closed,
          counter,
          scope_def,
          fuel / 2,
          rs,
        );
      let cs = ctrs_of(scope_def, t);
      let a = {
        ...a,
        sort: Type(cs),
      };
      Alias(a.names, pns, t, body(under(ctr_binders(cs) @ [a]), rs));
    });
  let reexport = rs =>
    Option.map(
      reference(Type([]), scope, rs),
      ~f=names => {
        let def: typ = Var(names);
        let a = {
          names,
          sort: Type(ctrs_of(scope, def)),
        };
        Alias(names, [], def, body(under([a]), rs));
      },
    );
  let let_ =
    some(rs => {
      let (x, t) = (binder(counter, Value(None), rs), typ(rs));
      let d = sub(~fn=false, rs);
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
  /* The second `t1`, in the definition, is in [f]'s scope, so neither
     roots a path at a module [f] shadows. */
  let let_fun =
    some(rs => {
      let (f, x) = (
        binder(counter, Value(None), rs),
        binder(counter, Value(None), rs),
      );
      let (t1, t2) = (typ(~scope=under([f]), rs), typ(rs));
      let d = sub(~scope=under([x, f]), rs);
      LetFun(f.names, t1, t2, x.names, d, body(under([f]), rs));
    });
  let module_ =
    some(rs => {
      let by_module = Gen.bool(rs);
      let pool = by_module ? types : values;
      let binder = binder(~pool, counter, Value(None), rs);
      let (items, ms) =
        items(
          ~closed,
          ~defining=[binder.names, ...defining],
          counter,
          scope,
          fuel / 2,
          rs,
        );
      let m = {
        ...binder,
        sort: Value(Some(ms)),
      };
      Module(m.names, by_module, items, body(under([m]), rs));
    });
  let rebind = rs =>
    Option.map(
      one_of(
        List.filter_map(newest(List.filter(scope, ~f=in_exp)), ~f=b =>
          switch (b.sort) {
          | Value(Some(ms)) => Some((b.names, ms))
          | Type(_)
          | Value(None)
          | Fact
          | Ctor => None
          }
        ),
        rs,
      ),
      ~f=((m, ms)) => {
        let by_module = Gen.bool(rs);
        let pool = by_module ? types : values;
        let n = binder(~pool, counter, Value(Some(ms)), rs);
        Rebind(n.names, by_module, m, body(under([n]), rs));
      },
    );
  pick(
    rs,
    fuel <= 1
      ? [some(leaf), ...vars]
      : [
          var,
          path,
          ctr,
          tagged,
          ascribe,
          if_,
          ap,
          ap,
          typ_ap,
          alias,
          reexport,
          alias,
          let_,
          let_,
          theorem,
        ]
        @ (closed ? [] : [let_fun, module_, module_, rebind])
        @ (fn ? [typfun, typfun, fun_] : []),
    ~leaf,
  );
}
/* Pick the type labels before drawing definitions. A label cannot
   capture an outer reference on just one side of the renaming. */
and items =
    (~closed, ~defining, counter, scope, fuel, rs): (list(item), members) => {
  let typ = scope => typ(~closed, counter, scope, fuel, rs);
  let plan =
    List.init(1 + Gen.int_bound(2, rs), ~f=_ =>
      switch (Gen.int_bound(fuel > 2 ? 2 : 1, rs)) {
      | 0 => `Type(Gen.oneof_list(types, rs))
      | 1 => `Value
      | _ => `Module
      }
    );
  let forward =
    List.filter_map(
      plan,
      ~f=
        fun
        | `Type(l) => Some(label(Type([]), l))
        | `Value
        | `Module => None,
    );
  let rec go = (plan, scope, done_, ms) =>
    switch (plan) {
    | [] => (List.rev(done_), ms)
    | [kind, ...rest] =>
      let (item, bs, ms) =
        switch (kind) {
        | `Type(l) =>
          let head = label(Type([]), l);
          let later =
            List.filter(forward, ~f=b =>
              !List.Assoc.mem(ms.types, b.names.left, ~equal=String.equal)
            );
          let scope_def = [head, ...later @ scope];
          let t =
            definition(
              ~head=head.names,
              ~closed,
              counter,
              scope_def,
              fuel,
              rs,
            );
          /* An alias of a still undrawn sum could introduce T here,
             hiding a module on just one side. Keep such uses under
             a type former until we know the constructors. */
          let t =
            switch (constructor_head(t)) {
            | Var(x)
                when
                  List.exists(later, ~f=b =>
                    String.equal(x.left, b.names.left)
                  ) =>
              Arrow(t, Int)
            /* Only a bare forward name at the head can introduce the undrawn sum here. */
            | _ => t
            };
          let cs = ctrs_of(scope_def, t);
          (
            TypeItem(l, t),
            ctr_binders(cs) @ [label(Type(cs), l)],
            {
              ...ms,
              types: [(l, cs), ...ms.types],
            },
          );
        | `Value =>
          let l = Gen.oneof_list(value_labels, rs);
          let t = typ(scope);
          let d =
            exp(~closed, ~defining, counter, scope, fuel, ~fn=false, rs);
          (
            LetItem(l, t, d),
            [label(Value(None), l)],
            {
              ...ms,
              values: [l, ...ms.values],
            },
          );
        | `Module =>
          let l = Gen.oneof_list(module_labels, rs);
          let (inner, inner_ms) =
            items(~closed, ~defining, counter, scope, fuel / 2, rs);
          (
            ModuleItem(l, inner),
            [label(Value(Some(inner_ms)), l)],
            {
              ...ms,
              modules: [(l, inner_ms), ...ms.modules],
            },
          );
        };
      go(rest, bs @ scope, [item, ...done_], ms);
    };
  /* Pair fresh labels so the drawn body can name either type. One
     definition can use a binder renamed around this group. */
  let group = Gen.int_bound(3, rs) == 0;
  let pair = ["Entry", "More"];
  let types = group ? List.map(pair, ~f=name => label(Type([]), name)) : [];
  let items =
    group
      ? [
        TypeItem(
          "More",
          Arrow(
            typ(forward @ scope),
            Var(label(Type([]), "Entry").names),
          ),
        ),
        TypeItem("Entry", Arrow(Int, Var(label(Type([]), "More").names))),
      ]
      : [];
  go(
    plan,
    types @ scope,
    items,
    {
      types: group ? List.map(pair, ~f=name => (name, [])) : [],
      values: [],
      modules: [],
    },
  );
};

let program = (~closed): Gen.t(exp) =>
  rs =>
    exp(~closed, ~defining=[], ref(0), [], 6 + Gen.int_bound(8, rs), rs);

/* Each shrink replaces a part by a leaf, or a part by a part of it that is
   in the same scope, so references keep naming the same binders. A `let`'s
   definition never becomes a function, which would make it recursive. A
   module keeps its items, which paths name, and shrinks what is in them.
   An alias's definition keeps the constructors it brings into scope. */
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
    | Var(_)
    | Path(_) => return(Int)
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
    | Rec(a, t) => return(Int) <+> (typ(t) >|= (t => Rec(a, t)))
    | Signature(t) => return(Int) <+> (typ(t) >|= (t => Signature(t)))
    | Sum(vs) => return(Int) <+> (arguments(vs) >|= (vs => Sum(vs)))
  /* A sum's arguments, its constructors kept. */
  and arguments = vs =>
    QCheck.Shrink.list_elems(
      ((c, arg)) =>
        switch (arg) {
        | None => empty
        | Some(t) => return((c, None)) <+> (typ(t) >|= (t => (c, Some(t))))
        },
      vs,
    );

  /* An alias's definition, bringing the same constructors into scope: a
     sum, under `rec` or `abs`, keeps its constructors, a reference or path to
     a type that may be a sum is kept, and anything else shrinks to none of
     those. */
  let rec definition: QCheck.Shrink.t(typ) = t =>
    switch (constructor_head(t), t) {
    | (Sum(_), Rec(a, t)) => definition(t) >|= (t => Rec(a, t))
    | (Sum(_), TypAbs(bs, t)) => definition(t) >|= (t => TypAbs(bs, t))
    | (Sum(_), Sum(vs)) => arguments(vs) >|= (vs => Sum(vs))
    | (Var(_) | Path(_), _) => empty
    | _ =>
      filter(
        t =>
          switch (constructor_head(t)) {
          | Sum(_)
          | Var(_)
          | Path(_) => false
          | Int
          | Bool
          | Arrow(_)
          | Poly(_)
          | TypAbs(_)
          | TypParamAp(_)
          | Signature(_)
          | Rec(_) => true
          },
        typ(t),
      )
    };

  let not_fun = (shrink, d) => filter(d => !is_fun(d), shrink(d));

  let rec exp: QCheck.Shrink.t(exp) =
    fun
    | One => empty
    | True
    | Var(_)
    | Ctr(_)
    | Path(_) => return(One)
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
      <+> (definition(t) >|= (t => Alias(a, ps, t, e)))
      <+> (exp(e) >|= (e => Alias(a, ps, t, e)))
    | Theorem(h, d, e) =>
      of_list([One, d, e])
      <+> (exp(d) >|= (d => Theorem(h, d, e)))
      <+> (exp(e) >|= (e => Theorem(h, d, e)))
    | Let(x, t, d, e) =>
      of_list([One, d])
      <+> (typ(t) >|= (t => Let(x, t, d, e)))
      <+> (not_fun(exp, d) >|= (d => Let(x, t, d, e)))
      <+> (exp(e) >|= (e => Let(x, t, d, e)))
    | LetFun(f, t1, t2, x, d, e) =>
      return(One)
      <+> (typ(t1) >|= (t1 => LetFun(f, t1, t2, x, d, e)))
      <+> (typ(t2) >|= (t2 => LetFun(f, t1, t2, x, d, e)))
      <+> (exp(d) >|= (d => LetFun(f, t1, t2, x, d, e)))
      <+> (exp(e) >|= (e => LetFun(f, t1, t2, x, d, e)))
    | Module(m, by_module, is, e) =>
      return(One)
      <+> (items(is) >|= (is => Module(m, by_module, is, e)))
      <+> (exp(e) >|= (e => Module(m, by_module, is, e)))
    | Rebind(n, by_module, m, e) =>
      return(One) <+> (exp(e) >|= (e => Rebind(n, by_module, m, e)))
  and items = is => QCheck.Shrink.list_elems(item, is)
  and item =
    fun
    | TypeItem(l, t) => definition(t) >|= (t => TypeItem(l, t))
    | LetItem(l, t, d) =>
      typ(t)
      >|= (t => LetItem(l, t, d))
      <+> (not_fun(exp, d) >|= (d => LetItem(l, t, d)))
    | ModuleItem(l, is) => items(is) >|= (is => ModuleItem(l, is));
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

/* About 1.4ms a program, so 8000 take about 12s. It fails on every seed
   tried with either half of the #2478 fix undone: a shadowing type binder
   not renamed, or an unbound name left for a later binding to capture. It
   does too with value binders bound as written, where a path's root in a
   value's annotation is read again in the value's scope, under it, and
   with an applied module analyzed as the constructor its name spells. */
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

/* A signature alias and a module value can use the same spelling. The
   first path names the type binder; the later path names the value binder.
   Exercise this explicitly: the general path generator tracks module values. */
let signature_root_renaming =
  Alcotest.test_case(
    "renaming a path root shared by signature and module binders",
    `Quick,
    () => {
      let source = name =>
        "type "
        ++ name
        ++ " = {type Element = Int} in "
        ++ "let first : "
        ++ name
        ++ "..Element = 1 in "
        ++ "module "
        ++ name
        ++ " = {type Element = Bool} in "
        ++ "let second : "
        ++ name
        ++ ".Element = true in (first, second)";
      List.iter(["m", "n", "M"], ~f=name => {
        Alcotest.check(
          Alcotest.list(Alcotest.string),
          "both paths keep their meanings",
          [],
          errors(parse_exp(source(name))),
        )
      });
    },
  );

/* An outer rename changes exactly the occurrences that use the outer type. */
let later_type_shadows =
  Alcotest.test_case(
    "a later type shadows a renamed binder in equations", `Quick, () =>
    List.iter([Fn.id, body => "(? : " ++ body ++ ")"], ~f=wrap =>
      List.iter(
        ["", "nonrec "],
        ~f=modifier => {
          let program = (outer, use) =>
            parse_exp(
              "typfun "
              ++ outer
              ++ " -> "
              ++ wrap("{type " ++ modifier ++ "U=" ++ use ++ "; type T=Int}"),
            );
          let first = program("T", "T");
          let previous = !String.is_empty(modifier);
          Alcotest.(check(bool))(
            "rename only the binder",
            !previous,
            Equality.semantic.exp(first, program("W", "T")),
          );
          Alcotest.(check(bool))(
            "rename the use too",
            previous,
            Equality.semantic.exp(first, program("W", "W")),
          );
        },
      )
    )
  );

let constructor_capture =
  Alcotest.test_case(
    "a sum under abs can capture a module name",
    `Quick,
    () => {
      let param = label(Type([]), "a");
      let bundle = TypAbs([param.names], Sum([("T", None)]));
      let check_shrinks = t =>
        Shrink.definition(t, shrunk =>
          Alcotest.(check(list(string)))(
            "constructors after shrinking the definition",
            ctrs_of([], t),
            ctrs_of([], shrunk),
          )
        );
      check_shrinks(bundle);
      check_shrinks(
        Rec(
          param.names,
          TypAbs([param.names], Sum([("T", Some(Bool))])),
        ),
      );
      let cs = ctrs_of([], bundle);
      Alcotest.(check(list(string)))("introduced constructors", ["T"], cs);
      let owner = {
        sort:
          Value(
            Some({
              types: [],
              values: ["q"],
              modules: [],
            }),
          ),
        names: {
          left: "y",
          right: "T",
        },
      };
      let scope = ctr_binders(cs) @ [owner];
      let choices = root =>
        path(
          scope,
          ~root,
          ~want=ms => ms.values,
          Stdlib.Random.State.make([|42|]),
        );
      Alcotest.(check(bool))(
        "T.q would use the constructor on one side",
        true,
        Option.is_none(choices(in_exp)),
      );
      Alcotest.(check(bool))(
        "the constructor cannot hide a module in a type",
        true,
        Option.is_some(choices(in_typ)),
      );
      Alcotest.(check(list(string)))(
        "parameter hides an outer sum",
        [],
        ctrs_of(
          [label(Type(["T"]), "a")],
          TypAbs([param.names], Var(param.names)),
        ),
      );
      let program = name =>
        "module "
        ++ name
        ++ "={let q=1} in type U=abs a -> (+ T) in "
        ++ name
        ++ ".q";
      Alcotest.(check(bool))(
        "the source programs really differ",
        true,
        List.is_empty(errors(parse_exp(program("y"))))
        && !List.is_empty(errors(parse_exp(program("T")))),
      );
      let via_later = name =>
        "module "
        ++ name
        ++ "={let q=1} in {type A=B; let p="
        ++ name
        ++ ".q; type B=+ T}";
      Alcotest.(check(bool))(
        "the alias introduces T before the sum",
        true,
        List.is_empty(errors(parse_exp(via_later("y"))))
        && !List.is_empty(errors(parse_exp(via_later("T")))),
      );
    },
  );

let recursive_scope = QuickAndSlow.aim(~minimum=50, "rec scopes");
let abstraction_scope = QuickAndSlow.aim(~minimum=50, "abs scopes");
let poly_scope = QuickAndSlow.aim(~minimum=50, "poly scopes");

/* The generated types are syntax before checking. Typ.subst accepts only
   closed signatures, so this draw uses the other type forms.
   At the marked use, the left text has a, the right text has b. The
   intervening binder is b on the left and a separate name on the right.
   Its own occurrences in the generated type still name it. */
let substitution = rs => {
  let slot = {
    left: "a",
    right: "b",
  };
  let binder = {
    left: "b",
    right: "c",
  };
  let scope =
    List.map([slot, binder], ~f=names =>
      {
        names,
        sort: Type([]),
      }
    );
  let tail = typ(~closed=true, ~signatures=false, ref(0), scope, 6, rs);
  let use: typ =
    TypParamAp(
      Var({
        left: "F",
        right: "F",
      }),
      [Var(slot), Var(binder)],
    );
  let body: typ = Arrow(use, tail);
  Gen.oneof_list(
    [
      (recursive_scope, Rec(binder, body)),
      (abstraction_scope, TypAbs([binder], body)),
      (poly_scope, Poly([binder], body)),
    ],
    rs,
  );
};

let core_type = (side, t) =>
  Print.typ(side, t)
  |> MenhirParser.Conversion.Typ.of_menhir_ast
  |> Grammar.map_typ_annotation(_ => IdTagged.IdTag.fresh());

/* Replacing a by b gives the type written with b free from the start. */
let substitution_preserves_scope = t => {
  let b = Typ.temp(Var(TyVar.of_written("b")));
  let a = TPat.temp(Var(TyVar.of_written("a")));
  let got = Typ.subst(b, a, core_type(Left, t));
  Typ.fast_equal(got, core_type(Right, t))
  || QCheck.Test.fail_reportf("substitution gave %s", Typ.pretty_print(got));
};

let scoped_substitution =
  QuickAndSlow.law(
    ~quick=24,
    ~count=500,
    ~aims=[recursive_scope, abstraction_scope, poly_scope],
    "substitution keeps the argument free and the binder's own uses bound",
    QCheck.make(substitution, ~print=((_, t)) =>
      Typ.pretty_print(core_type(Left, t))
      ++ " becomes "
      ++ Typ.pretty_print(core_type(Right, t))
    ),
    ((aim, t)) => {
      QuickAndSlow.reach(aim);
      substitution_preserves_scope(t);
    },
  );

let tests = (
  "Statics.AlphaRenaming",
  [signature_root_renaming]
  @ qcheck_renaming_keeps_errors
  @ qcheck_renaming_keeps_equality
  @ [constructor_capture, later_type_shadows]
  @ scoped_substitution,
);
