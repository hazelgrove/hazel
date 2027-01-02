/* Unit tests for the DHExp helpers the evaluator relies on:
   strip_ascriptions, assign_name_if_none, ty_subst, ty_comparable and
   poly_equal. Each is exercised on hand-built terms so the expected
   result follows directly from the function's documented contract. */
open Alcotest;
open Language;
open IdTagged.FreshGrammar;

let exp =
  testable(Fmt.using(DHExp.show, Fmt.string), Equality.syntactic.exp);

/* Like [exp], but identifying types up to renaming of bound type
   variables, for results whose binders may have been freshened. */
let exp_type_alpha =
  testable(
    Fmt.using(DHExp.show, Fmt.string),
    Equality.equality({
      ...Equality.syntactic_settings,
      type_alpha: true,
    }).
      exp,
  );

let ty_a = () => Typ.var("a");
let tp_a = () => TPat.var("a");
let tp_b = () => TPat.var("b");

let fold = e =>
  Exp.projector(
    {
      kind: ProjectorKind.Fold,
      model: "",
    },
    e,
  );

let strip_tests = [
  test_case(
    "strip_ascriptions removes expression ascriptions",
    `Quick,
    () => {
      check(
        exp,
        "outer",
        Exp.int(1),
        DHExp.strip_ascriptions(Exp.asc(Exp.int(1), Typ.int())),
      );
      check(
        exp,
        "nested",
        Exp.int(1),
        DHExp.strip_ascriptions(
          Exp.asc(Exp.asc(Exp.int(1), Typ.int()), Typ.int()),
        ),
      );
      check(
        exp,
        "under other forms",
        Exp.bin_op(Int(Plus), Exp.int(1), Exp.int(2)),
        DHExp.strip_ascriptions(
          Exp.bin_op(
            Int(Plus),
            Exp.asc(Exp.int(1), Typ.int()),
            Exp.int(2),
          ),
        ),
      );
    },
  ),
  test_case("strip_ascriptions removes pattern ascriptions", `Quick, () =>
    check(
      exp,
      "let (x : Int) = 1 in x",
      Exp.let_(Pat.var("x"), Exp.int(1), Exp.var("x")),
      DHExp.strip_ascriptions(
        Exp.let_(
          Pat.asc(Pat.var("x"), Typ.int()),
          Exp.int(1),
          Exp.var("x"),
        ),
      ),
    )
  ),
  test_case("strip_ascriptions strips nested pattern ascriptions", `Quick, () =>
    check(
      exp,
      "let ((x : Int), (y : Bool)) = p in x",
      Exp.let_(
        Pat.tuple([Pat.var("x"), Pat.var("y")]),
        Exp.var("p"),
        Exp.var("x"),
      ),
      DHExp.strip_ascriptions(
        Exp.let_(
          Pat.tuple([
            Pat.asc(Pat.var("x"), Typ.int()),
            Pat.asc(Pat.var("y"), Typ.bool()),
          ]),
          Exp.var("p"),
          Exp.var("x"),
        ),
      ),
    )
  ),
  test_case(
    "strip_ascriptions leaves ascription-free terms alone",
    `Quick,
    () => {
      let e = Exp.tuple([Exp.int(1), Exp.string("s")]);
      check(exp, "unchanged", e, DHExp.strip_ascriptions(e));
    },
  ),
];

let name_of = (e: DHExp.t): option(string) =>
  switch (DHExp.term_of(e)) {
  | Fun(_, _, _, name)
  | TypFun(_, _, name) => name
  /* Every caller passes a function, so anything else means
     assign_name_if_none changed the term's shape: fail loudly rather
     than reporting it as an unnamed function. */
  | _ => fail("expected Fun or TypFun")
  };

/* Strips one wrapper that assign_name_if_none looks through. */
let unwrap_one = (e: DHExp.t): DHExp.t =>
  switch (DHExp.term_of(e)) {
  | Parens(e)
  | Projector(_, e)
  | FixF(_, e, _) => e
  /* Every caller passes one of the wrappers above, so anything else means
     assign_name_if_none dropped or replaced it: fail loudly. */
  | _ => fail("expected Parens, Projector or FixF")
  };

let assign_name_tests = [
  test_case("assign_name_if_none names an anonymous function", `Quick, () =>
    check(
      option(string),
      "named f",
      Some("f"),
      name_of(
        DHExp.assign_name_if_none(
          Exp.fn(Pat.var("x"), Exp.var("x"), None, None),
          Some("f"),
        ),
      ),
    )
  ),
  test_case("assign_name_if_none keeps an existing name", `Quick, () =>
    check(
      option(string),
      "still g",
      Some("g"),
      name_of(
        DHExp.assign_name_if_none(
          Exp.fn(Pat.var("x"), Exp.var("x"), None, Some("g")),
          Some("f"),
        ),
      ),
    )
  ),
  test_case("assign_name_if_none names a type function", `Quick, () =>
    check(
      option(string),
      "named f",
      Some("f"),
      name_of(
        DHExp.assign_name_if_none(
          Exp.typ_fun(tp_a(), Exp.int(1), None),
          Some("f"),
        ),
      ),
    )
  ),
  test_case("assign_name_if_none looks through an ascription", `Quick, () =>
    switch (
      DHExp.term_of(
        DHExp.assign_name_if_none(
          Exp.asc(
            Exp.fn(Pat.var("x"), Exp.var("x"), None, None),
            Typ.arrow(Typ.int(), Typ.int()),
          ),
          Some("f"),
        ),
      )
    ) {
    | Asc(f, _) => check(option(string), "named f", Some("f"), name_of(f))
    /* The ascription must survive naming; any other shape is a failure. */
    | _ => fail("expected an Asc")
    }
  ),
  test_case(
    "assign_name_if_none looks through parens and projectors",
    `Quick,
    () => {
      let f = () => Exp.fn(Pat.var("x"), Exp.var("x"), None, None);
      check(
        option(string),
        "(fun) named f",
        Some("f"),
        name_of(
          unwrap_one(
            DHExp.assign_name_if_none(Exp.parens(f()), Some("f")),
          ),
        ),
      );
      check(
        option(string),
        "projected fun named f",
        Some("f"),
        name_of(
          unwrap_one(DHExp.assign_name_if_none(fold(f()), Some("f"))),
        ),
      );
    },
  ),
  test_case(
    "assign_name_if_none names the function under a fixpoint", `Quick, () =>
    check(
      option(string),
      "fix f -> fun named f",
      Some("f"),
      name_of(
        unwrap_one(
          DHExp.assign_name_if_none(
            Exp.fix_f(
              Pat.var("f"),
              Exp.fn(
                Pat.var("x"),
                Exp.ap(Forward, Exp.var("f"), Exp.var("x")),
                None,
                None,
              ),
              None,
            ),
            Some("f"),
          ),
        ),
      ),
    )
  ),
];

let variant = (c, payload) =>
  ConstructorMap.Variant(c, ConstructorMap.empty_variant_ann, payload);

/* `b` and `b/1` are both free in what is put for `x`, so both binders are
   renamed. Of the two the body names only the second, so that the new name of the first
   is known from the binder alone. */
let neighbours_test =
  test_case(
    "neighbouring binders that are both renamed get two names",
    `Quick,
    () => {
      let var = (x): Language.Typ.t => Var(x) |> Language.Typ.temp;
      let binder = (x): Language.TPat.t => Var(x) |> Language.TPat.temp;
      let b = TyVar.of_written("b");
      let renamed = TyVar_Util.renamed("b");
      let x = binder(TyVar.of_written("x"));
      let free = Typ.prod([var(b), var(renamed(1))]);
      let tyvar = testable(TyVar.pp, TyVar.equal);
      let names = tp => Language.TPat.tyvars_of(tp);
      let check = (what, tp, ty: Language.Typ.t) => {
        check(list(tyvar), what, [renamed(2), renamed(3)], names(tp));
        check(
          list(tyvar),
          what ++ ", in the body",
          [b, renamed(1), renamed(3)],
          Language.Typ.free_vars(ty),
        );
      };
      List.iter(
        [("b, b/1", b, renamed(1)), ("b/1, b", renamed(1), b)],
        ~f=((what, first, second)) => {
          let body = Typ.arrow(var(TyVar.of_written("x")), var(second));
          let tp = TPat.tuple([binder(first), binder(second)]);
          switch (
            Grammar.written(Language.Typ.subst(free, x, Typ.poly(tp, body))).
              term
          ) {
          | Poly(tp, body) => check("poly " ++ what, tp, body)
          /* Substitution keeps the form. */
          | _ => fail("not a poly")
          };
          switch (
            DHExp.ty_subst(
              ~into_closures=true,
              free,
              x,
              Exp.typ_fun(tp, Exp.asc(Exp.int(1), body), None),
            ).
              term
          ) {
          | TypFun(tp, { term: Asc(_, ty), _ }, _) =>
            check("typfun " ++ what, tp, ty)
          /* Substitution keeps the form. */
          | _ => fail("not a typfun")
          };
        },
      );
    },
  );

/* A worker response can contain a closure and the result of sealing
   it, with both value bindings and theorem statements in scope. */
let different_environments = () => {
  let name = Util.Id.mk();
  let statement = t => Exp.asc(Exp.int(1), t);
  let original =
    Environment.extend(Environment.empty, ("v", statement(ty_a())));
  let with_fact =
    Environment.extend_fact(original, (name, statement(ty_a())));
  let closure = env => Exp.closure(env, Exp.var("v"));
  let env_of = (e: Language.Exp.t) =>
    switch (e.term) {
    | Closure(env, _)
    | FixF(_, _, Some(env)) => env
    | _ => fail("lost a captured environment")
    };
  let seal = e => DHExp.ty_subst(~into_closures=true, Typ.int(), tp_a(), e);
  let pair =
    Exp.tuple([
      closure(with_fact),
      Language.Exp.fresh(
        FixF(Pat.var("f"), Exp.var("v"), Some(with_fact)),
      ),
    ]);
  let (sealed, via_fix) =
    switch (seal(pair).term) {
    | Tuple([left, right]) => (
        TupleEntry.value(left),
        TupleEntry.value(right),
      )
    | _ => fail("lost a pair of closures")
    };
  let mapped = Environment.map(_ => statement(Typ.bool()), with_fact);
  let (send, receive) =
    Util.StructureShareSexp.structure_share_in(
      Language.Exp.sexp_of_t,
      Language.Exp.t_of_sexp,
    );
  let contents = (t, env) => {
    let expected = Some(statement(t));
    check(option(exp), "value", expected, Environment.lookup(env, "v"));
    check(
      option(exp),
      "fact",
      expected,
      Environment.lookup_fact(env, name),
    );
  };
  let original = closure(with_fact);
  contents(
    ty_a(),
    env_of(
      DHExp.ty_subst(~into_closures=false, Typ.int(), tp_a(), original),
    ),
  );
  contents(Typ.int(), env_of(sealed));
  let batch = Exp.tuple([original, sealed, via_fix, closure(mapped)]);
  switch (batch |> send |> receive |> Language.Exp.term_of) {
  | Tuple([old, after, fixed, copied]) =>
    let sent = item => env_of(TupleEntry.value(item));
    contents(ty_a(), sent(old));
    contents(Typ.int(), sent(after));
    contents(Typ.int(), sent(fixed));
    contents(Typ.bool(), sent(copied));
  | _ => fail("lost closure batch")
  };
  check(
    bool,
    "both captured the same rewritten prefix",
    true,
    phys_equal(env_of(sealed), env_of(via_fix)),
  );
  check(
    bool,
    "changed evidence distinguishes the closure",
    false,
    Equality.semantic.exp(original, sealed),
  );
};
let ty_subst_tests = [
  test_case(
    "A worker keeps both the original and the sealed environment",
    `Quick,
    different_environments,
  ),
  neighbours_test,
  test_case("ty_subst replaces the type variable in ascriptions", `Quick, () =>
    check(
      exp,
      "(1 : a)[Int/a]",
      Exp.asc(Exp.int(1), Typ.int()),
      DHExp.ty_subst(
        ~into_closures=false,
        Typ.int(),
        tp_a(),
        Exp.asc(Exp.int(1), ty_a()),
      ),
    )
  ),
  test_case(
    "ty_subst replaces the type variable in type applications", `Quick, () =>
    check(
      exp,
      "(f @ <a>)[Int/a]",
      Exp.typ_ap(Exp.var("f"), Typ.int()),
      DHExp.ty_subst(
        ~into_closures=false,
        Typ.int(),
        tp_a(),
        Exp.typ_ap(Exp.var("f"), ty_a()),
      ),
    )
  ),
  test_case(
    "ty_subst stops at a type function rebinding the variable",
    `Quick,
    () => {
      let e = Exp.typ_fun(tp_a(), Exp.asc(Exp.int(1), ty_a()), None);
      check(
        bool,
        "returned as-is",
        true,
        phys_equal(
          e,
          DHExp.ty_subst(~into_closures=false, Typ.int(), tp_a(), e),
        ),
      );
    },
  ),
  test_case(
    "ty_subst goes under a type function binding another variable", `Quick, () =>
    check(
      exp,
      "typfun b -> (1 : a)",
      Exp.typ_fun(tp_b(), Exp.asc(Exp.int(1), Typ.int()), None),
      DHExp.ty_subst(
        ~into_closures=false,
        Typ.int(),
        tp_a(),
        Exp.typ_fun(tp_b(), Exp.asc(Exp.int(1), ty_a()), None),
      ),
    )
  ),
  test_case(
    "ty_subst replaces the type variable in pattern ascriptions", `Quick, () =>
    check(
      exp,
      "(let (x : a) = 1 in x)[Int/a]",
      Exp.let_(
        Pat.asc(Pat.var("x"), Typ.int()),
        Exp.int(1),
        Exp.var("x"),
      ),
      DHExp.ty_subst(
        ~into_closures=false,
        Typ.int(),
        tp_a(),
        Exp.let_(Pat.asc(Pat.var("x"), ty_a()), Exp.int(1), Exp.var("x")),
      ),
    )
  ),
  test_case(
    "ty_subst avoids capture by binders inside embedded types",
    `Quick,
    () => {
      /* (1 : poly b -> b -> a)[b/a]: the binder is renamed, so the free `b`
         substituted for `a` stays free. */
      let result =
        DHExp.ty_subst(
          ~into_closures=false,
          Typ.var("b"),
          tp_a(),
          Exp.asc(
            Exp.int(1),
            Typ.poly(tp_b(), Typ.arrow(Typ.var("b"), ty_a())),
          ),
        );
      check(
        exp_type_alpha,
        "binder renamed",
        Exp.asc(
          Exp.int(1),
          Typ.poly(TPat.var("c"), Typ.arrow(Typ.var("c"), Typ.var("b"))),
        ),
        result,
      );
      check(
        bool,
        "not captured",
        false,
        Equality.syntactic.exp(
          Exp.asc(
            Exp.int(1),
            Typ.poly(tp_b(), Typ.arrow(Typ.var("b"), Typ.var("b"))),
          ),
          result,
        ),
      );
    },
  ),
  test_case(
    "ty_subst avoids capture by an expression-level type function binder",
    `Quick,
    () => {
      /* The `typfun b` binds in the ascriptions of its body, so it must be
         renamed for the free `b` substituted for `a` to stay free. */
      let b = () => Typ.var("b");
      let typfun = (tp, ty) =>
        Exp.typ_fun(tp, Exp.asc(Exp.int(1), ty), None);
      let result =
        DHExp.ty_subst(
          ~into_closures=false,
          b(),
          tp_a(),
          typfun(tp_b(), ty_a()),
        );
      check(
        exp_type_alpha,
        "(typfun b -> (1 : a))[b/a] = typfun c -> (1 : b)",
        typfun(TPat.var("c"), b()),
        result,
      );
      check(
        neg(exp_type_alpha),
        "not captured: differs from typfun b -> (1 : b)",
        typfun(tp_b(), b()),
        result,
      );
      check(
        exp_type_alpha,
        "(typfun b -> (1 : b -> a))[b/a] = typfun c -> (1 : c -> b)",
        typfun(TPat.var("c"), Typ.arrow(Typ.var("c"), b())),
        DHExp.ty_subst(
          ~into_closures=false,
          b(),
          tp_a(),
          typfun(tp_b(), Typ.arrow(b(), ty_a())),
        ),
      );
      /* `b/1`, the first renaming of `b`, is already free in the body. */
      let b1 = () => Language.Typ.temp(Var(TyVar_Util.renamed("b", 1)));
      check(
        exp_type_alpha,
        "(typfun b -> (1 : b/1 -> a))[b/a] = typfun c -> (1 : b/1 -> b)",
        typfun(TPat.var("c"), Typ.arrow(b1(), b())),
        DHExp.ty_subst(
          ~into_closures=false,
          b(),
          tp_a(),
          typfun(tp_b(), Typ.arrow(b1(), ty_a())),
        ),
      );
    },
  ),
  test_case(
    "ty_subst avoids capture by one name of a multi-binder type function",
    `Quick,
    () => {
      let b = () => Typ.var("b");
      let typfun = (x, y, ty) =>
        Exp.typ_fun(
          TPat.parens(TPat.tuple([TPat.var(x), TPat.var(y)])),
          Exp.asc(Exp.int(1), ty),
          None,
        );
      check(
        exp_type_alpha,
        "(typfun (b, c) -> (1 : b -> a))[b/a] renames only the binder b",
        typfun("d", "c", Typ.arrow(Typ.var("d"), b())),
        DHExp.ty_subst(
          ~into_closures=false,
          b(),
          tp_a(),
          typfun("b", "c", Typ.arrow(b(), ty_a())),
        ),
      );
      let shadowing = typfun("c", "a", ty_a());
      check(
        Alcotest.bool,
        "a later binder of the tuple shadows the variable",
        true,
        phys_equal(
          shadowing,
          DHExp.ty_subst(~into_closures=false, b(), tp_a(), shadowing),
        ),
      );
    },
  ),
  test_case(
    "ty_subst substitutes into the types stored on constructors",
    `Quick,
    () => {
      /* +A(a) +B(a), instantiated at Int -> Int */
      let sum = arg =>
        Typ.sum([variant("A", Some(arg)), variant("B", Some(arg))]);
      let fn_ty = () => Typ.arrow(Typ.int(), Typ.int());
      let ap = (c, arg_ty, arg) =>
        Exp.ap(
          Forward,
          Exp.constructor(c, Some(Some(Typ.arrow(arg_ty, sum(arg_ty))))),
          arg,
        );
      let id = () => Exp.fn(Pat.var("x"), Exp.var("x"), None, None);
      let inst = d =>
        DHExp.ty_subst(~into_closures=false, fn_ty(), tp_a(), d);
      check(
        exp,
        "A(id)[Int -> Int/a]",
        ap("A", fn_ty(), id()),
        inst(ap("A", ty_a(), id())),
      );
      /* +N +B(a): N is nullary, so its stored type is the sum itself */
      let nb = arg =>
        Typ.sum([variant("N", None), variant("B", Some(arg))]);
      check(
        exp,
        "nullary constructor",
        Exp.constructor("N", Some(Some(nb(fn_ty())))),
        inst(Exp.constructor("N", Some(Some(nb(ty_a()))))),
      );
      /* So the comparability guard of `==` sees the function payload. */
      check(
        bool,
        "A(id) and B(id) are not comparable once instantiated",
        false,
        DHExp.ty_comparable(
          inst(ap("A", ty_a(), id())),
          inst(ap("B", ty_a(), id())),
        ),
      );
      check(
        bool,
        "A(1) and B(2) are comparable once instantiated at Int",
        true,
        DHExp.ty_comparable(
          DHExp.ty_subst(
            ~into_closures=false,
            Typ.int(),
            tp_a(),
            ap("A", ty_a(), Exp.int(1)),
          ),
          DHExp.ty_subst(
            ~into_closures=false,
            Typ.int(),
            tp_a(),
            ap("B", ty_a(), Exp.int(2)),
          ),
        ),
      );
    },
  ),
  test_case(
    "ty_subst avoids capture of a variable free in a constructor type",
    `Quick,
    () => {
      /* (typfun b -> A : (b/1 -> a) -> +A(b/1 -> a))[b/a]: the binder is
         renamed, and clear of `b/1`, which occurs only in the constructor's
         type. */
      let b1 = () => Language.Typ.temp(Var(TyVar_Util.renamed("b", 1)));
      let ctr = ty =>
        Exp.constructor(
          "A",
          Some(Some(Typ.arrow(ty, Typ.sum([variant("A", Some(ty))])))),
        );
      check(
        exp_type_alpha,
        "(typfun b -> A : (b/1 -> a) -> +A(b/1 -> a))[b/a]",
        Exp.typ_fun(
          TPat.var("c"),
          ctr(Typ.arrow(b1(), Typ.var("b"))),
          None,
        ),
        DHExp.ty_subst(
          ~into_closures=false,
          Typ.var("b"),
          tp_a(),
          Exp.typ_fun(tp_b(), ctr(Typ.arrow(b1(), ty_a())), None),
        ),
      );
    },
  ),
  test_case(
    "ty_subst with a non-variable type pattern is the identity",
    `Quick,
    () => {
      let e = Exp.asc(Exp.int(1), ty_a());
      check(
        bool,
        "returned as-is",
        true,
        phys_equal(
          e,
          DHExp.ty_subst(
            ~into_closures=false,
            Typ.int(),
            TPat.empty_hole(),
            e,
          ),
        ),
      );
    },
  ),
];

/* Comparability is symmetric, so every case is checked both ways round. */
let comparable = (msg, expected, d1, d2) => {
  check(bool, msg, expected, DHExp.ty_comparable(d1, d2));
  check(bool, msg ++ " (swapped)", expected, DHExp.ty_comparable(d2, d1));
};

/* An entry written `_=d`, which compares as a plain one does */
let unlabelled = d =>
  Grammar.Labeled(IdTagged.IdTag.fresh(), Label.explicit_non_label(), d);

let drv = (v, sort) =>
  Exp.drv_exp(
    Language.DrvGrammar.Exp(Drv.Exp.fresh(Language.DrvGrammar.Var(v))),
    sort,
  );

let ty_comparable_tests = [
  test_case(
    "ty_comparable: atoms compare only within a class",
    `Quick,
    () => {
      comparable("Int/Int", true, Exp.int(1), Exp.int(2));
      comparable("Bool/Bool", true, Exp.bool(true), Exp.bool(false));
      comparable("String/String", true, Exp.string("a"), Exp.string("b"));
      comparable("Float/Float", true, Exp.float(1.), Exp.float(2.));
      comparable("Int/Bool", false, Exp.int(1), Exp.bool(true));
      comparable("Float/Int", false, Exp.float(1.), Exp.int(1));
      comparable("SInt/SInt", true, Exp.sint(1), Exp.sint(2));
      comparable("SInt/Int", false, Exp.sint(1), Exp.int(1));
      comparable(
        "Nat/Nat",
        true,
        Exp.nat(Util.Bigint.of_int(1)),
        Exp.nat(Util.Bigint.of_int(2)),
      );
      comparable(
        "Nat/Int",
        false,
        Exp.nat(Util.Bigint.of_int(1)),
        Exp.int(1),
      );
    },
  ),
  test_case(
    "ty_comparable: derivation quotes compare by sort",
    `Quick,
    () => {
      comparable("same sort", true, drv("p", Prop), drv("q", Prop));
      comparable("different sort", false, drv("p", Prop), drv("p", Exp));
      comparable("quote/1", false, drv("p", Prop), Exp.int(1));
    },
  ),
  test_case(
    "ty_comparable: parentheses and projectors are transparent, casts must finish",
    `Quick,
    () => {
      comparable("(1)/2", true, Exp.parens(Exp.int(1)), Exp.int(2));
      comparable("1/(2)", true, Exp.int(1), Exp.parens(Exp.int(2)));
      comparable(
        "before the cast steps",
        false,
        Exp.asc(Exp.int(1), Typ.int()),
        Exp.int(2),
      );
      comparable(
        "after the cast steps",
        true,
        Ascriptions.cast(Exp.int(1), Typ.int()),
        Exp.int(2),
      );
      comparable(
        "1/(true : Bool)",
        false,
        Exp.int(1),
        Exp.asc(Exp.bool(true), Typ.bool()),
      );
      comparable("fold(1)/2", true, fold(Exp.int(1)), Exp.int(2));
      comparable("fold(1)/true", false, fold(Exp.int(1)), Exp.bool(true));
    },
  ),
  test_case(
    "ty_comparable: explicitly unlabelled elements are transparent",
    `Quick,
    () => {
      comparable(
        "(_=1)/(_=1)",
        true,
        Exp.tuple_entries([unlabelled(Exp.int(1))]),
        Exp.tuple_entries([unlabelled(Exp.int(1))]),
      );
      comparable(
        "(_=1, _=2)/(_=1, _=2)",
        true,
        Exp.tuple_entries([
          unlabelled(Exp.int(1)),
          unlabelled(Exp.int(2)),
        ]),
        Exp.tuple_entries([
          unlabelled(Exp.int(1)),
          unlabelled(Exp.int(2)),
        ]),
      );
      comparable(
        "(1, 2)/(_=1, _=2)",
        true,
        Exp.tuple([Exp.int(1), Exp.int(2)]),
        Exp.tuple_entries([
          unlabelled(Exp.int(1)),
          unlabelled(Exp.int(2)),
        ]),
      );
      comparable(
        "(_=1)/(_=true)",
        false,
        Exp.tuple_entries([unlabelled(Exp.int(1))]),
        Exp.tuple_entries([unlabelled(Exp.bool(true))]),
      );
    },
  ),
  test_case(
    "ty_comparable: functions and indeterminate forms are not",
    `Quick,
    () => {
      let f = Exp.fn(Pat.var("x"), Exp.var("x"), None, None);
      comparable("fun/fun", false, f, f);
      comparable("hole/1", false, Exp.empty_hole(), Exp.int(1));
      comparable("var/1", false, Exp.var("x"), Exp.int(1));
    },
  ),
  test_case(
    "ty_comparable: tuples compare pairwise and by length",
    `Quick,
    () => {
      comparable(
        "(1, true)/(2, false)",
        true,
        Exp.tuple([Exp.int(1), Exp.bool(true)]),
        Exp.tuple([Exp.int(2), Exp.bool(false)]),
      );
      comparable(
        "(1, true)/(true, 1)",
        false,
        Exp.tuple([Exp.int(1), Exp.bool(true)]),
        Exp.tuple([Exp.bool(true), Exp.int(1)]),
      );
      comparable(
        "length mismatch",
        false,
        Exp.tuple([Exp.int(1)]),
        Exp.tuple([Exp.int(1), Exp.int(2)]),
      );
    },
  ),
  test_case(
    "ty_comparable: list elements must all be mutually comparable",
    `Quick,
    () => {
      comparable(
        "[]/[]",
        true,
        Exp.list_lit(~ty=Typ.unknown(Internal), []),
        Exp.list_lit(~ty=Typ.unknown(Internal), []),
      );
      comparable(
        "[1, 2]/[3]",
        true,
        Exp.list_lit(~ty=Typ.unknown(Internal), [Exp.int(1), Exp.int(2)]),
        Exp.list_lit(~ty=Typ.unknown(Internal), [Exp.int(3)]),
      );
      comparable(
        "[1]/[true]",
        false,
        Exp.list_lit(~ty=Typ.unknown(Internal), [Exp.int(1)]),
        Exp.list_lit(~ty=Typ.unknown(Internal), [Exp.bool(true)]),
      );
      comparable(
        "[]/[1]",
        true,
        Exp.list_lit(~ty=Typ.unknown(Internal), []),
        Exp.list_lit(~ty=Typ.unknown(Internal), [Exp.int(1)]),
      );
    },
  ),
  test_case(
    "ty_comparable: labels compare by name",
    `Quick,
    () => {
      comparable("a/a", true, Exp.label_lit("a"), Exp.label_lit("a"));
      comparable("a/b", false, Exp.label_lit("a"), Exp.label_lit("b"));
      comparable(
        "a=1/a=2",
        true,
        Exp.tuple_entries([Exp.labeled("a", Exp.int(1))]),
        Exp.tuple_entries([Exp.labeled("a", Exp.int(2))]),
      );
      comparable(
        "a=1/b=1",
        false,
        Exp.tuple_entries([Exp.labeled("a", Exp.int(1))]),
        Exp.tuple_entries([Exp.labeled("b", Exp.int(1))]),
      );
    },
  ),
  test_case(
    "ty_comparable: constructors compare by their types",
    `Quick,
    () => {
      /* +A +B(Int) */
      let ab = () =>
        Typ.sum([variant("A", None), variant("B", Some(Typ.int()))]);
      /* +C +D */
      let cd = () => Typ.sum([variant("C", None), variant("D", None)]);
      /* +N +F(Int -> Int): a payload that is a function */
      let nf = () =>
        Typ.sum([
          variant("N", None),
          variant("F", Some(Typ.arrow(Typ.int(), Typ.int()))),
        ]);
      let ctr = (c, ty) => Exp.constructor(c, Some(Some(ty)));
      let ap = (c, arg_ty, sum, arg) =>
        Exp.ap(Forward, ctr(c, Typ.arrow(arg_ty, sum)), arg);
      comparable("A/A", true, ctr("A", ab()), ctr("A", ab()));
      comparable(
        "A/B(1)",
        true,
        ctr("A", ab()),
        ap("B", Typ.int(), ab(), Exp.int(1)),
      );
      comparable(
        "B(1)/B(2)",
        true,
        ap("B", Typ.int(), ab(), Exp.int(1)),
        ap("B", Typ.int(), ab(), Exp.int(2)),
      );
      comparable("different sums", false, ctr("A", ab()), ctr("C", cd()));
      comparable(
        "applied, different sums",
        false,
        ap("B", Typ.int(), ab(), Exp.int(1)),
        ctr("C", cd()),
      );
      comparable(
        "function payload in the sum",
        false,
        ctr("N", nf()),
        ctr("N", nf()),
      );
      let id = () => Exp.fn(Pat.var("x"), Exp.var("x"), None, None);
      comparable(
        "function payload applied",
        false,
        ap("F", Typ.arrow(Typ.int(), Typ.int()), nf(), id()),
        ap("F", Typ.arrow(Typ.int(), Typ.int()), nf(), id()),
      );
      /* +A +B(?) is consistent with +A +B(Int -> Int), but only the
         latter has a function: the guard must reject the pair whichever
         side carries the function type. */
      let ab_with = b_ty =>
        Typ.sum([variant("A", None), variant("B", Some(b_ty))]);
      let a_unknown = () => ctr("A", ab_with(Typ.unknown(Internal)));
      let a_fn = () => ctr("A", ab_with(Typ.arrow(Typ.int(), Typ.int())));
      comparable("A_unknown == A_fn", false, a_unknown(), a_fn());
      comparable(
        "untyped constructor",
        false,
        Exp.constructor("A", None),
        Exp.constructor("A", None),
      );
    },
  ),
];

/* Equality is symmetric, so every case is checked both ways round. */
let poly = (msg, expected, d1, d2) => {
  check(option(bool), msg, expected, DHExp.poly_equal(d1, d2));
  check(
    option(bool),
    msg ++ " (swapped)",
    expected,
    DHExp.poly_equal(d2, d1),
  );
};

let poly_equal_tests = [
  test_case(
    "poly_equal: atoms",
    `Quick,
    () => {
      poly("1 = 1", Some(true), Exp.int(1), Exp.int(1));
      poly("1 = 2", Some(false), Exp.int(1), Exp.int(2));
      poly("true = false", Some(false), Exp.bool(true), Exp.bool(false));
      poly("\"a\" = \"a\"", Some(true), Exp.string("a"), Exp.string("a"));
      poly("1. = 1.", Some(true), Exp.float(1.), Exp.float(1.));
      poly("1s = 1s", Some(true), Exp.sint(1), Exp.sint(1));
      poly("1s = 2s", Some(false), Exp.sint(1), Exp.sint(2));
      let nat = n => Exp.nat(Util.Bigint.of_int(n));
      poly("1n = 1n", Some(true), nat(1), nat(1));
      poly("1n = 2n", Some(false), nat(1), nat(2));
    },
  ),
  test_case(
    "poly_equal: atoms of different classes give None",
    `Quick,
    () => {
      poly("1 = true", None, Exp.int(1), Exp.bool(true));
      poly("1 = 1.", None, Exp.int(1), Exp.float(1.));
      poly("\"a\" = 1", None, Exp.string("a"), Exp.int(1));
      poly("1s = 1", None, Exp.sint(1), Exp.int(1));
      poly("1n = 1", None, Exp.nat(Util.Bigint.of_int(1)), Exp.int(1));
    },
  ),
  test_case(
    "poly_equal: derivation quotes",
    `Quick,
    () => {
      poly("p = p", Some(true), drv("p", Prop), drv("p", Prop));
      poly("p = q", Some(false), drv("p", Prop), drv("q", Prop));
      poly("p = 1", None, drv("p", Prop), Exp.int(1));
    },
  ),
  test_case(
    "poly_equal: indeterminate operands give None",
    `Quick,
    () => {
      poly("? = 1", None, Exp.empty_hole(), Exp.int(1));
      poly("x = 1", None, Exp.var("x"), Exp.int(1));
      poly(
        "fun = fun",
        None,
        Exp.fn(Pat.var("x"), Exp.var("x"), None, None),
        Exp.fn(Pat.var("x"), Exp.var("x"), None, None),
      );
    },
  ),
  test_case(
    "poly_equal: parentheses and projectors are transparent, casts must finish",
    `Quick,
    () => {
      poly("(1) = 1", Some(true), Exp.parens(Exp.int(1)), Exp.int(1));
      poly("1 = (2)", Some(false), Exp.int(1), Exp.parens(Exp.int(2)));
      poly(
        "before the cast steps",
        None,
        Exp.asc(Exp.int(1), Typ.int()),
        Exp.int(1),
      );
      poly(
        "after the cast steps",
        Some(true),
        Ascriptions.cast(Exp.int(1), Typ.int()),
        Exp.int(1),
      );
      poly("fold(1) = 1", Some(true), fold(Exp.int(1)), Exp.int(1));
      poly("fold(1) = 2", Some(false), fold(Exp.int(1)), Exp.int(2));
    },
  ),
  test_case(
    "poly_equal: explicitly unlabelled elements are transparent",
    `Quick,
    () => {
      poly(
        "(_=1) = (_=1)",
        Some(true),
        Exp.tuple_entries([unlabelled(Exp.int(1))]),
        Exp.tuple_entries([unlabelled(Exp.int(1))]),
      );
      poly(
        "(_=1, _=2) = (_=1, _=2)",
        Some(true),
        Exp.tuple_entries([
          unlabelled(Exp.int(1)),
          unlabelled(Exp.int(2)),
        ]),
        Exp.tuple_entries([
          unlabelled(Exp.int(1)),
          unlabelled(Exp.int(2)),
        ]),
      );
      poly(
        "(_=1, _=2) = (_=1, _=3)",
        Some(false),
        Exp.tuple_entries([
          unlabelled(Exp.int(1)),
          unlabelled(Exp.int(2)),
        ]),
        Exp.tuple_entries([
          unlabelled(Exp.int(1)),
          unlabelled(Exp.int(3)),
        ]),
      );
      poly(
        "(1, 2) = (_=1, _=2)",
        Some(true),
        Exp.tuple([Exp.int(1), Exp.int(2)]),
        Exp.tuple_entries([
          unlabelled(Exp.int(1)),
          unlabelled(Exp.int(2)),
        ]),
      );
    },
  ),
  test_case(
    "poly_equal: lists",
    `Quick,
    () => {
      let l = xs =>
        Exp.list_lit(~ty=Typ.unknown(Internal), List.map(~f=Exp.int, xs));
      poly("[1, 2] = [1, 2]", Some(true), l([1, 2]), l([1, 2]));
      poly("[1, 2] = [2, 1]", Some(false), l([1, 2]), l([2, 1]));
      poly("[1] = [1, 2]", Some(false), l([1]), l([1, 2]));
      poly("[] = []", Some(true), l([]), l([]));
      poly(
        "[?] = [1]",
        None,
        Exp.list_lit(~ty=Typ.unknown(Internal), [Exp.empty_hole()]),
        Exp.list_lit(~ty=Typ.unknown(Internal), [Exp.int(1)]),
      );
      poly(
        "[0, ?] = [1, 1]",
        Some(false),
        Exp.list_lit(
          ~ty=Typ.unknown(Internal),
          [Exp.int(0), Exp.empty_hole()],
        ),
        Exp.list_lit(~ty=Typ.unknown(Internal), [Exp.int(1), Exp.int(1)]),
      );
      poly(
        "[?, 0] = [1, 1]",
        Some(false),
        Exp.list_lit(
          ~ty=Typ.unknown(Internal),
          [Exp.empty_hole(), Exp.int(0)],
        ),
        Exp.list_lit(~ty=Typ.unknown(Internal), [Exp.int(1), Exp.int(1)]),
      );
    },
  ),
  test_case(
    "poly_equal: tuples",
    `Quick,
    () => {
      poly(
        "(1, true) = (1, true)",
        Some(true),
        Exp.tuple([Exp.int(1), Exp.bool(true)]),
        Exp.tuple([Exp.int(1), Exp.bool(true)]),
      );
      poly(
        "(1, true) = (1, false)",
        Some(false),
        Exp.tuple([Exp.int(1), Exp.bool(true)]),
        Exp.tuple([Exp.int(1), Exp.bool(false)]),
      );
      poly(
        "(?, 0) = (1, 1)",
        Some(false),
        Exp.tuple([Exp.empty_hole(), Exp.int(0)]),
        Exp.tuple([Exp.int(1), Exp.int(1)]),
      );
    },
  ),
  test_case(
    "poly_equal: modules",
    `Quick,
    () => {
      let mod_of = bindings =>
        Exp.module_(
          List.map(bindings, ~f=((x, v)) =>
            Language.Mod.fresh(ModVal(x, v))
          ),
        );
      let ap = (c, d) => Exp.ap(Forward, Exp.constructor(c, None), d);
      poly(
        "{ a=0; b=1 } = { b=1; a=0 }",
        Some(true),
        mod_of([("a", Exp.int(0)), ("b", Exp.int(1))]),
        mod_of([("b", Exp.int(1)), ("a", Exp.int(0))]),
      );
      poly(
        "{ a=0; b=A(1) } = { a=1; b=A(true) }",
        Some(false),
        mod_of([("a", Exp.int(0)), ("b", ap("A", Exp.int(1)))]),
        mod_of([("a", Exp.int(1)), ("b", ap("A", Exp.bool(true)))]),
      );
      poly(
        "{ a=0; b=A(1) } = { b=A(true); a=1 }",
        Some(false),
        mod_of([("a", Exp.int(0)), ("b", ap("A", Exp.int(1)))]),
        mod_of([("b", ap("A", Exp.bool(true))), ("a", Exp.int(1))]),
      );
      poly(
        "{ a=0; b=A(1) } = { a=0; b=A(true) }",
        None,
        mod_of([("a", Exp.int(0)), ("b", ap("A", Exp.int(1)))]),
        mod_of([("a", Exp.int(0)), ("b", ap("A", Exp.bool(true)))]),
      );
    },
  ),
  test_case(
    "poly_equal: labels",
    `Quick,
    () => {
      poly("a = a", Some(true), Exp.label_lit("a"), Exp.label_lit("a"));
      poly("a = b", None, Exp.label_lit("a"), Exp.label_lit("b"));
      poly(
        "a=1 = a=1",
        Some(true),
        Exp.tuple_entries([Exp.labeled("a", Exp.int(1))]),
        Exp.tuple_entries([Exp.labeled("a", Exp.int(1))]),
      );
      poly(
        "a=1 = a=2",
        Some(false),
        Exp.tuple_entries([Exp.labeled("a", Exp.int(1))]),
        Exp.tuple_entries([Exp.labeled("a", Exp.int(2))]),
      );
      poly(
        "a=1 = b=1",
        None,
        Exp.tuple_entries([Exp.labeled("a", Exp.int(1))]),
        Exp.tuple_entries([Exp.labeled("b", Exp.int(1))]),
      );
    },
  ),
  test_case(
    "poly_equal: constructors and their applications",
    `Quick,
    () => {
      let ctr = c => Exp.constructor(c, None);
      let ap = (c, d) => Exp.ap(Forward, ctr(c), d);
      poly("A = A", Some(true), ctr("A"), ctr("A"));
      poly("A = B", Some(false), ctr("A"), ctr("B"));
      poly(
        "A(1) = A(1)",
        Some(true),
        ap("A", Exp.int(1)),
        ap("A", Exp.int(1)),
      );
      poly(
        "A(1) = A(2)",
        Some(false),
        ap("A", Exp.int(1)),
        ap("A", Exp.int(2)),
      );
      poly(
        "A(1) = B(1)",
        Some(false),
        ap("A", Exp.int(1)),
        ap("B", Exp.int(1)),
      );
      /* Different constructors decide it, whatever their arguments. */
      poly(
        "A(1) = B(true)",
        Some(false),
        ap("A", Exp.int(1)),
        ap("B", Exp.bool(true)),
      );
      poly(
        "A(?) = B(1)",
        Some(false),
        ap("A", Exp.empty_hole()),
        ap("B", Exp.int(1)),
      );
      poly("A = B(1)", Some(false), ctr("A"), ap("B", Exp.int(1)));
      poly("A(1) = A", Some(false), ap("A", Exp.int(1)), ctr("A"));
      poly(
        "A(?) = A(1)",
        None,
        ap("A", Exp.empty_hole()),
        ap("A", Exp.int(1)),
      );
      poly(
        "f(1) = f(1)",
        None,
        Exp.ap(Forward, Exp.var("f"), Exp.int(1)),
        Exp.ap(Forward, Exp.var("f"), Exp.int(1)),
      );
    },
  ),
];

let show_exp = (e: Exp.t): string =>
  Haz3lcore.(
    ExpToSegment.exp_to_segment(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~settings={
        ...ExpToSegment.Settings.of_core(~inline=true, CoreSettings.off),
        show_ascriptions: true,
      },
      e,
    )
    |> Printer.of_segment(~holes="?")
  );

let eval_shown = (src: string): string => {
  let z = Haz3lcore.Parser.to_zipper(~root=Exp, src) |> Option.value_exn;
  let term = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let (_, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let (result, _) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  result |> show_exp;
};

let syn_type_of = (src: string): string => {
  let z = Haz3lcore.Parser.to_zipper(~root=Exp, src) |> Option.value_exn;
  let term = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  switch (Id.Map.find_exn(info_map, DHExp.rep_id(term))) {
  | InfoExp({ syn_ty, _ }) => Language.Typ.pretty_print(syn_ty)
  | _ => fail("expected InfoExp")
  };
};

let eval_probe_sample = (src: string): Sample.t => {
  let z = Haz3lcore.Parser.to_zipper(~root=Exp, src) |> Option.value_exn;
  let term = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let (info_map, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let targets = Test_Evaluator_Prelude.targets_of_zipper(z, info_map);
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(targets),
      ~env=Builtins.env_init,
      elab,
    );
  let samples =
    EvaluatorState.get_probes(state)
    |> Sample.Map.fold((_, ss, acc) => ss @ acc, _, []);
  List.hd_exn(samples);
};

let explicit_nonlabel_value_tests = [
  test_case(
    "finished multi-entry tuple values drop _=",
    `Quick,
    () => {
      check(
        string,
        "typed tuple value",
        "(a=1, 2)",
        eval_shown("let p : (a=Int, Int) = (1, _=2) in p"),
      );
      check(
        string,
        "tuple extension value",
        {|(name="Alice", age=30, "Engineer")|},
        eval_shown(
          {|let base = (name="Alice", age=30) in base ... (_="Engineer")|},
        ),
      );
      check(
        string,
        "tuple extension type",
        "(name=String, age=Int, String)",
        syn_type_of(
          {|let base = (name="Alice", age=30) in base ... (_="Engineer")|},
        ),
      );
      check(
        string,
        "tuple extension with empty keeps singleton _= value",
        {|(_="Engineer")|},
        eval_shown({|() ... (_="Engineer")|}),
      );
      check(
        string,
        "tuple extension with empty keeps singleton _= type",
        "(_=String)",
        syn_type_of({|() ... (_="Engineer")|}),
      );
      check(
        string,
        "list of tuples",
        "[(a=1, 2), (a=3, 4)]",
        eval_shown("let xs : [(a=Int, Int)] = [(1, _=2), (3, _=4)] in xs"),
      );
      check(
        string,
        "nested tuples",
        "(a=(x=1, 2), 3)",
        eval_shown("let p : (a=(x=Int, Int), Int) = ((1, _=2), _=3) in p"),
      );
      check(
        string,
        "nested inside single-entry tuple",
        "(_=(1, 2))",
        eval_shown("(_=(1, _=2))"),
      );
      check(
        string,
        "inside constructor value",
        "A(1, 2)",
        eval_shown("type T = + A((Int, Int)) in A((1, _=2))"),
      );
    },
  ),
  test_case(
    "singleton, unfinished tuples, and casts behave soundly",
    `Quick,
    () => {
      check(string, "singleton tuple", "(_=1)", eval_shown("(_=1)"));
      /* A tuple with a hole drops _=, stays Indet, and does not step again. */
      let hole_res = {
        let z =
          Haz3lcore.Parser.to_zipper(~root=Exp, "(1, _=?)")
          |> Option.value_exn;
        let term = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
        let (_, elab) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
        fst(Evaluator.evaluate(~env=Builtins.env_init, elab));
      };
      check(string, "hole in tuple drops _=", "(1, ?)", show_exp(hole_res));
      check(
        bool,
        "hole in tuple is still Indet",
        true,
        Poly.equal(
          ValueChecker.check_value(Environment.empty, hole_res),
          ValueChecker.Indet,
        ),
      );
      check(
        bool,
        "hole in tuple does not step again",
        true,
        switch (
          EvaluatorStep.get_status(
            ~settings=CoreSettings.on,
            hole_res,
            Builtins.env_init,
          )
        ) {
        | AvailableSteps([]) => true
        | _ => false
        },
      );
      check(
        string,
        "label hole in tuple keeps _=",
        "(?=1, _=2)",
        eval_shown("(?=1, _=2)"),
      );
      check(
        string,
        "stuck cast inside tuple drops _=",
        "(1, 2:Bool)",
        eval_shown("(1, _=(2 : Bool))"),
      );
      check(
        string,
        "partial application with hole drops _=",
        "(1, ^^fold((fun (x, y):(?, ?) -> x + y))(?, _))",
        eval_shown("let f = fun (x, y) -> x + y in (1, _=f(?, _))"),
      );
      check(
        string,
        "cast to labeled type stays stuck after dropping _=",
        "(a=1, 2):(a=Int, b=Int)",
        eval_shown("let p : (a=Int, b=Int) = (1, _=2) in p"),
      );
      check(
        string,
        "cast through ? to labeled type stays stuck",
        "(1, 2):(a=Int, b=Int)",
        eval_shown("let x : ? = (1, _=2) in (x : (a=Int, b=Int))"),
      );
      /* Dropping _= does not walk entry values: the steps and nodes of
         `(k, xs)` and at most one more of each per tuple. */
      let loop_work = (~entry: string, n: int): (int, int) => {
        let src =
          Printf.sprintf(
            "let mk : (Int, [Int]) -> [Int] = fun (n, acc) -> if n == 0 then acc else mk(n - 1, n :: acc) in let xs = mk(%d, []) in let loop : Int -> Int = fun k -> if k == 0 then 0 else let _ = (k, %s) in loop(k - 1) in loop(%d)",
            n,
            entry,
            n,
          );
        let z =
          Haz3lcore.Parser.to_zipper(~root=Exp, src) |> Option.value_exn;
        let term = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
        let (elab, eval_info) = StandaloneProgram.prepare(term);
        let before = IdTagged.built^;
        let (_, steps) =
          Evaluator.evaluate_counting_work(
            ~eval_info,
            ~env=Builtins.env_init,
            elab,
          );
        (steps, IdTagged.built^ - before);
      };
      let n = 40;
      let (plain_steps, plain_nodes) = loop_work(~entry="xs", n);
      let (nonlabel_steps, nonlabel_nodes) = loop_work(~entry="_=xs", n);
      check(
        bool,
        "loop steps within one step per tuple",
        true,
        nonlabel_steps >= plain_steps && nonlabel_steps <= plain_steps + n,
      );
      check(
        bool,
        "loop builds at most one more node per tuple",
        true,
        nonlabel_nodes >= plain_nodes && nonlabel_nodes <= plain_nodes + n,
      );
      /* In the stepper, an unstepped entry runs before _= is dropped. */
      let z =
        Haz3lcore.Parser.to_zipper(~root=Exp, "(1 + 1, _=2)")
        |> Option.value_exn;
      let term = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
      let (_, elab) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
      let rec auto_steps = (e: Exp.t): (Exp.t, list(EvaluatorStep.step)) =>
        switch (
          EvaluatorStep.get_status(
            ~settings=CoreSettings.on,
            e,
            Builtins.env_init,
          )
        ) {
        | AutoStep(step) =>
          auto_steps(EvaluatorStep.take_step(step) |> Option.value_exn)
        | AvailableSteps(steps) => (e, steps)
        };
      let (before_add, steps1) = auto_steps(elab);
      check(
        string,
        "before 1 + 1, keeps _=",
        "(1 + 1, _=2)",
        show_exp(before_add),
      );
      check(int, "one available step on 1 + 1", 1, List.length(steps1));
      let after1 =
        EvaluatorStep.take_step(List.hd_exn(steps1)) |> Option.value_exn;
      check(
        string,
        "right after 1 + 1, before auto-step",
        "(2, _=2)",
        show_exp(after1),
      );
      let (final, steps2) = auto_steps(after1);
      check(
        string,
        "last stepper line is (2, 2)",
        "(2, 2)",
        show_exp(final),
      );
      check(int, "finished", 0, List.length(steps2));
    },
  ),
  test_case(
    "A probe stays on the value when a type inserts a label", `Quick, () => {
    List.iter(
      [
        "^^probe(1) : (a=Int)",
        "^^probe(1) : (a=(b=Int))",
        "let n : (a=Int) = ^^probe(1) in n",
        "(fun x : (a=Int) -> x)(^^probe(1))",
        "[^^probe(1)] : [(a=Int)]",
      ],
      ~f=src => {
        let s = eval_probe_sample(src);
        check(string, src, "1", Haz3lcore.ProbeText.format_value(s.value));
      },
    )
  }),
  test_case(
    "probe samples show no _= on evaluated multi-entry tuples",
    `Quick,
    () => {
      let utility = Haz3lcore.ProjectorInfo.utility_shown;
      let s =
        eval_probe_sample("let p : (a=Int, Int) = (1, _=2) in ^^probe(p)");
      check(
        string,
        "ProbeText.format_value",
        "(a=1, 2)",
        Haz3lcore.ProbeText.format_value(s.value),
      );
      let (chip_seg, _) =
        Haz3lcore.ProbeUtil.abbreviated_seg_of(utility, 50, s.value);
      check(
        string,
        "ProbeUtil.abbreviated_seg_of",
        "(a=1, 2)",
        utility.seg_to_string(chip_seg),
      );
      let ext =
        eval_probe_sample(
          {|let base = (name="Alice", age=30) in ^^probe(base ... (_="Engineer"))|},
        );
      check(
        string,
        "extended tuple in ProbeText",
        {|(name="Alice", age=30, "Engineer")|},
        Haz3lcore.ProbeText.format_value(ext.value),
      );
      let hole = eval_probe_sample("^^probe((1, _=?))");
      check(
        string,
        "tuple with hole in ProbeText drops _=",
        "(1, ?)",
        Haz3lcore.ProbeText.format_value(hole.value),
      );
    },
  ),
];

let tests = (
  "DHExp",
  strip_tests
  @ assign_name_tests
  @ ty_subst_tests
  @ ty_comparable_tests
  @ poly_equal_tests
  @ explicit_nonlabel_value_tests,
);
