/* Implicit quantification (#1270, ImplicitQuantification): a lowercase
   type variable that nothing binds is quantified at the nearest annotated
   binding, and a term checked against a `poly` gets an implicit `typfun`. */
open Alcotest;
open Language;
open Test_Statics_Prelude;

/* As in Test_Statics_Prelude, but read at once: the tests are of types, and
   have many programs. */
let parse_exp = AtOnce.exp;

let marks = (~parse=parse_exp, src: string): list(Mark.t) =>
  statics(parse(src)) |> errors |> List.concat_map(~f=snd);

/* The program's type, printed, with the implicit quantifiers shown. */
let typ_of = (src: string): string => {
  let exp = parse_exp(src);
  switch (type_of(~static_map=statics(exp), exp)) {
  | Some(ty) => Typ.pretty_print(ty)
  | None => "no type"
  };
};

/* The same, as the display shows it with the setting off. */
let shown_typ_of = (src: string): string => {
  let exp = parse_exp(src);
  switch (type_of(~static_map=statics(exp), exp)) {
  | Some(ty) => Typ.pretty_print(ImplicitQuantification.strip_typ(ty))
  | None => "no type"
  };
};

/* What the program's static errors say, without the terms they are on. */
let messages = (src: string): list(string) => {
  let intro = "Nature of error: ";
  Haz3lcore.ErrorPrint.all(statics(parse_exp(src)))
  |> List.map(~f=error =>
       switch (String.substr_index(error, ~pattern=intro)) {
       | Some(i) => String.drop_prefix(error, i + String.length(intro))
       | None => error
       }
     );
};

/* Whether the program's type is an implicit `poly`. */
let implicit_poly = (src: string): bool => {
  let exp = parse_exp(src);
  switch (type_of(~static_map=statics(exp), exp)) {
  | Some(ty) =>
    Option.is_some(ImplicitQuantification.split_implicit_poly(ty))
  | None => false
  };
};

let no_errors = (~parse=parse_exp, src: string) =>
  check(
    list(testable_issue),
    src,
    [],
    List.map(~f=m => Marks([m]), marks(~parse, src)),
  );

let has_error = (src: string) =>
  check(bool, src ++ " has an error", true, !List.is_empty(marks(src)));

let free_tvar = (name: string): Mark.t => TypFreeTypeVariable(name);

/* The type abstractions and `poly` types in the elaboration: their binder
   names, and whether implicit quantification inserted them. */
let elab_binders =
    (src: string): (list((string, bool)), list((string, bool))) => {
  let (_, elab) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      parse_exp(src),
    );
  let typfuns = ref([]);
  let polys = ref([]);
  let entry = (tp: TPat.t) => (
    Typ.pretty_print_tvar(tp),
    ImplicitQuantification.is_implicit_tpat(tp),
  );
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          | TypFun(tp, _, _) => typfuns := [entry(tp), ...typfuns^]
          /* only these nodes are collected; map_term visits every node */
          | _ => ()
          };
          continue(e);
        },
      ~f_typ=
        (continue, t) => {
          switch (t.term) {
          | Poly(tp, _) => polys := [entry(tp), ...polys^]
          /* only these nodes are collected; map_term visits every node */
          | _ => ()
          };
          continue(t);
        },
      elab,
    );
  (List.rev(typfuns^), List.rev(polys^));
};

let binders = list(pair(string, bool));

/* The ids of the implicit `typfun`s in the elaboration, and of their
   binders, as strings. */
let implicit_typfun_ids = (exp: Exp.t): list(string) => {
  let (_, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
  let ids = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          | TypFun(tp, _, _) when ImplicitQuantification.is_implicit_tpat(tp) =>
            /* (a single binder is the binder list itself) */
            let tpat_ids =
              List.concat_map([tp, ...TPat.binders_of(tp)], ~f=tp =>
                IdTagged.(own_ids(ids(tp)))
              )
              |> List.map(~f=Id.to_string)
              |> List.dedup_and_sort(~compare=String.compare);
            ids :=
              ids^ @ List.map(~f=Id.to_string, IdTagged.ids(e)) @ tpat_ids;
          /* only these nodes are collected; map_term visits every node */
          | _ => ()
          };
          continue(e);
        },
      elab,
    );
  ids^;
};

let distinct = (ids: list(string)): bool =>
  !List.contains_dup(ids, ~compare=String.compare);

let free_a = (src: string) =>
  check(
    list(testable_issue),
    src,
    [Marks([free_tvar("a")])],
    List.map(~f=m => Marks([m]), marks(src)),
  );

let typ_var = (name: string): Typ.t =>
  Typ.fresh(Var(TyVar.of_written(name)));

let tpat_var = (name: string): TPat.t =>
  TPat.fresh(Var(TyVar.of_written(name)));

/* Whether each form of expression gets an implicit `typfun` where a `poly`
   is expected. */
let exp_forms: list((string, bool, Exp.term)) = {
  let e = Exp.fresh(EmptyHole);
  let one = Exp.fresh(Atom(Int(Bigint.of_int(1))));
  let p = Pat.fresh(Var("x"));
  let t = Typ.fresh(Atom(Int));
  let items = [Mod.fresh(ModLet(p, one))];
  [
    ("a hole", true, EmptyHole),
    ("a literal", true, Atom(Bool(true))),
    ("a list", true, ListLit(([one], Typ.unsettled))),
    ("a cons", true, Cons(one, e, Typ.unsettled)),
    ("a tuple", true, Tuple([Unlabeled(one), Unlabeled(e)])),
    ("a function", true, Fun(p, e, None, None)),
    ("a module", true, Module(items)),
    ("a constructor", true, Constructor("None", None)),
    (
      "an applied constructor",
      true,
      Ap(Forward, Exp.fresh(Constructor("Some", None)), one),
    ),
    ("an application", false, Ap(Forward, Exp.fresh(Var("f")), one)),
    ("a variable", false, Var("x")),
    ("a typfun", false, TypFun(tpat_var("a"), e, None)),
    ("a let", false, Let(p, one, e)),
    ("an import", false, Import(e, e)),
    ("a module binding", false, ModuleExp(MPat.fresh(Var("M")), e, e)),
    ("a type alias", false, TyAlias(tpat_var("T"), t, e)),
    ("a use", false, Use(t, e)),
    ("an if", false, If(e, e, e)),
    ("a case", false, Match(e, [(p, e)])),
    ("a sequence", false, Seq(e, e)),
    ("a test", false, Test(e)),
    ("a hinted test", false, HintedTest(e, e)),
    ("a theorem", false, Theorem(Hyp.fresh(Var("t")), e, e)),
    ("a forall", true, Forall(p, e)),
    ("a fixpoint", false, FixF(p, e, None)),
    ("parentheses", false, Parens(one)),
    ("an ascription", false, Asc(one, t)),
    ("a type application", false, TypAp(e, t)),
    (
      "a partial application",
      true,
      DeferredAp(e, [Unlabeled(Exp.fresh(Deferral(InAp)))]),
    ),
    ("a deferral", false, Deferral(InAp)),
    ("a projection", false, Dot(e, Label.temp(Label("l")))),
    ("a label", false, LabelLit("l")),
    ("a tuple of one label", true, Tuple([TupleEntry.labeled("l", e)])),
    ("a tuple extension", true, TupleExtension(e, e)),
    ("a concatenation", true, ListConcat(e, e, Typ.unsettled)),
    ("a unary operation", true, UnOp(Int(Minus), one)),
    ("a binary operation", true, BinOp(Int(Plus), one, one)),
    ("a builtin", false, BuiltinFun("string_of_int")),
    ("a livelit", false, LivelitName("slider")),
    ("a closure", false, Closure(Environment.empty, e)),
    ("undefined", false, Undefined),
    ("invalid text", false, Invalid("$")),
    ("a multihole", false, MultiHole([])),
  ];
};

let wrapped = (~ctx=Builtins.ctx_init(Some(Int)), ~ana, e): option(Exp.t) =>
  ImplicitQuantification.(
    wrap_exp(~ctx, ~ana, ~own=[], ~scope=empty_scope, ~chain=empty_chain, e)
  )
  |> Option.map(~f=fst);

let poly_of = (names: list(string), body: Typ.t): Typ.t => {
  let binder =
    switch (names) {
    | [name] => tpat_var(name)
    | []
    | [_, _, ..._] => TPat.fresh(Tuple(List.map(names, ~f=tpat_var)))
    };
  Typ.fresh(Poly(binder, body));
};

/* The variables quantified in each form of type, all over `a`, `b` and the
   unquantifiable `T`. */
let typ_forms: list((string, list(Typ.t), Typ.t)) = {
  let (a, b, t) = (typ_var("a"), typ_var("b"), typ_var("T"));
  let l = Typ.fresh(Label("l"));
  let sum = args => Typ.fresh(Sum(args));
  let prod = tys =>
    Typ.fresh(Prod(List.map(tys, ~f=ty => Grammar.Unlabeled(ty))));
  let field = ty => Typ.fresh(Prod([TupleEntry.labeled("l", ty)]));
  [
    ("a variable", [a], a),
    ("an uppercase name", [], t),
    ("a hole", [], Typ.fresh(Unknown(Internal))),
    ("a base type", [], Typ.fresh(Atom(Int))),
    ("a list", [a], Typ.fresh(List(a))),
    ("an arrow", [b, a], Typ.fresh(Arrow(b, a))),
    ("a tuple", [b, a], prod([b, a, typ_var("b")])),
    ("parentheses", [a], Typ.fresh(Parens(a))),
    ("a labeled tuple", [a], field(a)),
    ("a label", [], l),
    ("a deferral", [], Typ.fresh(Deferral)),
    (
      "a projection",
      [a],
      Typ.fresh(ProdProjection(field(a), Label.temp(Label("l")))),
    ),
    ("an extension", [a, b], Typ.fresh(ProdExtension(a, b))),
    (
      "a sum",
      [a, b],
      sum([
        Variant("None", ConstructorMap.empty_variant_ann, None),
        Variant("Some", ConstructorMap.empty_variant_ann, Some(a)),
        BadEntry(b),
      ]),
    ),
    ("a type application", [a], Typ.fresh(TypParamAp(t, a))),
    (
      /* `f` in `f(a)` is a type function, not a type */
      "a variable applied",
      [a],
      Typ.fresh(TypParamAp(Typ.fresh(Parens(b)), a)),
    ),
    (
      "an applied type function",
      [b, a],
      Typ.fresh(TypParamAp(Typ.fresh(TypAbs(tpat_var("c"), b)), a)),
    ),
    (
      "several type arguments",
      [b, a],
      Typ.fresh(TypParamAp(t, Typ.fresh(TypTuple([b, a])))),
    ),
    (
      "a poly",
      [b],
      Typ.fresh(Poly(tpat_var("a"), Typ.fresh(Arrow(a, b)))),
    ),
    (
      "a recursive type",
      [b],
      Typ.fresh(Rec(tpat_var("a"), Typ.fresh(Arrow(a, b)))),
    ),
    (
      /* a binder scopes over its own body only */
      "a variable free beside a binder of its name",
      [a],
      prod([Typ.fresh(Poly(tpat_var("a"), typ_var("a"))), a]),
    ),
  ];
};

let tests = (
  "Statics.ImplicitQuantification",
  [
    test_case(
      "a module path does not use an outer poly variable with its root's name",
      `Quick,
      () => {
        let around = body =>
          "let id : poly a -> (a -> a) = fun x -> x in let f : poly a -> (a -> a) = "
          ++ body
          ++ " in f";
        List.iter(
          [
            "module a = { type T = Int } in let _ : (a).T = 1 in id",
            "let a = { type T = Int } in let _ : ((a)).T = 1 in id",
            "let _ : { module a : { type T = Int }; let x : a.T } = { module a = { type T = Int }; let x = 1 } in id",
            "let _ : { let a : { type T = Int }; let x : (a).T } = { let a = { type T = Int }; let x = 1 } in id",
          ],
          ~f=body =>
          no_errors(around(body))
        );
        let stepped = src =>
          Exp.map_term(
            ~f_mod=
              (continue, item) =>
                switch (item.term) {
                | ModuleMod(_, value) => {
                    ...item,
                    term: ModVal("a", value),
                  }
                | _ => continue(item)
                },
            parse_exp(src),
          );
        no_errors(
          ~parse=stepped,
          around(
            "let _ = { module a = { type T = Int }; let x : a.T = 1 } in id",
          ),
        );
      },
    ),
    test_case("a type alias quantifies nothing", `Quick, () =>
      List.iter(
        [
          "type F(x) = x -> a in let f : F(Int) = fun y -> 2 in f(1)",
          "type F(x) = (l = x -> a) in let f : F(Int) = fun y -> 2 in f.l(1)",
        ],
        ~f=free_a,
      )
    ),
    test_case(
      "a labeled tuple under an implicit typfun has one type at all its tiles",
      `Quick,
      () => {
        let exp =
          parse_exp("let t : (l = a -> a, n = Int) = (l = ?, n = 1) in t");
        let map = statics(exp);
        switch (exp.term) {
        | Let(_, def, _) =>
          let tuple = Exp.strip_wrappers(def);
          let types =
            List.map(Exp.info_ids(tuple), ~f=id =>
              switch (Statics.Map.lookup_exp(id, map)) {
              | Some(info) => Typ.pretty_print(info.elab_syn_ty)
              | None => "no info"
              }
            );
          check(
            list(string),
            "the types at the comma and at each =",
            ["poly a -> (l=?, n=Int)"],
            List.dedup_and_sort(types, ~compare=String.compare),
          );
          check(bool, "it has = tiles", true, List.length(types) > 1);
        /* whatever else a changed parser made of it, the test is void */
        | _ => fail("not a let")
        };
      },
    ),
    test_case(
      "the forms that get an implicit typfun where a poly is expected",
      `Quick,
      () => {
        let ana = poly_of(["a"], typ_var("a"));
        List.iter(
          exp_forms,
          ~f=((name, expected, term)) => {
            let e = Exp.fresh(term);
            switch (wrapped(~ana, e)) {
            | Some({ term: TypFun(tp, body, _), _ }) =>
              check(bool, name, expected, true);
              check(bool, name ++ ": the form", true, Poly.equal(body, e));
              check(
                bool,
                name ++ ": the binder is an implicit a",
                true,
                ImplicitQuantification.is_implicit_tpat(tp)
                && String.equal(Typ.pretty_print_tvar(tp), "a"),
              );
            | Some(_) => fail(name ++ " is wrapped in something else")
            | None => check(bool, name, expected, false)
            };
          },
        );
      },
    ),
    test_case(
      "no form gets a typfun where another type is expected",
      `Quick,
      () => {
        let not_poly =
          List.filter(typ_forms, ~f=((_, _, t)) =>
            switch (t.term) {
            | Poly(_) => false
            /* every form but the one this test leaves out */
            | _ => true
            }
          );
        List.iter(not_poly, ~f=((name, _, ana)) =>
          List.iter(exp_forms, ~f=((form, _, term)) =>
            check(
              bool,
              form ++ " against " ++ name,
              true,
              Option.is_none(wrapped(~ana, Exp.fresh(term))),
            )
          )
        );
      },
    ),
    test_case(
      "a term with nothing inserted is shown as it is",
      `Quick,
      () => {
        List.iter(
          exp_forms,
          ~f=((name, _, term)) => {
            let e = Exp.fresh(term);
            check(
              bool,
              name,
              true,
              Poly.equal(ImplicitQuantification.strip_exp(e), e),
            );
            check(
              bool,
              name ++ " is not an inserted type application",
              false,
              ImplicitQuantification.is_implicit_typap(e),
            );
            /* nor is one written on it */
            check(
              bool,
              name ++ ", applied to a type",
              false,
              ImplicitQuantification.is_implicit_typap(
                Exp.fresh(TypAp(e, typ_var("a"))),
              ),
            );
          },
        );
        List.iter(typ_forms, ~f=((name, _, t)) =>
          check(
            bool,
            name,
            true,
            Poly.equal(ImplicitQuantification.strip_typ(t), t),
          )
        );
      },
    ),
    test_case("the variables quantified in each form of type", `Quick, () =>
      List.iter(
        typ_forms,
        ~f=((name, first_uses, t)) => {
          let expected =
            List.map(first_uses, ~f=use =>
              switch (Typ.term_of(use)) {
              | Var(x) => TyVar.written(x)
              /* The first use of a variable is one. */
              | _ => fail("no variable")
              }
            );
          check(
            list(pair(string, option(testable(Id.pp, Id.equal)))),
            name ++ ", each with its first use",
            List.map2_exn(expected, first_uses, ~f=(x, use) =>
              (x, Some(Typ.rep_id(use)))
            ),
            ImplicitQuantification.free_tvars(~ctx=Ctx.empty, [t]),
          );
          /* The annotation of a `let` is quantified over just those. */
          let p = Pat.fresh(Asc(Pat.fresh(Var("x")), t));
          switch (
            fst(ImplicitQuantification.quantify_pat(~ctx=Ctx.empty, p)).term
          ) {
          | Asc(_, { term: Poly(tp, body), _ })
              when ImplicitQuantification.is_implicit_tpat(tp) =>
            check(
              list(string),
              name ++ ": poly",
              expected,
              List.map(TPat.tyvars_of(tp), ~f=TyVar.written),
            );
            check(bool, name ++ ": body", true, phys_equal(body, t));
          /* whatever else comes back has no implicit `poly` around the
             annotation, so no variable was quantified */
          | _ => check(list(string), name ++ ": no poly", expected, [])
          };
        },
      )
    ),
    test_case(
      "only a pattern that names the whole value is quantified", `Quick, () =>
      List.iter(
        [
          ("let x : a = ? in ?", true),
          ("let _ : a = ? in ?", true),
          ("let ((x) : a) = ? in ?", true),
          ("let (x, y) : (a, a) = ? in ?", false),
          ("let (x : a, y) = ? in ?", false),
          ("let [x] : [a] = ? in ?", false),
          ("let [x : a] = ? in ?", false),
          ("let h :: t : [a] = ? in ?", false),
          ("let Some(x) : Option(a) = ? in ?", false),
          ("let Some(x : a) = ? in ?", false),
          ("let None : Option(a) = ? in ?", false),
          ("let 1 : a = ? in ?", false),
          ("let ? : a = ? in ?", false),
        ],
        ~f=((src, expected)) => {
          let (typfuns, _) = elab_binders(src);
          check(bool, src, expected, !List.is_empty(typfuns));
          check(
            bool,
            src ++ ": a is unbound",
            !expected,
            List.mem(marks(src), free_tvar("a"), ~equal=Poly.equal),
          );
        },
      )
    ),
    test_case(
      "a poly whose binders are not distinct names gets no typfun",
      `Quick,
      () => {
        let hole = Exp.fresh(EmptyHole);
        let gets = binder =>
          Option.is_some(
            wrapped(~ana=Typ.fresh(Poly(binder, typ_var("a"))), hole),
          );
        let tuple = binders => TPat.fresh(Tuple(binders));
        check(
          bool,
          "a, b",
          true,
          gets(tuple([tpat_var("a"), tpat_var("b")])),
        );
        check(
          bool,
          "a, a",
          false,
          gets(tuple([tpat_var("a"), tpat_var("a")])),
        );
        check(
          bool,
          "a, ?",
          false,
          gets(tuple([tpat_var("a"), TPat.fresh(EmptyHole)])),
        );
        check(bool, "?", false, gets(TPat.fresh(EmptyHole)));
      },
    ),
    test_case(
      "a quantified module exports no type functions, however it is reached (2955/F12)",
      `Quick,
      () => {
        let quantified = {|poly a -> { let x : [a] } = { type F(t) = (t, a); type T = a; let x = [] }|};
        List.iter(
          [
            "module M : "
            ++ quantified
            ++ {| in case (1, true) : M.F(Int) | (_, y) => y + 1 end|},
            "module N = { module K = { module M : "
            ++ quantified
            ++ {| } } in (true : N.K.M.T) + 1|},
            "module M : "
            ++ quantified
            ++ {| in module K = M in (true : K.T) + 1|},
            "module N = { module M : "
            ++ quantified
            ++ {|; module K = M } in (true : N.K.T) + 1|},
            {|module M : poly a -> { type T = a; let x : [T] } = { type T = a; let x = [] } in (true : M.T) + 1|},
            {|module N : poly a -> { let y : [a]; let z : Int } = { module M = { type T = a; let w = 1 }; let y = []; let z = M.w } in (true : N.M.T) + 1|},
            {|module Outer : (Inner = poly a -> { let g : a -> Int }) = { module Inner = { type T = a; let g = fun (x : a) -> 1 } } in (true : Outer.Inner.T) + 1|},
            {|module Outer : { let inner : poly a -> { let g : a -> Int } } = { module inner = { type T = Int; let g = fun x -> 1 } } in let y : Outer.inner.T = 1 in y|},
            {|let f : a -> Int = fun x -> module M : poly b -> { let l : [b] } = { type T = b; let l = [] } in (true : M.T) + 1 in f@<Int>(1)|},
          ],
          ~f=has_error,
        );
        /* A module inside a quantified definition may use its variable. */
        no_errors(
          {|let f : a -> a = fun x -> module M = { type T = a; let y = x } in (M.y : M.T) in f@<Int>(1) + 1|},
        );
      },
    ),
    test_case(
      "a recursive poly stops after one unfolding",
      `Quick,
      () => {
        let src = {|let x : rec t -> poly a -> t = ? in x|};
        no_errors(src);
        check(
          binders,
          "one typfun",
          [("a", true)],
          fst(elab_binders(src)),
        );
      },
    ),
    test_case(
      "a recursive family stops even when the argument grows",
      `Quick,
      () => {
        let src = {|type R(t) = poly a -> R([t]) in let x : R(Int) = ? in x|};
        no_errors(src);
        check(
          binders,
          "one typfun",
          [("a", true)],
          fst(elab_binders(src)),
        );
      },
    ),
    test_case(
      "a curried recursive family stops after one unfolding (2955/F8)",
      `Quick,
      () =>
      List.iter(
        [
          {|type R = abs t -> abs u -> poly a -> R(t)(u) in let x : R(Int)(Bool) = ? in x|},
          {|type R = abs t -> abs u -> poly a -> R([t])([u]) in let x : R(Int)(Bool) = ? in x|},
          {|type R = abs t -> abs u -> abs v -> poly a -> R(t)(u)(v) in let x : R(Int)(Bool)(String) = ? in x|},
          {|type R(t) = abs u -> poly a -> R(t)(u) in let x : R(Int)(Bool) = ? in x|},
          {|type R(t, u) = abs v -> poly a -> R(t, u)(v) in let x : R(Int, Bool)(String) = ? in x|},
        ],
        ~f=src => {
          no_errors(src);
          check(binders, src, [("a", true)], fst(elab_binders(src)));
        },
      )
    ),
    test_case(
      "a child expression starts a fresh chain of implicit typfuns",
      `Quick,
      () => {
        let src = {|let x : rec t -> poly a -> [t] = [?] in x|};
        no_errors(src);
        check(
          int,
          "list and element",
          2,
          List.length(fst(elab_binders(src))),
        );
      },
    ),
    test_case(
      "finite applications of the same poly alias keep both binders",
      `Quick,
      () => {
        let src = {|type P(t) = poly a -> t in let x : P(P(Int)) = 1 in x|};
        no_errors(src);
        check(int, "both typfuns", 2, List.length(fst(elab_binders(src))));
      },
    ),
    test_case(
      "each line of a signature quantifies its own variables (2955/F27)",
      `Quick,
      () => {
        let def = "{ type t = Int; let f = fun x -> fun y -> y; let z = 1 }";
        let sig_ = "{ type t = Int; let f : t -> a -> a; let z : Int }";
        List.iter(
          [
            "module M : " ++ sig_ ++ " = " ++ def ++ " in M",
            "let m : " ++ sig_ ++ " = " ++ def ++ " in m",
            "type S = " ++ sig_ ++ " in module M : S = " ++ def ++ " in M",
          ],
          ~f=src => {
            no_errors(src);
            check(
              string,
              src,
              "{ type t = Int; let f : poly a -> t -> a -> a; let z : Int }",
              typ_of(src),
            );
            check(bool, src, false, implicit_poly(src));
          },
        );
        List.iter(
          [
            /* the module itself is no type function */
            {|module M : { let id : a -> a } = { let id = fun x -> x } in M@<Int>|},
            /* the variables of two lines are not the same */
            {|module M : { let x : [a]; let f : [a] -> Int } = { let x = []; let f = fun l -> 1 } in M.f(M.x)|},
            {|module M : { let id : a -> a } = { let id = fun x -> 1 } in M|},
            {|module M : { let x : a } = { let x = 1 } in M|},
          ],
          ~f=has_error,
        );
        List.iter(
          [
            /* a variable that is bound around the signature is its own */
            {|let f : a -> a = fun x -> module M : { let y : a; let l : [b] } = { let y = x; let l = [] } in M.y in f@<Int>(1)|},
            {|let get = fun (m : { let id : a -> a; let k : b }) -> m.id@<Int>(1) in get|},
            {|let get = fun (m : { let id : a -> a; let k : Int }) -> m.id@<Int>(m.k) in get({ let id = fun x -> x; let k = 1 })|},
            {|module M : { let n : { let id : a -> a; let k : Int }; let l : [a] } = { let n = { let id = fun x -> x; let k = 1 }; let l = [] } in (M.n.id@<Int>(1), M.l@<Bool>)|},
          ],
          ~f=no_errors,
        );
      },
    ),
    test_case(
      "a free name in a signature's type member is unbound there (2955/F25)",
      `Quick,
      () =>
      List.iter(
        [
          (
            {|module M : { type t = a; let id : t -> t } = { type t = Int; let id = fun x -> x } in 1|},
            1,
          ),
          (
            {|let f = fun (m : { type t = a -> a; let k : Int }) -> m.k in 1|},
            2,
          ),
          /* also where a line beside it quantifies that name */
          (
            {|let f = fun (m : { type F(b) = (a, b); let id : a -> a }) -> m.id@<Int>(1) in 1|},
            1,
          ),
        ],
        ~f=((src, count)) =>
        check(
          list(testable_issue),
          src,
          List.init(count, ~f=_ => Marks([free_tvar("a")])),
          List.map(~f=m => Marks([m]), marks(src)),
        )
      )
    ),
    test_case(
      "only a poly written in the annotation names the definition's variables (2955/F14)",
      `Quick,
      () => {
        let unbound = src =>
          check(
            list(testable_issue),
            src,
            [Marks([free_tvar("a")])],
            List.map(~f=m => Marks([m]), marks(src)),
          );
        let p = "type P = poly a -> a -> a in ";
        let sig_ = "{ let id : a -> a; let k : Int } = ";
        List.iter(
          ~f=no_errors,
          [
            {|let f : poly a -> a -> a = fun (x : a) -> x in f@<Int>(1)|},
            {|let f : a -> a = fun (x : a) -> x in f@<Int>(1)|},
            /* from the definition it is in, at any depth */
            {|let f : a -> a = fun x -> if true then (x : a) else (fun (y : a) -> y)(x) in f@<Int>(1)|},
            {|let f : a -> [a] = fun x -> let g : b -> [a] = fun y -> [(x : a)] in g@<a>(x) in f|},
            p ++ {|let f : P = fun x -> x in f@<Int>(1)|},
            p
            ++ {|let f : a -> P = fun (x : a) -> fun y -> y in f@<Int>(1)@<Bool>(true)|},
            {|let ap(f : poly a -> a -> a) = f@<Int>(1) in ap(fun x -> x)|},
            "module M : "
            ++ sig_
            ++ {|{ let id = fun x -> x; let k = 1 } in M.id@<Int>(1)|},
            /* An item has its own variables, whatever they are called. */
            "module M : "
            ++ sig_
            ++ {|{ let id(x : a) = x; let k = 1 } in M.id@<Int>(1)|},
            "module M : "
            ++ sig_
            ++ {|{ let id = fun (x : c) -> x; let k = 1 } in M.id@<Int>(1)|},
            "module M : "
            ++ sig_
            ++ {|{ let id : c -> c = fun (x : c) -> x; let k = 1 } in M.id@<Int>(1)|},
          ],
        );
        List.iter(
          ~f=unbound,
          [
            p ++ {|let f : P = fun (x : a) -> x in f@<Int>(1)|},
            p ++ {|let f : P = fun x -> (x : a) in f@<Int>(1)|},
            {|let ap(f : poly a -> a -> a) = f@<Int>(1) in ap(fun (x : a) -> x)|},
            "module M : "
            ++ sig_
            ++ {|{ let id = fun x -> if true then x else (x : a); let k = 1 } in M.id@<Int>(1)|},
            {|let m : { let id : poly a -> a -> a; let k : Int } = { let id = fun x -> if true then x else (x : a); let k = 1 } in m|},
            {|module M : { let id : poly a -> a -> a; let k : Int } = { let id = fun x -> if true then x else (x : a); let k = 1 } in M|},
          ],
        );
        /* The `a` that is in scope is the one the user can see. */
        no_errors(
          p
          ++ {|let f : a -> P = fun (x : a) -> fun y -> let z : a = x in y in f|},
        );
        has_error(
          p
          ++ {|let f : a -> P = fun (x : a) -> fun y -> let z : a = y in y in f|},
        );
      },
    ),
    test_case(
      "a type variable that nobody can name is not offered (2955/F14)",
      `Quick,
      () => {
        /* the type variables that completion offers at the use of `x` */
        let offered = src =>
          Id.Map.fold(
            statics(parse_exp(src)),
            ~init=[],
            ~f=(~key as _, ~data as info: Info.t, acc) =>
            switch (info) {
            | InfoExp({ user_term: { term: Var("x"), _ }, ctx, _ }) =>
              List.filter_map(
                Ctx.filter_shadowed(ctx).entries,
                ~f=
                  fun
                  | Ctx.TVarEntry({ name, _ }) => Some(TyVar.written(name))
                  | VarEntry(_)
                  | ConstructorEntry(_)
                  | TheoremEntry(_)
                  | LivelitEntry(_) => None,
              )
              @ acc
            /* the other infos are not of a use of `x` */
            | _ => acc
            }
          )
          |> List.filter(~f=String.equal("a"));
        let offers = (src, expected) =>
          check(list(string), src, expected, offered(src));
        let p = "type P = poly a -> a -> a in ";
        offers({|let f : a -> a = fun x -> x in 1|}, ["a"]);
        offers(p ++ {|let f : P = fun x -> x in 1|}, []);
        /* nor does it hide one that has a name */
        offers(
          p ++ {|let f : a -> P = fun x -> fun y -> let z = x in y in 1|},
          ["a"],
        );
      },
    ),
    test_case(
      "an item of a module is matched with its line as a typfun would be",
      `Quick,
      () => {
        let sig_ = "module M : { let k : a -> b -> a; let z : Int } = ";
        List.iter(
          ~f=no_errors,
          [
            sig_ ++ {|{ let k(x : a)(y : b) : a = x; let z = 1 } in M|},
            sig_ ++ {|{ let k = fun x -> fun y -> x; let z = 1 } in M|},
          ],
        );
        /* One type variable for the line's two: a single mark. */
        List.iter(
          [
            sig_ ++ {|{ let k(x : a) = fun y -> x; let z = 1 } in M|},
            sig_
            ++ {|{ let k = typfun a -> fun (x : a) -> fun y -> x; let z = 1 } in M|},
          ],
          ~f=src =>
          check(int, src, 1, List.length(marks(src)))
        );
      },
    ),
    test_case(
      "what a free lowercase name means, by where it is written",
      `Quick,
      () => {
        let types =
          List.iter(~f=((src, ty)) => {
            no_errors(src);
            check(string, src, ty, typ_of(src));
          });
        types([
          (
            {|let o = fun z -> let id(x : a) = x in id in o(1)|},
            "poly a -> a -> a",
          ),
          (
            {|let f : a -> a = if true then fun x -> x else fun x -> x in f|},
            "poly a -> a -> a",
          ),
          ({|let (id : a -> a) = fun x -> x in id|}, "poly a -> a -> a"),
          ({|let k(x : a)(y : b) : a = x in k|}, "poly a, b -> a -> b -> a"),
          ({|let f(x : b)(y : a) = x in f|}, "poly b, a -> b -> a -> b"),
          (
            {|let len : [a] -> Int = fun xs -> case xs | [] => 0 | _ :: t => 1 + len@<a>(t) end in len|},
            "poly a -> [a] -> Int",
          ),
          (
            {|let r : a -> Int = fun x -> if true then 1 else r@<[a]>([x]) in r|},
            "poly a -> a -> Int",
          ),
        ]);
        List.iter(
          [
            ({|let f(x) = let l = ([] : [a]) in x in 1|}, ["a"]),
            (
              {|let f(x : a) = ((fun y -> (y : b)) : a -> a)(x) in 1|},
              ["b"],
            ),
            (
              {|let f = fun c -> case c | true => fun (x : a) -> x | false => fun (y : a) -> y end in 1|},
              ["a", "a"],
            ),
            ({|let f = (fun (x : a) -> x, 1) in 1|}, ["a"]),
            ({|let f = let y = 1 in fun (x : a) -> x in 1|}, ["a"]),
            ({|let f : a -> a = fun (x : b) -> x in 1|}, ["b"]),
          ],
          ~f=((src, names)) =>
          check(
            list(testable_issue),
            src,
            List.map(names, ~f=a => Marks([free_tvar(a)])),
            List.map(~f=m => Marks([m]), marks(src)),
          )
        );
        /* A use in its own definition has the `poly` type, too. */
        has_error(
          {|let len : [a] -> Int = fun xs -> case xs | [] => 0 | _ :: t => 1 + len(t) end in 1|},
        );
      },
    ),
    test_case(
      "a function's variables are found in every pattern that holds an annotation (2955/F13)",
      `Quick,
      () =>
      List.iter(
        [
          ({|fun (x : a) -> x|}, "poly a -> a -> a"),
          ({|fun [(x : a), (y : a)] -> x|}, "poly a -> [a] -> a"),
          ({|fun (x : a)::(y : [b]) -> x|}, "poly a, b -> [a] -> a"),
          ({|fun Some(x : a) -> x|}, "poly a -> (Option(?)) -> a"),
          (
            {|fun (x : a) -> ^^fold(fun (y : b) -> x)|},
            "poly a, b -> a -> b -> a",
          ),
        ],
        ~f=((def, ty)) =>
        check(string, def, ty, typ_of("let f = " ++ def ++ " in f"))
      )
    ),
    test_case(
      "a folded pattern is quantified as the pattern in it (2955/F13)",
      `Quick,
      () =>
      List.iter(
        [
          {|let ^^fold(f) : a -> a = fun x -> x in f|},
          {|let ^^fold(f : a -> a) = fun x -> x in f|},
          {|let ^^fold(f) = fun (x : a) -> x in f|},
          {|let f = fun ^^fold((x : a)) -> x in f|},
        ],
        ~f=src => {
          no_errors(src);
          check(string, src, "poly a -> a -> a", typ_of(src));
          check(bool, src, true, implicit_poly(src));
        },
      )
    ),
    test_case(
      "an implicit poly is hidden under a projector too (2955/F13)",
      `Quick,
      () => {
        let id = parse_exp({|let id : a -> a = fun x -> x in id|});
        let poly = Option.value_exn(type_of(~static_map=statics(id), id));
        switch (parse_exp({|? : ^^fold(Int)|}).term) {
        | Asc(_, { term: Projector(data, _), _ } as folded) =>
          let folded: Typ.t = {
            ...folded,
            term: Projector(data, poly),
          };
          check(
            string,
            "hidden",
            "a -> a",
            Typ.pretty_print(ImplicitQuantification.strip_typ(folded)),
          );
        /* the program is an ascription of a folded type; any other parse is
           a failure */
        | _ => fail("not a folded type")
        };
      },
    ),
    test_case(
      "a let annotation is quantified",
      `Quick,
      () => {
        let src = {|let id : a -> a = fun x -> x in id|};
        no_errors(src);
        check(string, "type", "poly a -> a -> a", typ_of(src));
        check(bool, "implicit", true, implicit_poly(src));
        check(string, "shown as written", "a -> a", shown_typ_of(src));
        let (typfuns, polys) = elab_binders(src);
        check(binders, "typfun inserted", [("a", true)], typfuns);
        check(
          bool,
          "poly ascription inserted",
          true,
          List.mem(polys, ("a", true), ~equal=Poly.equal),
        );
      },
    ),
    test_case(
      "a function literal's annotations are quantified",
      `Quick,
      () => {
        let src = {|let swap = fun (p : (a, b)) -> case p | (x, y) => (y, x) end in swap|};
        no_errors(src);
        /* (pretty_print keeps the annotation's parentheses) */
        check(
          string,
          "type",
          "poly a, b -> ((a, b)) -> (b, a)",
          typ_of(src),
        );
        check(
          binders,
          "typfun",
          [("a, b", true)],
          fst(elab_binders(src)),
        );
      },
    ),
    test_case(
      "the function sugar's return annotation counts",
      `Quick,
      () => {
        let src = {|let k(x : a)(y : b) : c = ? in k|};
        no_errors(src);
        check(
          string,
          "one quantifier",
          "poly a, b, c -> a -> b -> c",
          typ_of(src),
        );
      },
    ),
    test_case(
      "variables are ordered by first occurrence",
      `Quick,
      () => {
        let src = {|let p : (b, a) -> a = fun (x, y) -> y in p|};
        no_errors(src);
        check(string, "type", "poly b, a -> ((b, a)) -> a", typ_of(src));
        check(bool, "implicit", true, implicit_poly(src));
      },
    ),
    test_case(
      "an inner annotation refers to the outer variable",
      `Quick,
      () => {
        /* If the inner `a` were quantified again, `g` would be polymorphic
           and `g(x)` an error. */
        let src = {|let f : a -> a = fun x -> let g : a -> a = fun y -> x in g(x) in f|};
        no_errors(src);
        check(
          binders,
          "one typfun",
          [("a", true)],
          fst(elab_binders(src)),
        );
      },
    ),
    test_case(
      "an explicit typfun scopes over annotations",
      `Quick,
      () => {
        let src = {|typfun a -> let f : a -> a = fun x -> x in f|};
        no_errors(src);
        check(
          string,
          "not quantified again",
          "poly a -> a -> a",
          typ_of(src),
        );
        check(
          binders,
          "no implicit typfun",
          [("a", false)],
          fst(elab_binders(src)),
        );
      },
    ),
    test_case(
      "an explicit poly shadows locally",
      `Quick,
      () => {
        /* The inner `a` is the explicit poly's; only the outer is free. */
        let src = {|let s : a -> (poly a -> a -> a) -> a = fun x -> fun f -> f@<a>(x) in s|};
        no_errors(src);
        check(
          string,
          "type",
          "poly a -> a -> (poly a -> a -> a) -> a",
          typ_of(src),
        );
      },
    ),
    test_case(
      "uppercase and misspelled built-in names stay unbound",
      `Quick,
      () => {
        check(
          list(testable_issue),
          "T",
          [Marks([free_tvar("T")]), Marks([free_tvar("T")])],
          List.map(
            ~f=m => Marks([m]),
            marks({|let f : T -> T = fun x -> x in f|}),
          ),
        );
        check(
          list(testable_issue),
          "int",
          [Marks([free_tvar("int")])],
          List.map(~f=m => Marks([m]), marks({|let f : int = 1 in f|})),
        );
      },
    ),
    test_case(
      "a rigid variable is not its instance",
      `Quick,
      () => {
        has_error({|let bad : a -> a = fun x -> x + 1 in bad|});
        has_error({|let x : a = 3 in x|});
      },
    ),
    test_case(
      "typfun can be left out against a poly",
      `Quick,
      () => {
        let src = {|let id : poly a -> a -> a = fun x -> x in id|};
        no_errors(src);
        check(
          binders,
          "implicit typfun",
          [("a", true)],
          fst(elab_binders(src)),
        );
        check(
          bool,
          "the annotation stays explicit",
          false,
          implicit_poly(src),
        );
        check(string, "shown", "poly a -> a -> a", shown_typ_of(src));
      },
    ),
    test_case(
      "left-out typfuns: curried, multi-binder, in an argument",
      `Quick,
      () => {
        no_errors(
          {|let k : poly a -> poly b -> a -> b -> a = fun x -> fun y -> x in k|},
        );
        no_errors(
          {|let k : poly a, b -> (a, b) -> a = fun (x, y) -> x in k|},
        );
        no_errors(
          {|let twice = fun (f : poly c -> c -> c) -> (f@<Int>(1), f@<Bool>(true)) in twice(fun x -> x)|},
        );
        no_errors({|let e : poly a -> [a] = [] in e|});
      },
    ),
    test_case(
      "a variable of poly type is not wrapped",
      `Quick,
      () => {
        let src = {|let id : a -> a = fun x -> x in let id2 : poly b -> b -> b = id in id2|};
        no_errors(src);
        check(
          binders,
          "only id's typfun",
          [("a", true)],
          fst(elab_binders(src)),
        );
      },
    ),
    test_case(
      "an unknown expected type inserts nothing",
      `Quick,
      () => {
        let src = {|let u : ? = fun x -> x in u|};
        no_errors(src);
        check(binders, "no typfun", [], fst(elab_binders(src)));
        check(
          binders,
          "no typfun (arrow)",
          [],
          fst(elab_binders({|let u : ? -> ? = fun x -> x in u|})),
        );
        /* `(fun x -> x)@<Int>`: the callee's expected type is a `poly` with a
           hole binder, which inserts nothing. */
        has_error({|(fun x -> x)@<Int>|});
      },
    ),
    test_case(
      "a function literal against a known arrow is not quantified", `Quick, () => {
      check(
        list(testable_issue),
        "a stays unbound",
        [Marks([free_tvar("a")])],
        List.map(
          ~f=m => Marks([m]),
          marks({|let f : Int -> Int = fun (x : a) -> x in f|}),
        ),
      )
    }),
    test_case(
      "parameterized types",
      `Quick,
      () => {
        let src = {|type List(a) = + Nil + Cons(a, List(a)) in
let len : List(a) -> Int = fun xs -> case xs | Nil => 0 | Cons(_, t) => 1 + len@<a>(t) end in
len|};
        no_errors(src);
        check(bool, "implicit", true, implicit_poly(src));
        check(binders, "typfun", [("a", true)], fst(elab_binders(src)));
      },
    ),
    test_case(
      "parameter names in a type alias are not value annotations", `Quick, () => {
      /* `a` is bound by the alias only in its body. */
      no_errors(
        {|type Pair(a) = (a, a) in let p : Pair(Int) = (1, 2) in p|},
      )
    }),
    test_case(
      "a function literal checked against ? is not quantified",
      `Quick,
      () => {
        /* As the argument of an unannotated parameter, or of one annotated
           `?`: a `poly` there could never be instantiated. */
        let src = {|let apply = fun f -> f(1) in apply(fun (x : a) -> x)|};
        free_a(src);
        check(binders, "no typfun", [], fst(elab_binders(src)));
        free_a({|let g = fun (h : ?) -> h(1) in g(fun (x : a) -> x)|});
        free_a({|let u : ? = fun (x : a) -> x in u|});
        free_a({|(fun (x : a) -> x, 1)|});
        /* An unannotated let's definition still is, parenthesized too. */
        no_errors({|let f = (fun (x : a) -> x) in f@<Int>(1)|});
      },
    ),
    test_case(
      "nested implicit typfuns get distinct, stable ids",
      `Quick,
      () => {
        let src = {|let f : poly a -> poly b -> a -> b -> a = fun x -> fun y -> x in f|};
        check(
          binders,
          "two typfuns",
          [("a", true), ("b", true)],
          fst(elab_binders(src)),
        );
        let exp = parse_exp(src);
        let ids = implicit_typfun_ids(exp);
        check(int, "ids", 4, List.length(ids));
        check(bool, "distinct", true, distinct(ids));
        /* statics run again on the same term */
        check(list(string), "stable", ids, implicit_typfun_ids(exp));
        check(
          bool,
          "distinct, one name twice",
          true,
          distinct(
            implicit_typfun_ids(
              parse_exp(
                {|let f : poly a -> poly a -> a -> a = fun x -> x in f|},
              ),
            ),
          ),
        );
      },
    ),
    test_case(
      "a parenthesized let annotation is quantified",
      `Quick,
      () => {
        let src = {|let (id : a -> a) = fun x -> x in id|};
        no_errors(src);
        check(string, "type", "poly a -> a -> a", typ_of(src));
        check(bool, "implicit", true, implicit_poly(src));
        no_errors({|let ((id : a -> a)) = fun x -> x in id@<Int>(1)|});
      },
    ),
    test_case(
      "a hole definition gets an implicit typfun",
      `Quick,
      () => {
        let src = {|let x : a = ? in x|};
        no_errors(src);
        check(binders, "typfun", [("a", true)], fst(elab_binders(src)));
        /* A duplicate binder is marked where it is written, not again on
           an implicit typfun. */
        check(
          int,
          "poly a, a",
          2,
          List.length(marks({|let f : poly a, a -> Int = ? in 1|})),
        );
      },
    ),
    test_case(
      "the display hides only an outermost implicit poly",
      `Quick,
      () => {
        check(
          string,
          "outermost",
          "a -> a",
          shown_typ_of({|let id : a -> a = fun x -> x in id|}),
        );
        /* Nested, it is shown: `(a -> a, Int)` would read as
           `poly a -> (a -> a, Int)`. */
        check(
          string,
          "nested",
          "(poly a -> a -> a, Int)",
          shown_typ_of({|let id : a -> a = fun x -> x in (id, 1)|}),
        );
      },
    ),
    test_case(
      "nullary constructors get an implicit typfun (2955/F3)",
      `Quick,
      () => {
        /* Inline sum nullary constructor checked against an implicit poly. */
        let inline_src = {|let c : (+ Nil + Cons(a)) = Nil in c@<Int>|};
        no_errors(inline_src);
        check(
          binders,
          "inline sum typfun",
          [("a", true)],
          fst(elab_binders(inline_src)),
        );
        /* Named non-parameterized nullary constructor checked against a poly. */
        let named_src = {|type Color = + Red + Blue in
let c : poly a -> Color = Red in
c@<Int>|};
        no_errors(named_src);
        check(
          binders,
          "named sum typfun",
          [("a", true)],
          fst(elab_binders(named_src)),
        );
        /* Parameterized named nullary constructor still works too. */
        no_errors({|let n : Option(a) = None in n@<Int>|});
        /* A bound capitalized module variable is still a variable, not a
           constructor, so it is not wrapped in an implicit typfun. */
        check(
          binders,
          "module var not wrapped",
          [],
          fst(
            elab_binders(
              {|module M = { let x = 1 } in
let y : poly a -> { let x : Int } = M in
y@<Int>|},
            ),
          ),
        );
      },
    ),
    test_case(
      "a module function quantifies its header like a let",
      `Quick,
      () => {
        let order = "type Order(a) = { let le : (a, a) -> Bool } in module IntO : Order(Int) = { let le = fun (x, y) -> x <= y } in ";
        let make = order ++ "module F(O : Order(a)) = { let le = O.le } in ";
        check(
          bool,
          "suggest the type argument",
          true,
          List.exists(
            messages(make ++ "F(IntO)"),
            ~f=
              String.is_substring(
                _,
                ~substring="it needs a type argument, e.g. F@<Int>",
              ),
          ),
        );
        List.iter(
          ~f=no_errors,
          [
            order
            ++ "module F(A : Int)(O : Order(a)) = { let le = O.le } in F@<Int>(1)(IntO).le(1,2)",
            "type Empty(a) = { let xs : [a] } in module F() : Empty(a) = { let xs = [] } in F@<Int>().xs",
            "type a = Int in module F(x : a)(y : b) = { let n = x + 1 } in F@<Bool>(1)(true).n",
            "module F(x : b)@<a>(y : a) = { let pair = (x,y) } in F@<Int>(1)@<Bool>(true).pair",
            "module M = fun (x : a) -> x in M@<Int>(1)",
            "module N = { module M = fun (x : a) -> x } in N.M@<Int>(1)",
          ],
        );
      },
    ),
    test_case(
      "a module annotation quantifies nothing, and the let lines of its signature do",
      `Quick,
      () => {
        let stack = "type Stack(a) = { let empty : [a]; let push : a -> [a] -> [a] } in ";
        let def = " = { let empty = []; let push = fun x -> fun s -> x::s } in ";
        /* Nothing binds the `a` of the annotation, even on a member. */
        List.iter(
          ~f=has_error,
          [
            stack ++ "module M : Stack(a)" ++ def ++ "M",
            "module N = { module M : [a] = [] } in N",
          ],
        );
        /* Nor of a signature's line for a module. */
        let line = (ty, rest) =>
          stack
          ++ "module N : { module M : "
          ++ ty
          ++ " } = { module M = { let empty = []; let push = fun x -> fun s -> x::s } } in "
          ++ rest;
        free_a(line("Stack(a)", "N"));
        no_errors(
          line(
            "poly a -> Stack(a)",
            "(N.M@<Int>).push(1)((N.M@<Int>).empty)",
          ),
        );
        List.iter(
          ~f=no_errors,
          [
            stack
            ++ "module M : poly a -> Stack(a)"
            ++ def
            ++ "(M@<Int>).push(1)((M@<Int>).empty)",
            stack ++ "module M : Stack(Int)" ++ def ++ "M.push(1)(M.empty)",
            "module M : { let id : a -> a } = { let id = fun x -> x } in M.id@<Int>(1)",
            "module N = { module M : { let id : a -> a } = { let id = fun x -> x } } in N.M.id@<Int>(1)",
            "module N : { module M : { let id : a -> a } } = { module M = { let id = fun x -> x } } in N.M.id@<Int>(1)",
            "module M = { let id : a -> a = fun x -> x } in M.id@<Int>(1)",
            stack ++ "let m : Stack(a)" ++ def ++ "(m@<Int>).empty",
          ],
        );
      },
    ),
    test_case(
      "a module literal checked against a quantified signature gets an implicit typfun (2955/F9)",
      `Quick,
      () => {
        let src = {|module M : poly a -> { let x : [a] } = { let x = [] } in (M@<Int>).x|};
        no_errors(src);
        check(string, "type", "[Int]", typ_of(src));
        check(binders, "typfun", [("a", true)], fst(elab_binders(src)));
        /* Several fields, some not mentioning the variable. */
        let several = {|module M : poly a -> { let x : [a]; let y : Int } = { let x = []; let y = 1 } in (M@<Bool>).y|};
        no_errors(several);
        check(string, "several", "Int", typ_of(several));
        check(
          binders,
          "several typfun",
          [("a", true)],
          fst(elab_binders(several)),
        );
        /* Agrees with the explicit typfun. */
        no_errors(
          {|module M : poly a -> { let x : [a] } = typfun a -> { let x = [] } in (M@<Int>).x|},
        );
        /* A signature with no free variables inserts nothing. */
        check(
          binders,
          "no free variables",
          [],
          fst(
            elab_binders(
              {|module M : { let x : Int } = { let x = 1 } in M.x|},
            ),
          ),
        );
        /* The definition must still be general. */
        has_error(
          {|module M : poly a -> { let x : a } = { let x = 1 } in M|},
        );
        has_error(
          {|module M : poly a -> { let x : [a] } = { let x = [1] } in M|},
        );
      },
    ),
    test_case(
      "a quantified module literal exports no type alias past its binder (2955/F12)",
      `Quick,
      () => {
        /* `T = a` would escape as `?`, letting `true + 1` through. The
           explicit typfun exports nothing, and neither does the implicit. */
        has_error(
          {|module M : poly a -> { type T = a; let x : [a] } = { type T = a; let x = [] } in (true : M.T) + 1|},
        );
        has_error(
          {|module M : poly a -> { type T = a; let x : [a] } = typfun a -> { type T = a; let x = [] } in (true : M.T) + 1|},
        );
        has_error(
          {|module M : poly a -> { type T = Int; let x : [a] } = { type T = Int; let x = [] } in (1 : M.T) + 1|},
        );
        /* Nested in another module's items, which export it in turn. */
        has_error(
          {|module N = { module M : poly a -> { type T = a; let x : [a] } = { type T = a; let x = [] } } in (true : N.M.T) + 1|},
        );
        has_error(
          {|module N = { module M : poly a -> { type T = a; let x : [a] } = typfun a -> { type T = a; let x = [] } } in (true : N.M.T) + 1|},
        );
        has_error(
          {|module N = { module M : poly a -> { type T = a; let x : [a] } = { type T = a; let x = [] }; let y = (true : M.T) + 1 } in N.y|},
        );
        /* The outer module still exports its own aliases. */
        has_error(
          {|module N = { type U = Int; module M : poly a -> { type T = a; let x : [a] } = { type T = a; let x = [] } } in (true : N.M.T) + (1 : N.U)|},
        );
        no_errors(
          {|module N = { type U = Int; module M : poly a -> { type T = a; let x : [a] } = { type T = a; let x = [] } } in 1 + (1 : N.U)|},
        );
        /* Through a signature alias, written before or in the module. */
        has_error(
          {|type S = poly a -> { type T = Int; let x : [a] } in module N = { module M : S = { type T = Int; let x = [] } } in (1 : N.M.T) + 1|},
        );
        has_error(
          {|module N = { type S = poly a -> { type T = Int; let x : [a] }; module M : S = { type T = Int; let x = [] } } in (1 : N.M.T) + 1|},
        );
        /* A member type of the enclosing module is not free, so nothing is
           quantified and the aliases are exported. */
        no_errors(
          {|module N = { type t = Int; module M : { type T = t; let x : [t] } = { type T = t; let x = [1] } } in (1 : N.M.T) + 1|},
        );
        no_errors(
          {|module N = { module M : { type T = Int; let x : Int; let y : Int } = { type T = Int; let x = 1; let y = 2 } } in (1 : N.M.T) + N.M.x|},
        );
        /* The alias is still usable inside the module. */
        no_errors(
          {|module M : poly a -> { type T = a; let x : [a] } = { type T = a; let x : [T] = [] } in (M@<Int>).x|},
        );
        /* An unquantified module still exports its aliases. */
        no_errors(
          {|module M : { type T = Int; let x : Int } = { type T = Int; let x = 1 } in (1 : M.T) + M.x|},
        );
        no_errors(
          {|module M = { type T = Int; let x = 1 } in (1 : M.T) + M.x|},
        );
      },
    ),
    test_case(
      "the module a type is projected from is not quantified (2955/F17)",
      `Quick,
      () => {
        let m = "module m = { let x = 1 } in ";
        List.iter(
          [
            ({|let y : m.t = 2 in y + 1|}, 1),
            ({|let y : (m).t = 2 in y + 1|}, 1),
            ({|let f = fun (y : m.t) -> y in f(1) + 1|}, 1),
          ],
          ~f=((body, errors)) => {
            let src = m ++ body;
            /* `m` exports no types: only the projection is an error. */
            check(int, src, errors, List.length(marks(src)));
            check(binders, src, [], fst(elab_binders(src)));
          },
        );
        no_errors(
          {|module m = { type t = Int; let x = 1 } in let f : m.t -> a -> a = fun _ -> fun x -> x in f@<Int>(1)(2)|},
        );
      },
    ),
    test_case(
      "every form that makes a value of a type that is no poly gets one (2955/F30)",
      `Quick,
      () => {
        List.iter(
          ~f=no_errors,
          [
            {|let e : [a] = [] @ [] in e@<Int>|},
            {|let r : (p=[a], q=[a]) = (p=[]) ... (q=[]) in r@<Int>|},
            {|let k(x : a)(y : b) : a = x in let one : a -> Int = k@<Int, a>(1)(_) in one@<Bool>(true)|},
            {|let n : poly a -> Int = 1 + 1 in n@<Bool>|},
          ],
        );
        /* What does not fit is marked where it is with the `typfun` written. */
        check(
          int,
          "an operation",
          List.length(
            marks({|let n : poly a -> a = typfun a -> 1 + 1 in n|}),
          ),
          List.length(marks({|let n : a = 1 + 1 in n|})),
        );
        has_error({|let n : a = 1 + 1 in n|});
      },
    ),
    test_case(
      "a partially applied constructor gets an implicit typfun (2955/F20)",
      `Quick,
      () => {
        let src = {|let f : a -> Option(a) = Some(_) in f@<Int>(1)|};
        no_errors(src);
        check(binders, "typfun", [("a", true)], fst(elab_binders(src)));
        no_errors(
          {|type E(a, b) = + L(a, b) + R in let f : a -> E(a, Int) = L(_, 1) in f@<Bool>(true)|},
        );
      },
    ),
    test_case(
      "an applied constructor with written type arguments gets an implicit typfun (2955/F36)",
      `Quick,
      () => {
        let box = "type Box(b) = + Box(b) in ";
        let src = box ++ {|let f : Box(a) = Box@<a>(?) in f@<Int>|};
        no_errors(src);
        check(binders, "typfun", [("a", true)], fst(elab_binders(src)));
        no_errors(box ++ {|let f : a -> Box(Int) = fun _ -> Box(1) in f|});
        no_errors(
          box ++ {|let f : (Box(Int), [a]) = (Box@<Int>(1), []) in f|},
        );
        no_errors(
          {|type E(b, c) = + L(b) + R(c) in let f : E(Int, a) = (L@<Int, ?>)(1) in f@<Bool>|},
        );
        /* A function's result can be a `poly`, whatever it is applied to. */
        no_errors(
          {|let k = typfun b -> fun (x : b) -> typfun c -> fun (y : c) -> y in let f : a -> a = k@<Int>(1) in f@<Bool>(true)|},
        );
      },
    ),
    test_case(
      "the typfun goes around the first form that uses a name beside the part it could go to (2955/F37)",
      `Quick,
      () => {
        let ctx = Builtins.ctx_init(Some(Int));
        /* Whether the whole of [def] gets the `typfun`, annotated with [t]. */
        let around = (~t="a -> a", def: string): bool =>
          switch (parse_exp("let f : " ++ t ++ " = " ++ def ++ " in f").term) {
          | Let(p, def, _) =>
            let (p, _) = ImplicitQuantification.quantify_pat(~ctx, ~def, p);
            switch (p.term) {
            | Asc(_, ana) =>
              ImplicitQuantification.(
                wrap_exp(
                  ~ctx,
                  ~ana,
                  ~own=[],
                  ~scope=enter(annotate(ctx, written_type(p), def), def),
                  ~chain=empty_chain,
                  def,
                )
              )
              |> Option.is_some
            /* It is annotated above. */
            | _ => fail("no annotation")
            };
          /* It is a `let` above. */
          | _ => fail("no let")
          };
        let all = (expected, defs) =>
          List.iter(defs, ~f=def => check(bool, def, expected, around(def)));
        all(
          true,
          [
            "let g(y : a) = y in g",
            "let g = fun (y : a) -> y in g",
            "let g : a -> a = fun y -> y in g",
            "module M : { let g : a -> a } = { let g = fun y -> y } in M.g",
            "module M = { let g = fun (y : a) -> y } in M.g",
            "module M = { type T = a; let x = 1 } in g",
            /* The item before the declaration means the variable. */
            "module M = { let l : [a] = []; type a = Int } in g",
            "type T = a in fun (x : T) -> x",
            "type T(b) = (a, b) in fun x -> x",
            "if (fun (y : a) -> true)(?) then g else h",
            "case ([] : [a]) | _ => g end",
            "case ? | (_ : a) => g end",
            "(let z : [a] = [] in 1); g",
            "g : (a -> a)",
            "g@<a>",
            "g(fun (y : a) -> y)",
            "(let z : { let h : a } = ? in z).h",
          ],
        );
        all(
          false,
          [
            "g",
            "if b then g else fun (x : a) -> x",
            "case b | true => g | false => fun (x : a) -> x end",
            "(let y = 1 in fun (x : a) -> x)",
            "type T = Int in let y : T = 1 in fun (x : a) -> x",
            "1; fun (x : a) -> x",
            "g : (poly a -> a -> a)",
            /* The name is another's. */
            "type a = Int in fun x -> x",
            "let h : poly a -> a -> a = fun (y : a) -> y in g",
            "let m = { type a = Int; let x : a = 1 } in g",
            "let h = typfun a -> fun (y : a) -> y in g",
            "let h : poly a -> a -> a = g in g",
            "let h = (type a = Int in (1 : a)) in g",
            "type T(a) = [a] in g",
            "module M = { type a = Int; let x : a = 1 } in g",
            "module M = { type T(a) = [a]; let x = 1 } in g",
          ],
        );
        /* Of all `poly`s around the definition, and not only the outermost. */
        check(
          bool,
          "a name of the inner poly",
          true,
          around(
            ~t="poly a -> poly b -> a -> b -> b",
            "let g(y : b) = y in fun x -> g",
          ),
        );
      },
    ),
    test_case(
      "the names of an annotation can be used in the whole definition (2955/F37)",
      `Quick,
      () => {
        let id = "let id : b -> b = fun x -> x in ";
        List.iter(
          ~f=no_errors,
          [
            {|let f : a -> a = type T = a in fun (x : T) -> x in f@<Int>(1)|},
            {|let f : a -> a = let g(y : a) = y in fun x -> g(x) in f@<Int>(1)|},
            {|let f : a -> a = (fun x -> x) : (a -> a) in f@<Int>(1)|},
            {|let f : poly a -> poly b -> a -> b -> b = let g(y : b) = y in fun x -> fun y -> g(y) in f@<Int>@<Bool>(1)(true)|},
            id ++ {|let f : a -> a = id@<a> in f@<Int>(1)|},
            id
            ++ {|let f : a -> a = module M = { type a = Int; let x : a = 1 } in id in f@<Int>(1)|},
            id
            ++ {|let f : a -> a = if true then id else fun (x : a) -> x in f@<Int>(1)|},
            id
            ++ {|let f : a -> a = let h = typfun a -> fun (y : a) -> y in id in f@<Int>(1)|},
            /* An item of a module has no names of its line in scope. */
            {|module M : { let f : a -> a } = { let f = let g(y : a) = y in fun x -> (g@<Int>(1); x) } in M.f@<Bool>(true)|},
          ],
        );
        /* The `a` of the line is what the definition says it is. */
        has_error(
          {|let f : a -> a = type a = Int in fun (x : a) -> x in f@<Int>(1)|},
        );
      },
    ),
    test_case(
      "a constructor is not looked at for a typfun where no poly is expected (2955/F38)",
      `Quick,
      () => {
        let ctx = Builtins.ctx_init(Some(Int));
        let ana = parse_typ("Option((Int, Bool, String))");
        let work = e => {
          let before = TypWalk.work^;
          check(
            bool,
            "no typfun",
            true,
            Option.is_none(wrapped(~ctx, ~ana, e)),
          );
          TypWalk.work^ - before;
        };
        check(
          int,
          "the types looked at, as for a function",
          work(parse_exp("fun x -> x")),
          work(parse_exp("None")),
        );
      },
    ),
    test_case(
      "free variables are quantified around deferred type arguments",
      `Quick,
      () => {
        let result = "type Result(err, ok) = + Error(err) + Ok(ok) in ";
        /* A free variable beside a deferred slot, applied inline. */
        let inline_src =
          result
          ++ {|let f : e -> Result(e, _)(Int) = fun x -> Error(x) in f@<Bool>(true)|};
        no_errors(inline_src);
        check(
          binders,
          "inline typfun",
          [("e", true)],
          fst(elab_binders(inline_src)),
        );
        /* A free variable passed to a deferred alias. */
        let alias_src =
          result
          ++ {|type StringResult = Result(String, _) in
let f : a -> StringResult(a) = fun x -> Ok(x) in f@<Int>(1)|};
        no_errors(alias_src);
        check(
          binders,
          "alias typfun",
          [("a", true)],
          fst(elab_binders(alias_src)),
        );
        has_error(
          result
          ++ {|type StringResult = Result(String, _) in
let f : a -> StringResult(a) = fun x -> Ok(1) in f|},
        );
        /* A quantifier named like the deferral binder is not captured. */
        let pair = "type Pair(a, b) = (a, b) in ";
        no_errors(
          pair
          ++ {|let f : d -> Pair(d, _)(Int) = fun x -> (x, 1) in f@<Bool>(true)|},
        );
        has_error(
          pair ++ {|let f : d -> Pair(d, _)(Int) = fun x -> (1, x) in f|},
        );
      },
    ),
    test_case(
      "free variables are quantified around a module's or a signature's types",
      `Quick,
      () => {
        let m = "module M = { type Opt(b) = + Non + Som(b); type IntOpt = Opt(Int) } in ";
        List.iter(
          ~f=no_errors,
          [
            m
            ++ {|let get : (M.Opt(a), a) -> a = fun (o, d) -> case o | Non => d | Som(x) => x end in (get@<Int>(Som(3), 0), get@<Bool>(Non, true))|},
            /* The alias of an application hides no constructor. */
            m
            ++ {|type S = M.Opt in type T = M.IntOpt in
let f : (a, T) -> S(a) = fun (x, t) -> case t | Non => Non | Som(_) => Som(x) end in
(f@<Bool>(true, Som(3)), Som("s"))|},
            /* A nested module's types name the outer module's. */
            {|module O = { type Box(b) = + B(b); module I = { type U(c) = Box((c, Int)) } } in
let f : a -> O.I.U(a) = fun x -> B((x, 1)) in f@<Bool>(true)|},
            {|let m : { type F(b) = + N + C(b); let x : F(Int); let f : a -> F(a) } = { type F(b) = + N + C(b); let x = C(3); let f = fun y -> C(y) } in (m.x, m.f@<Bool>(true))|},
            {|let m : { type L(b) = + Nil + Cons(b, L(b)); let two : a -> L(a) } = { type L(b) = + Nil + Cons(b, L(b)); let two = fun x -> Cons(x, Cons(x, Nil)) } in m.two@<Int>(4)|},
          ],
        );
        /* A nested module under an implicit `typfun` exports no types. */
        has_error(
          {|module O = { type Box(b) = + B(b); module I : poly a -> { type T = Box(Int); let g : a -> Int } = { type T = Box(Int); let g = fun x -> 1 } } in
let y : O.I.T = ? in y|},
        );
      },
    ),
  ]
  @ List.concat_map(
      /* A recursive let is analyzed for its type alone before its final pass
         (Statics, Let), and each pass quantifies and puts in the `typfun`s
         again. An extra full pass at each level would multiply with the depth. A type
         that differs between passes would be an error. LEVEL(i, inner) is the
         i-th let, whose type variable has a name of its own. */

        [
          (
            "annotated functions",
            false,
            12,
            (i, inner) =>
              Printf.sprintf(
                "let f%d : t%d -> Int -> Int = fun y -> fun x -> (%s) + f%d@<t%d>(y)(x - 1) in f%d@<Bool>(true)(1)",
                i,
                i,
                inner,
                i,
                i,
                i,
              ),
          ),
          (
            "functions quantified by their header",
            false,
            12,
            (i, inner) =>
              Printf.sprintf(
                "let f%d(y : t%d)(x : Int) : Int = (%s) + f%d@<t%d>(y)(x - 1) in f%d@<Bool>(true)(1)",
                i,
                i,
                inner,
                i,
                i,
                i,
              ),
          ),
          (
            "functions with an ascribed definition",
            false,
            12,
            (i, inner) =>
              Printf.sprintf(
                "let f%d : t%d -> Int = ((fun y -> (%s) + f%d@<t%d>(y)) : t%d -> Int) in f%d@<Bool>(true)",
                i,
                i,
                inner,
                i,
                i,
                i,
                i,
              ),
          ),
          (
            "functions in a module declared by name",
            /* A signature doubles the work of each level, quantifiers or not. */
            true,
            8,
            (i, inner) =>
              Printf.sprintf(
                "module M%d : { let f : t%d -> Int } = { let f(y : u%d) : Int = (%s) + f@<u%d>(y) } in M%d.f@<Bool>(true)",
                i,
                i,
                i,
                inner,
                i,
                i,
              ),
          ),
          (
            "functions in a module with a signature",
            /* A signature doubles the work of each level, quantifiers or not. */
            true,
            8,
            (i, inner) =>
              Printf.sprintf(
                "let m%d : { let f : t%d -> Int } = { let f(y : u%d) : Int = (%s) + f@<u%d>(y) } in m%d.f@<Bool>(true)",
                i,
                i,
                i,
                inner,
                i,
                i,
              ),
          ),
        ],
        ~f=((what, doubles, depth, level)) => {
          let nested = depth =>
            no_errors(
              List.fold_right(
                List.init(depth, ~f=Fn.id),
                ~init="1",
                ~f=level,
              ),
            );
          let deep = speed =>
            test_case(
              Printf.sprintf("%d nested recursive %s", depth, what), speed, () =>
              nested(depth)
            );
          doubles
            ? [
              /* Twice the work at each of two levels more, and not four times. */
              Test_TypWalk.at_once(
                ~count=IdTagged.built,
                ~n=2,
                ~growth=8,
                "nested recursive " ++ what,
                nested,
              ),
              deep(`Slow),
            ]
            : [deep(`Quick)];
        },
      )
  @ [
    test_case(
      "an error in a recursive function is found in another one too",
      `Quick,
      () => {
      List.iter(
        ~f=
          def => {
            let outer =
              Printf.sprintf(
                "let g : b -> Int = fun z -> (%s) + g@<b>(z) in g@<Int>(1)",
                def,
              );
            check(int, def, 1, List.length(marks(def)));
            check(int, outer, 1, List.length(marks(outer)));
          },
        [
          {|let f : a -> Int = fun x -> f@<a>(1) in f@<Int>(1)|},
          {|let f(x : a) : Int = f@<a>(1) in f@<Int>(1)|},
          {|let f : a -> Int = ((fun x -> f@<a>(1)) : a -> Int) in f@<Int>(1)|},
          {|let f(x : a) : Int = f@<a, a>(x) in f@<Int>(1)|},
        ],
      )
    }),
    test_case(
      "an implicit typfun does not shadow a written typfun binder of the same name",
      `Quick,
      () => {
        /* `typfun b` binds the first parameter; the inner implicit `typfun`
           for `poly b` must not shadow it. */
        no_errors(
          {|let f : poly a -> poly b -> a -> b -> a = typfun b -> fun (x : b) -> fun y -> x in f@<Int>@<Bool>(1)(true)|},
        );
        has_error(
          {|let f : poly a -> poly b -> a -> b -> b = typfun b -> fun x -> fun (y : b) -> y in f@<Int>@<Bool>(1)(true)|},
        );
        no_errors(
          {|let f : poly a -> poly b -> (a, b) -> (a, b) = typfun b -> fun (x : b, y) -> (x, y) in f@<Int>@<Bool>(1, true)|},
        );
        /* A nested annotation inside `typfun b` still brings its own `b` in scope. */
        no_errors(
          {|let f : poly a -> poly b -> a -> b -> a = typfun b -> let g : poly b -> b -> b = fun (z : b) -> z in fun (x : b) -> fun y -> g@<b>(x) in f@<Int>@<Bool>(1)(true)|},
        );
      },
    ),
    test_case(
      "shadowed poly binders and local module types do not trigger outer typfun placement",
      `Quick,
      () => {
        let id = "let id : b -> b = fun x -> x in ";
        List.iter(
          ~f=no_errors,
          [
            {|let f : a -> a = let g : poly a -> a -> a = fun (x : a) -> x in g in f@<Int>(1)|},
            {|let f : a -> a = (fun (x : a) -> x) : (poly a -> a -> a) in f@<Int>(1)|},
            {|let f : a -> a = module M : poly a -> a -> a = fun (x : a) -> x in M in f@<Int>(1)|},
            id
            ++ {|let f : a -> a = let m = { type a = Int; let x : a = 1 } in id in f@<Bool>(true)|},
          ],
        );
      },
    ),
    test_case(
      "poly binders in tuple and labeled tuple let patterns are in scope in the definition",
      `Quick,
      () => {
      List.iter(
        ~f=no_errors,
        [
          {|let (f, g) : (poly a -> [a] -> Int, poly a -> [a] -> Int) = (fun xs -> case xs | [] => 0 | _ :: tl => 1 + g@<a>(tl) end, fun xs -> case xs | [] => 0 | _ :: tl => 1 + f@<a>(tl) end) in f@<Int>([1, 2])|},
          {|let (f : poly a -> [a] -> Int, g : poly a -> [a] -> Int) = (fun xs -> case xs | [] => 0 | _ :: tl => 1 + g@<a>(tl) end, fun xs -> case xs | [] => 0 | _ :: tl => 1 + f@<a>(tl) end) in f@<Int>([1, 2])|},
          {|let (f = f, g = g) : (f = poly a -> [a] -> Int, g = poly a -> [a] -> Int) = (f = fun xs -> case xs | [] => 0 | _ :: tl => 1 + g@<a>(tl) end, g = fun xs -> case xs | [] => 0 | _ :: tl => 1 + f@<a>(tl) end) in f@<Int>([1, 2])|},
          {|let (f : poly a -> a -> a, g : poly b -> b -> b) = (fun (x : a) -> x, fun (y : b) -> y) in (f@<Int>(1), g@<Bool>(true))|},
        ],
      )
    }),
    test_case(
      "nested module items receive their signature line from the enclosing module",
      `Quick,
      () => {
      List.iter(
        ~f=no_errors,
        [
          {|module Outer : { let inner : { let id : a -> a } } = { module inner = { let id = fun x -> x } } in Outer.inner.id@<Int>(1)|},
          {|module Outer : { module Inner : { let id : a -> a } } = { module Inner = { let id = fun x -> x } } in Outer.Inner.id@<Int>(1)|},
        ],
      )
    }),
    test_case(
      "implicit typfun mismatch mark is kept alongside inner marks",
      `Quick,
      () => {
        let ms =
          marks(
            {|module M : { let f : a -> b -> a } = { let f(1 : Int)(x : c) = x } in M|},
          );
        check(
          bool,
          "has inexhaustive match mark",
          true,
          List.exists(
            ms,
            ~f=
              fun
              | Mark.InexhaustiveMatch(_) => true
              /* predicate for this mark only */
              | _ => false,
          ),
        );
        check(
          bool,
          "has expectation mismatch mark",
          true,
          List.exists(
            ms,
            ~f=
              fun
              | Mark.ExpectationMismatch(_) => true
              /* predicate for this mark only */
              | _ => false,
          ),
        );
      },
    ),
    test_case(
      "a written name means the innermost binder around it, whatever binds it",
      `Quick,
      () => {
        let id = "let id : b -> b = fun x -> x in ";
        List.iter(
          ~f=no_errors,
          [
            /* a `type` hides the name of the inner `poly` */
            {|let f : poly a -> poly b -> a -> b -> b = typfun a -> type b = Int in fun x -> fun y -> (let n : b = 1 in y) in f@<Int>@<Bool>(1)(true)|},
            /* and is no use of the outer one's */
            id ++ {|let f : a -> a = type a = Int in id in f@<Bool>(true)|},
            id
            ++ {|let f : a -> a = module M = { type a = Int; let x : a = 1 } in id in f@<Bool>(true)|},
            /* Each of the functions defined together has an `a` of its own, and
               something beside its own `fun` can use it. */
            {|let (f, g) : (poly a -> a -> a, poly a -> a -> [a]) = ((let h(y : a) = y in fun x -> h(x)), fun x -> [x]) in (f@<Int>(1), g@<Bool>(true))|},
            /* whichever order the entries are in */
            {|let (l = f, m = g) : (l = poly a -> a -> a, m = poly b -> b -> b) = (m = fun (x : b) -> x, l = fun (x : a) -> x) in (f@<Int>(1), g@<Bool>(true))|},
            id
            ++ {|let f : a -> a = let (g, n) : (poly a -> a -> a, Int) = (fun (x : a) -> x, 1) in id in f@<Bool>(true)|},
            /* the inner annotation's, where both have the name */
            {|let f : poly a -> a -> a = fun x -> let g : poly a -> a -> a = fun (y : a) -> y in g@<Bool>(true); x in f@<Int>(1)|},
          ],
        );
        List.iter(
          ~f=has_error,
          [
            {|let f : poly a -> poly b -> a -> b -> b = typfun a -> type b = Int in fun x -> fun (y : b) -> y in f@<Int>@<Bool>(1)(true)|},
            {|let (f, g) : (poly a -> a -> a, poly b -> b -> b) = (fun (x : b) -> x, fun (y : a) -> y) in 1|},
            /* A function that this one takes is no part of its definition. */
            {|let f : (poly a -> a -> a) -> Int = fun h -> f(fun (x : a) -> x) in 1|},
          ],
        );
      },
    ),
    test_case(
      "only the outermost poly of an annotation names variables, in the definition it annotates",
      `Quick,
      () => {
        let id = "let id : b -> b = fun x -> x in ";
        /* [e], which uses an outer variable `a`, in f's definition */
        let used = definition =>
          "let f : a -> a = "
          ++ definition
          ++ " in fun (z : a) -> z in f@<Int>(1)";
        List.iter(
          ~f=no_errors,
          [
            /* The binders of other forms, and `poly`s further inside, hide
               nothing. */
            used("let x : (rec a -> [a]) = [(let _ = ([] : [a]) in [])]"),
            used(
              "let x : (abs a -> Int)(Bool) = 1 + (let _ = ([] : [a]) in 0)",
            ),
            used(
              "theorem t = (type a = Int in true) in let _ = (fun (_ : [a]) -> true)([])",
            ),
            used("let g : [poly a -> a -> a] = (fun (_ : [a]) -> [])([])"),
            used(
              "let g : Int -> (poly a -> a -> a) = (fun (_ : [a]) -> fun _ -> typfun c -> fun y -> y)([])",
            ),
            used(
              "let (l = g, h) : (l = poly a -> a -> a, Int) = (_ = (let _ = ([] : [a]) in 1), fun x -> x)",
            ),
            "type Box(t) = + B(t) in "
            ++ used(
                 "let B(g : poly a -> a -> a) = B(typfun b -> fun (x : b) -> let _ = ([] : [a]) in x)",
               ),
            /* So does what is no use of a type variable. */
            id
            ++ {|let f : a -> a = let (l = g, h) : (l = poly a -> a -> a, Int) = (_ = 1, fun (x : a) -> x) in id in f@<Bool>(true)|},
            id
            ++ {|let f : a -> a = let m = (let a = { type T = Int } in (1 : a.T)) in id in f@<Bool>(true)|},
            /* The module can have the name from another (2955/F47). */
            "module N = { type t = Int; let x = 1 } in "
            ++ id
            ++ {|let f : a -> a = let _ = (let a = N in let y : a.t = 1 in 1) in id in f@<Int>(1)|},
            "module N = { type t = Int } in "
            ++ id
            ++ {|let f : a -> a = let _ = (module b = N in let a = b in let y : a.t = 1 in 1) in id in f@<Int>(1)|},
            id
            ++ {|let f : a -> a = let _ = (module N = { type t = Int } in let a = N in let y : a.t = 1 in 1) in id in f@<Int>(1)|},
            /* Without a dot it is a use, whatever `a` is (2955/F51). */
            "let n = 1 in " ++ used("let _ = (let a = n in ([] : [a]))"),
            used("let _ = (let a = { let x = 1 } in ([] : [a]))"),
            used(
              "let _ = (module a = { module P = { let x = 1 } } in ([] : [a]))",
            ),
            /* Uses in signatures and theorem statements count. */
            used("type S = { type T = a; let x : T }"),
            used(
              "let m : { type T = a; let x : Int } = { type T = a; let x = 1 }",
            ),
            /* Only scope is at issue. Inspect the list shape without
               asking whether its elements support equality. */
            used(
              "theorem t = case ([] : [a]) | [] => true | _ :: _ => false end",
            ),
            id
            ++ {|let f : a -> a = let m : { type a = Int; let x : a } = { type a = Int; let x = 1 } in id in f@<Bool>(true)|},
            /* A `poly` further inside gets its `typfun`, if it is not named. */
            {|let f : Int -> (poly a -> a -> a) = fun n -> fun x -> x in f(1)@<Int>(1)|},
            {|let f : poly a -> a -> (poly a -> a -> a) = fun (x : a) -> fun y -> y in f@<Bool>(true)@<Int>(1)|},
            {|let l : [poly a -> a -> a] = [fun x -> x] in l|},
          ],
        );
        List.iter(
          ~f=has_error,
          [
            {|let f : Int -> (poly a -> a -> a) = fun n -> fun (x : a) -> x in f(1)@<Int>(1)|},
            {|let f : poly a -> a -> (poly a -> a -> a) = fun (x : a) -> fun (y : a) -> y in f@<Bool>(true)@<Int>(1)|},
            {|let l : [poly a -> a -> a] = [fun (x : a) -> x] in l|},
            {|type Box(t) = + B(t) in let b : Box(poly a -> a -> a) = B(fun (x : a) -> x) in b|},
            /* a definition that is not written as a tuple */
            {|let (f, g) : (poly a -> a -> a, Int) = (let n = 1 in (fun (x : a) -> x, n)) in f@<Int>(1)|},
          ],
        );
      },
    ),
    test_case(
      "a definition that writes its typfun under another name is told so",
      `Quick,
      () => {
        let called: Mark.t =
          TypVariableCalled({
            name: "a",
            called: "b",
          });
        List.iter(
          ~f=
            src =>
              check(
                list(testable_issue),
                src,
                [Marks([called])],
                List.map(~f=m => Marks([m]), marks(src)),
              ),
          [
            {|let f : poly a -> a -> a = typfun b -> fun (x : a) -> x in f@<Int>(1)|},
            {|let f : poly a, c -> a -> c -> a = typfun b, c -> fun (x : a) -> fun (y : c) -> x in f@<Int, Bool>(1)(true)|},
            /* wherever it is written, and whatever is outside */
            {|let f : poly a -> a -> a = (if true then typfun b -> fun (x : a) -> x else typfun a -> fun (x : a) -> x) in f@<Int>(1)|},
            {|let f : poly a -> a -> a = typfun a -> let g : poly a -> a -> a = typfun b -> fun (x : b) -> let l : [a] = [] in x in g@<a> in f@<Int>(1)|},
            {|type a = Int in let f : poly a -> a -> a = typfun b -> fun (x : a) -> x in f@<Int>(1)|},
            {|(typfun b -> fun (x : a) -> x) : (poly a -> a -> a)|},
          ],
        );
        List.iter(
          ~f=no_errors,
          [
            {|let f : poly a, b -> a -> b -> a = typfun b, a -> fun (x : b) -> fun (y : a) -> x in f@<Int, Bool>(1)(true)|},
            /* another binder of the name in between */
            {|let f : poly a -> a -> a = typfun b -> fun (x : b) -> type a = Int in let n : a = 1 in x in f@<Bool>(true)|},
            {|let f : poly a -> a -> a = type a = Int in typfun b -> fun (x : b) -> let n : a = 1 in x in f@<Bool>(true)|},
          ],
        );
      },
    ),
    test_case(
      "a polymorphic value without its type arguments: the message shows some",
      `Quick,
      () => {
        let hint = src =>
          List.filter_map(messages(src), ~f=message =>
            String.substr_index(message, ~pattern="e.g. ")
            |> Option.map(~f=i => String.drop_prefix(message, i))
          );
        List.iter(
          [
            ("let id : a -> a = fun x -> x in id(1)", ["e.g. id@<Int>"]),
            ("let f(x : a, y : b) = x in f(1, true)", ["e.g. f@<Int, Int>"]),
            (
              "let k : poly a -> poly b -> a -> b -> a = typfun a -> typfun b -> fun x -> fun y -> x in k(1)",
              ["e.g. k@<Int>@<Int>"],
            ),
            (
              "let id : a -> a = fun x -> x in let g : Int -> Int = id in g",
              ["e.g. id@<Int>"],
            ),
            (
              "module M = { let id : a -> a = fun x -> x } in M.id(1)",
              ["e.g. M.id@<Int>"],
            ),
            /* for what is in the parentheses, and not again for them */
            ("let id : a -> a = fun x -> x in (id)(1)", ["e.g. id@<Int>"]),
            ("(typfun a -> fun (x : a) -> x)(1)", ["e.g. e@<Int>"]),
            /* a recursive call, and a use elsewhere */
            (
              "let f : [a] -> Int = fun xs -> f(xs) in f([1])",
              ["e.g. f@<Int>", "e.g. f@<a>"],
            ),
            /* a recursive call where the typfun renames the variable */
            (
              "let f : poly a -> a -> a = typfun b -> fun x -> f(x) in 1",
              ["e.g. f@<b>"],
            ),
            /* a type function or module of the same name is no type variable */
            (
              "type a(x) = [x] in let id : poly a -> a -> a = typfun a -> fun x -> x in id(1)",
              ["e.g. id@<Int>"],
            ),
            (
              "module a = { type T = Int } in let id : poly a -> a -> a = typfun a -> fun x -> x in id(1)",
              ["e.g. id@<Int>"],
            ),
            /* a `poly` that is not finished: a binder without a name takes a
               type too, and `poly ?` does not say how many it takes */
            (
              "let k : poly a, ? -> a -> a = ? in k(1)",
              ["e.g. k@<Int, Int>"],
            ),
            ("let k : poly ? -> Int = ? in k + 1", []),
            /* no type argument helps */
            ("let id : a -> a = fun x -> x in let y : Int = id in y", []),
            ("let f : Int -> Int = fun x -> x in let y : Int = f in y", []),
            (
              "let f : a -> Int = fun x -> 1 in let g : poly a -> a -> a = f in g",
              [],
            ),
          ],
          ~f=((src, expected)) =>
          check(
            list(string),
            src,
            expected,
            List.sort(hint(src), ~compare=String.compare),
          )
        );
      },
    ),
    test_case(
      "the errors of the programs with which the rule for names was agreed on",
      `Quick,
      () => {
        let twice = "let twice : (poly a -> a -> a) -> (Int, Bool) = fun g -> (g@<Int>(1), g@<Bool>(true)) in ";
        let f = def =>
          "let f : Int -> (poly a -> a -> a) = " ++ def ++ " in f(1)@<Int>(2)";
        has_error(twice ++ "twice(fun x -> x + 1)");
        check(
          string,
          "a variable of the parameter's type belongs to the annotation",
          "poly a -> (a -> a) -> Int",
          typ_of("let g : (a -> a) -> Int = fun h -> 1 in g"),
        );
        /* The name of a `poly` further inside: the message says what to write. */
        List.iter(
          [
            twice ++ "twice(fun x -> (x : a))",
            f("fun n -> fun x -> (x : a)"),
          ],
          ~f=src =>
          check(
            list(string),
            src,
            [
              "Type variable a is not bound; write typfun a -> ... to bind it",
            ],
            messages(src),
          )
        );
        check(
          list(string),
          "nothing left out",
          ["Type variable a is not bound"],
          messages("fun (x : a) -> x"),
        );
        check(
          list(string),
          "called otherwise",
          ["Type variable a is called b in this definition"],
          messages(
            "let f : poly a -> a -> a = typfun b -> fun (x : a) -> x in f",
          ),
        );
      },
    ),
    test_case(
      "a written typfun brings its name into scope",
      `Quick,
      () => {
        /* Without it, `a` is that of `go` (Evaluator.ImplicitQuantification). */
        let src = {|let twice : (poly a -> a -> a) -> (Int, Bool) = fun g -> (g@<Int>(1), g@<Bool>(true)) in let go : a -> (Int, Bool) = fun x -> twice(typfun a -> fun y -> let _ = (x : a) in y) in go@<String>("s")|};
        check(int, "errors", 1, List.length(messages(src)));
      },
    ),
    test_case(
      "poly placement accepts a use of the last of forty binders",
      `Quick,
      () => {
        let k = 40;
        let exp = AtOnce.exp(EditorWork.poly_placement(~leaves=1024, k));
        EditorWork.check_poly_placement(~leaves=1024, k, exp);
        let s = statics_unchecked(exp);
        check(bool, "no static errors", true, List.is_empty(errors(s)));
      },
    ),
    test_case(
      "a variable of the annotation never means an outer type of its name",
      `Quick,
      () => {
        let programs = [
          (
            "type a = (t = Int) in let f : poly a -> a -> a = let x : a..t = 1 in fun (y : a) -> let _ = x + 1 in y in f",
            ["Expected a signature or tuple type, found type a"],
          ),
          /* Before a dot, a name means what has members: the module. */
          (
            "let a = { type T = Int } in let f : poly a -> a -> a = let x : a.T = 1 in fun (y : a) -> y in f",
            [],
          ),
          (
            "type a = Int in let f : poly a -> a -> a = typfun ? -> fun (x : a) -> (x : String) in f",
            [
              "Expecting type poly a -> a -> a but got inconsistent type poly ? -> ? -> String",
            ],
          ),
          (
            "type a = Int in let f : poly a, b -> a -> b -> a = typfun c -> fun (x : a) -> fun y -> x + 1 in f",
            [
              "Expecting type poly a, b -> a -> b -> a but got inconsistent type poly c -> ? -> ? -> Int",
              "Type variable a is called c in this definition",
            ],
          ),
          (
            "type b = Int in let f : poly a, b -> a -> b -> a = typfun a -> fun x -> fun (y : b) -> (y : String) in f",
            [
              "Expecting type poly a, b -> a -> b -> a but got inconsistent type poly a -> ? -> ? -> String",
            ],
          ),
          (
            "let f : poly a -> a -> a = typfun Int -> fun (x : a) -> x in f",
            ["Can't shadow type Int"],
          ),
          (
            "let p : (l = poly a -> a -> a, m = Int) = (l = fun (x : a) -> x, k = 1, m = 2) in p",
            [
              "Expecting a tuple of 2 elements but got 3 elements",
              "Unexpected label k; expecting labels l, m",
            ],
          ),
          (
            /* Written twice, l says nothing: nothing is expected of the
               function, as without it. */
            "let p : (l = poly a -> a -> a, m = Int) = (l = fun (x : a) -> x, l = 1, m = 2) in p",
            [
              "Type variable a is not bound",
              "Duplicate label",
              "Duplicate label",
            ],
          ),
        ];
        check(
          list(pair(string, list(string))),
          "what each says",
          programs,
          List.map(programs, ~f=((src, _)) => (src, messages(src))),
        );
      },
    ),
    test_case(
      "a part that is no value can use the variables, too (2955/F13)",
      `Quick,
      () =>
      List.iter(
        [
          /* the pattern of a filter */
          {|let f : poly a -> a -> a = hide (? : a) in fun x -> x in f@<Int>(1)|},
          /* a type whose name is not written yet */
          {|let f : poly a -> a -> a = type ? = a in fun x -> x in f@<Int>(1)|},
        ],
        ~f=src => {
          no_errors(src);
          check(binders, src, [("a", true)], fst(elab_binders(src)));
        },
      )
    ),
    test_case(
      "a name that the definition calls otherwise can be bound again (2955/F13)",
      `Quick,
      () => {
        let def = inner =>
          "let f : poly a -> a -> a = typfun b -> " ++ inner ++ " in f";
        List.iter(
          [
            "type a = Int in fun (x : b) -> let y : a = 1 in x",
            "fun (x : b) -> let id : poly a -> a -> a = fun (y : a) -> y in id@<b>(x)",
            "module a = { type t = Int } in fun (x : b) -> let y : a.t = 1 in x",
          ],
          ~f=inner =>
          no_errors(def(inner))
        );
        /* and is called otherwise again after that */
        let src =
          def("fun (x : b) -> let y = (type a = Int in (1 : a)) in (x : a)");
        check(
          list(string),
          src,
          ["Type variable a is called b in this definition"],
          messages(src),
        );
      },
    ),
    test_case(
      "each line of a module's signature is quantified, and no other name of it",
      `Quick,
      () => {
        let m = "module M : { let id : a -> a } = { let id = fun x -> x } in ";
        List.iter(
          ~f=
            ((src, ty)) => {
              no_errors(src);
              check(string, src, ty, typ_of(src));
            },
          [
            (m ++ "M", "{ let id : poly a -> a -> a }"),
            (m ++ "M.id", "poly a -> a -> a"),
            (m ++ "(M.id@<Int>(1), M.id@<Bool>(true))", "(Int, Bool)"),
            /* a second name of the module, and one with a signature */
            (
              m ++ "module N = M in (N.id@<Int>(1), N.id@<Bool>(true))",
              "(Int, Bool)",
            ),
            (m ++ "let n = M in n.id@<Int>(1)", "Int"),
            (
              m ++ "module N : { let id : b -> b } = M in N.id@<Int>(1)",
              "Int",
            ),
            /* a line for a module */
            (
              "module O : { module N : { let id : a -> a } } = { module N = { let id = fun x -> x } } in O.N.id@<Int>(1)",
              "Int",
            ),
            /* A member before the line is not free in it. */
            (
              "module M : { type a = Int; let f : a -> b -> b } = { type a = Int; let f = fun _ -> fun y -> y } in M.f@<Bool>(1)(true)",
              "Bool",
            ),
            /* the module as a whole, under a `poly` as written */
            (
              "module M : poly a -> { type T = a; let x : [a] } = { type T = a; let x = [] } in (M@<Int>).x",
              "[Int]",
            ),
          ],
        );
      },
    ),
    test_case(
      "a signature that leaves a member out keeps the `poly` of the others",
      `Quick,
      () => {
        let m = "module M : { let id : a -> a } = { let id = fun x -> x; let y = 1 } in ";
        let ids = m ++ "(M.id@<Int>(1), M.id@<Bool>(true))";
        no_errors(ids);
        check(string, ids, "(Int, Bool)", typ_of(ids));
        has_error(m ++ "M.y");
        /* also under the `poly` of an annotation, which adds a `typfun` */
        no_errors(
          "module M : poly a -> { let x : [a] } = { let x = []; let y = 1 } in (M@<Int>).x",
        );
      },
    ),
    test_case(
      "a lowercase name of a module is a type variable where a type goes",
      `Quick,
      () => {
        let f = "let m = { type T = Int } in let f : m -> m = fun x -> x in ";
        no_errors(f ++ "(f@<Int>(1), f@<Bool>(true))");
        check(
          string,
          f,
          "(Int, Bool)",
          typ_of(f ++ "(f@<Int>(1), f@<Bool>(true))"),
        );
        /* a capitalized one is not, and is an error */
        has_error("module M = { type T = Int } in let f : M -> M = ? in f");
      },
    ),
    test_case("a type member's definition quantifies nothing", `Quick, () =>
      List.iter(
        ~f=
          src =>
            check(
              list(testable_issue),
              src,
              [Marks([free_tvar("a")])],
              marks(src)
              |> List.filter(~f=(m: Mark.t) =>
                   switch (m) {
                   | TypFreeTypeVariable("a") => true
                   /* what else is wrong is not asked here */
                   | _ => false
                   }
                 )
              |> List.map(~f=m => Marks([m]))
              |> List.dedup_and_sort(~compare=Poly.compare),
            ),
        [
          "module M : { type T = a -> a } = { type T = Int -> Int } in M",
          "let m : { type T = a -> a; let f : T } = ? in m",
          "module M = { type T = a -> a } in M",
        ],
      )
    ),
    test_case(
      "the added `poly` is hidden outermost, and stays in a shown signature",
      `Quick,
      () => {
        let m = "module M : { let id : a -> a } = { let id = fun x -> x } in ";
        let shown = src => {
          let exp = parse_exp(src);
          let ty =
            type_of(~static_map=statics(exp), exp) |> Option.value_exn;
          Haz3lcore.TypToSegment.typ_to_segment(
            ~settings=
              Haz3lcore.ProjectorInfo.seg_settings(
                ~inline=true,
                ~show_implicit_quantifiers=false,
              ),
            ~ctx=Ctx.empty,
            ty,
          )
          |> Haz3lcore.Printer.of_segment(~holes="?");
        };
        check(string, "the member", "a -> a", shown(m ++ "M.id"));
        check(
          string,
          "a second name's member",
          "a -> a",
          shown(m ++ "module N = M in N.id"),
        );
        check(
          string,
          "the module",
          "{ let id:poly a -> a -> a }",
          shown(m ++ "M"),
        );
      },
    ),
    test_case(
      "a value-only import does not hide a free type variable from quantification",
      `Quick,
      () => {
        check(
          list(string),
          "value-only import keeps type variable free",
          [],
          messages(
            "module M = {let a = 1; let b = 2} in let f : a -> a = if (import M.(a) in ((? : a) == ?)) then fun x -> x else fun x -> x in f",
          ),
        );
        check(
          list(string),
          "type import still binds the type name locally",
          [],
          messages(
            "module M = {type a = Int} in let f = import M.(a) in fun (x : a) -> x + 1 in f(1)",
          ),
        );
        /* When the imported name `a` is a type in the receiver's signature,
           `a` is locally bound inside the condition, so `if (...) then id else id`
           keeps `id`'s polymorphism without wrapping the `if` in a second `typfun`. */
        let check_local_type_import = (~parse=parse_exp, src) => {
          no_errors(~parse, src);
          let (_, elab) =
            Statics.mk(
              CoreSettings.on,
              Builtins.ctx_init(Some(Int)),
              parse(src),
            );
          let typfuns = ref([]);
          let _ =
            Exp.map_term(
              ~f_exp=
                (continue, e) => {
                  switch (e.term) {
                  | TypFun(tp, _, _)
                      when ImplicitQuantification.is_implicit_tpat(tp) =>
                    typfuns :=
                      [(Typ.pretty_print_tvar(tp), true), ...typfuns^]
                  /* Only implicit typfuns are collected here. */
                  | _ => ()
                  };
                  continue(e);
                },
              elab,
            );
          check(
            binders,
            src ++ " does not wrap `if` in an extra typfun",
            [("a", true)],
            List.rev(typfuns^),
          );
        };
        let cond_if = cond =>
          "let id : a -> a = fun x -> x in let f : a -> a = if ("
          ++ cond
          ++ ") then id else id in (f@<Int>(1), f@<Bool>(true))";
        List.iter(
          ~f=check_local_type_import,
          [
            "module M = {type a = Int} in "
            ++ cond_if("import M.(a) in ((1 : a) == 1)"),
            "module M = {type a = Int} in "
            ++ cond_if("({import M.(a); let x : a = 1}).x == 1"),
            "module M = {module N = {type a = Int}} in "
            ++ cond_if("import M.N.(a) in ((1 : a) == 1)"),
            "module M = {type a = Int} in "
            ++ cond_if("import (M).(a) in ((1 : a) == 1)"),
            "module M = {type a = Int} in "
            ++ cond_if("import (M : ({type a = Int})).(a) in ((1 : a) == 1)"),
            "type S = {type a = Int} in module M : S = {type a = Int} in "
            ++ cond_if("import (M : S).(a) in ((1 : a) == 1)"),
            "let mk : Int -> {type a = Int} = fun _ -> {type a = Int} in "
            ++ cond_if("import mk(1).(a) in ((1 : a) == 1)"),
            "let mk : Int -> {type a = Int} = fun _ -> {type a = Int} in "
            ++ cond_if("import (mk)(1).(a) in ((1 : a) == 1)"),
            "let pmk : poly b -> Int -> {type a = Int} = typfun b -> fun _ -> {type a = Int} in "
            ++ cond_if("import pmk@<Int>(1).(a) in ((1 : a) == 1)"),
            "type Mk = Int -> {type a = Int} in let mk : Mk = fun _ -> {type a = Int} in "
            ++ cond_if("import mk(1).(a) in ((1 : a) == 1)"),
            "type PMk = poly b -> Int -> {type a = Int} in let pmk : PMk = typfun b -> fun _ -> {type a = Int} in "
            ++ cond_if("import pmk@<Int>(1).(a) in ((1 : a) == 1)"),
          ],
        );
        check_local_type_import(
          ~parse=Test_Statics_Prelude.parse_exp,
          "module M = {type a = Int} in "
          ++ cond_if("import ^^fold(M).(a) in ((1 : a) == 1)"),
        );
        /* An import directly around a polymorphic lambda passes the poly inside. */
        no_errors(
          "module M = {let y = 1} in let f : a -> a = import M.(y) in fun x -> x in (f@<Int>(1), f@<Bool>(true))",
        );
        /* A malformed import without a member list still quantifies `a` around `if`. */
        check(
          list(string),
          "malformed import leaves outer quantification intact",
          ["List the names to import, as in import M.(a, b) in …"],
          messages(
            "module M = {let a = 1} in let f : a -> a = if (import M in ((? : a) == ?)) then fun x -> x else fun x -> x in f",
          ),
        );
        /* Applying a non-function as an import receiver does not bind `a`. */
        check(
          bool,
          "non-function import receiver does not hide free type variable",
          true,
          !
            List.exists(
              marks(
                "let bad : Int = 1 in let f : a -> a = if (import bad(1).(a) in ((? : a) == ?)) then fun x -> x else fun x -> x in f",
              ),
              ~f=
                fun
                | TypFreeTypeVariable("a") => true
                /* Other marks come from applying a non-function receiver, not `a`. */
                | _ => false,
            ),
        );
      },
    ),
  ],
);
