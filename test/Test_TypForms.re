/* Laws and classifications that hold across every type form, checked on one
   sample of each, so a form added or changed is exercised by every operation
   that matches on forms. */

open Alcotest;
open Language;
module Abbreviate = Haz3lcore.Abbreviate;

let t = (term: Typ.term): Typ.t => Typ.fresh(term);
let tp = (term: TPat.term): TPat.t => TPat.fresh(term);
let name = TyVar.of_written;
let var = s => t(Var(name(s)));
let tvar = s => tp(Var(name(s)));
let int_ = () => t(Atom(Int));
let bool_ = () => t(Atom(Bool));
let unknown = () => t(Unknown(Internal));
let deferred = () => t(Deferral);
let arrow = (a, b) => t(Arrow(a, b));
let label = l => t(Label(l));
let label_of = (term: Language.Label.term): Language.Label.t =>
  IdTagged.fresh(term);
let entry_of = (label, ty): TupleEntry.t(Typ.t) =>
  Labeled(IdTagged.IdTag.fresh(), label_of(label), ty);
let tuple = tys => t(Prod(List.map(tys, ~f=ty => Grammar.Unlabeled(ty))));
let record = (l, ty) => t(Prod([entry_of(Label(l), ty)]));
let pair = () => t(TypTuple([int_(), bool_()]));
let exp = (term: Exp.term): Exp.t => IdTagged.fresh(term);
let sig_item = (term: Sig.term): Sig.t => IdTagged.fresh(term);
/* A signature of [items], as statics holds one: closed */
let signature = (items: list(Sig.t)): Typ.t =>
  TypeDecl.close(Ctx.empty, t(Sig(Open(items))));
let variant = (c, arg) =>
  ConstructorMap.Variant(c, ConstructorMap.empty_variant_ann, arg);

/* One sample of every form, and of the shapes operations tell apart. A
   function, so each use has ids of its own. */
let forms = (): list((string, Typ.t)) => [
  ("unknown", unknown()),
  ("synswitch", t(Unknown(SynSwitch))),
  ("hole", t(Unknown(Hole(EmptyHole)))),
  ("invalid", t(Unknown(Hole(Invalid("Nope"))))),
  ("int", int_()),
  ("float", t(Atom(Float))),
  ("string", t(Atom(String))),
  ("nat", t(Atom(Nat))),
  ("sint", t(Atom(SInt))),
  ("quote", t(DrvQuoteTy(Exp))),
  ("var", var("a")),
  ("list", t(List(int_()))),
  ("arrow", arrow(int_(), bool_())),
  ("abs", t(TypAbs(tvar("a"), var("a")))),
  ("apply", t(TypParamAp(var("F"), int_()))),
  ("apply many", t(TypParamAp(var("H"), pair()))),
  ("deferred", t(TypParamAp(var("F"), deferred()))),
  ("group", pair()),
  ("sum", t(Sum([variant("A", None), variant("B", Some(int_()))]))),
  ("bad sum", t(Sum([ConstructorMap.BadEntry(int_())]))),
  ("void", t(Sum([]))),
  ("tuple", tuple([int_(), bool_()])),
  ("record", record("x", int_())),
  (
    "record of two",
    t(
      Prod([entry_of(Label("x"), int_()), entry_of(Label("y"), bool_())]),
    ),
  ),
  (
    "part record",
    t(Prod([entry_of(Label("x"), int_()), Unlabeled(int_())])),
  ),
  ("explicitly unlabeled", t(Prod([entry_of(ExplicitNonlabel, int_())]))),
  ("label hole", t(Prod([entry_of(EmptyHole, int_())]))),
  ("bad label", t(Prod([entry_of(Invalid("1"), int_())]))),
  ("deferral", deferred()),
  ("label", label("x")),
  ("parens", t(Parens(int_()))),
  (
    "projector",
    t(
      Projector(
        {
          kind: ProjectorKind.Fold,
          model: "",
        },
        int_(),
      ),
    ),
  ),
  ("rec", t(Rec(tvar("r"), t(List(var("r")))))),
  ("poly", t(Poly(tvar("a"), arrow(var("a"), var("a"))))),
  (
    "poly many",
    t(
      Poly(
        tp(Tuple([tvar("a"), tvar("b")])),
        arrow(var("a"), var("b")),
      ),
    ),
  ),
  (
    "projection",
    t(ProdProjection(record("x", int_()), label_of(Label("x")))),
  ),
  (
    "extension",
    t(ProdExtension(record("x", int_()), record("y", int_()))),
  ),
  (
    "signature",
    signature([
      sig_item(SigType(tvar("T"), Some(int_()))),
      sig_item(
        SigType(tp(Param(tvar("P"), [tvar("q")])), Some(var("q"))),
      ),
      sig_item(SigLet(IdTagged.fresh(Var("v"): Pat.term))),
      sig_item(Invalid("?")),
      sig_item(EmptyHole),
      sig_item(MultiHole([Typ(var("T"))])),
    ]),
  ),
];

let ctx = () => Builtins.ctx_init(None);

/* The names of the samples [p] holds of. */
let holding = (p: Typ.t => bool): list(string) =>
  List.filter_map(forms(), ~f=((n, ty)) => p(ty) ? Some(n) : None);

let check_holding = (what, expected, p) =>
  check(list(string), what, expected, holding(p));

let same = (what, a: Typ.t, b: Typ.t) =>
  if (!Typ.fast_equal(a, b)) {
    failf("%s: %s is not %s", what, Typ.show(a), Typ.show(b));
  };

/* [f] of every sample. */
let each = (f: (string, Typ.t) => unit) =>
  List.iter(forms(), ~f=((n, ty)) => f(n, ty));

/* [ty] written through an alias, and the context binding the alias: comparing
   the two runs the comparison of their form, where a type given twice is equal
   at once. The names free in the samples are bound as well, as an unbound name
   is unknown, and equal to any other. */
let through_alias = (ty: Typ.t): (Ctx.t, Typ.t) => {
  let ctx =
    List.fold(
      [
        ("a", TypKind.Type),
        ("b", TypKind.Type),
        ("F", TypKind.of_param_count(1)),
        ("G", TypKind.of_param_count(1)),
        ("H", TypKind.of_param_count(2)),
      ],
      ~init=ctx(),
      ~f=(ctx, (x, typ_kind)) =>
      Ctx.extend_tvar(
        ctx,
        {
          name: name(x),
          in_term: name(x),
          id: Id.mk(),
          written_at: None,
          kind: Abstract,
          typ_kind,
        },
      )
    );
  (
    Ctx.extend_alias(ctx, name("Alias"), Id.mk(), ty),
    t(Var(name("Alias"))),
  );
};

/* A type no sample is, or is equal to. */
let other = () => t(List(t(List(t(Atom(String))))));

/* Samples of `forms`, by name, with one part changed: one for each part of
   each form that has parts. A projection and an extension are
   compared as their results. A group of arguments is no type, and reads `?`. */
let one_part_changed = (): list((string, Typ.t)) => [
  ("quote", t(DrvQuoteTy(Typ))),
  ("var", var("b")),
  ("list", t(List(bool_()))),
  ("arrow", arrow(bool_(), bool_())),
  ("arrow", arrow(int_(), int_())),
  ("abs", t(TypAbs(tvar("a"), int_()))),
  ("abs", t(TypAbs(tp(Tuple([tvar("a"), tvar("b")])), var("a")))),
  ("apply", t(TypParamAp(var("G"), int_()))),
  ("apply", t(TypParamAp(var("F"), bool_()))),
  ("apply many", t(TypParamAp(var("H"), t(TypTuple([int_(), int_()]))))),
  ("deferred", t(TypParamAp(var("G"), deferred()))),
  ("sum", t(Sum([variant("A", None), variant("B", Some(bool_()))]))),
  ("sum", t(Sum([variant("A", None), variant("B", None)]))),
  ("sum", t(Sum([variant("A", None), variant("C", Some(int_()))]))),
  ("sum", t(Sum([variant("A", None)]))),
  ("tuple", tuple([int_(), int_()])),
  ("tuple", tuple([int_(), bool_(), int_()])),
  ("record", record("x", bool_())),
  ("record", record("y", int_())),
  ("label", label("y")),
  (
    "record of two",
    t(
      Prod([entry_of(Label("x"), int_()), entry_of(Label("y"), int_())]),
    ),
  ),
  (
    "part record",
    t(Prod([entry_of(Label("y"), int_()), Unlabeled(int_())])),
  ),
  ("explicitly unlabeled", t(Prod([entry_of(ExplicitNonlabel, bool_())]))),
  ("parens", t(Parens(bool_()))),
  ("rec", t(Rec(tvar("r"), t(List(int_()))))),
  ("poly", t(Poly(tvar("a"), arrow(var("a"), int_())))),
  (
    "poly many",
    t(
      Poly(
        tp(Tuple([tvar("a"), tvar("b")])),
        arrow(var("b"), var("b")),
      ),
    ),
  ),
  (
    "projection",
    t(ProdProjection(record("x", bool_()), label_of(Label("x")))),
  ),
  (
    "extension",
    t(ProdExtension(record("x", int_()), record("y", bool_()))),
  ),
  (
    "signature",
    signature([sig_item(SigLet(IdTagged.fresh(Var("w"): Pat.term)))]),
  ),
];

let check_equal_up_to_aliases = (what, expected, ctx, a, b) => {
  check(bool, what, expected, Typ.equal_up_to_aliases(ctx, a, b));
  check(
    bool,
    what ++ ", the other way round",
    expected,
    Typ.equal_up_to_aliases(ctx, b, a),
  );
};

let classification_tests = [
  test_case(
    "which forms each predicate accepts",
    `Quick,
    () => {
      check_holding("is_arrow", ["arrow"], Typ.written_arrow);
      check_holding("is_sig", ["signature"], Typ.written_sig);
      check_holding("is_void", ["bad sum", "void"], Typ.written_void);
      check_holding("is_syn", ["synswitch"], Typ.is_syn);
      check_holding("is_syn_switch", ["synswitch"], Typ.is_syn_switch);
      check_holding("is_syn_plus", ["synswitch"], Typ.is_syn_plus);
      check_holding(
        "MatchedTyp.atom",
        [
          "int",
          "float",
          "string",
          "nat",
          "sint",
          "parens",
          "projector",
          /* of an Int entry */
          "projection",
        ],
        ty =>
        Option.is_some(MatchedTyp.atom(Ctx.empty, ty))
      );
      check_holding(
        "has a variable free", ["var", "apply", "apply many", "deferred"], ty =>
        !List.is_empty(Typ.free_vars(ty))
      );
      check_holding(
        "has an unknown",
        ["unknown", "synswitch", "hole", "invalid", "signature"],
        Typ.has_unknown,
      );
    },
  ),
  test_case("every form has a class with a name", `Quick, () =>
    each((n, ty) =>
      check(
        bool,
        n,
        true,
        String.length(Typ.show_cls(Typ.cls_of_term(Typ.written_term(ty))))
        > 0,
      )
    )
  ),
];

let law_tests = [
  test_case(
    "function_form keeps an outer alias when a poly binder shadows its name",
    `Quick,
    () => {
      let a = name("A");
      let f = name("F");
      let ctx =
        Ctx.extend_alias(Ctx.empty, a, Id.mk(), arrow(int_(), int_()))
        |> Ctx.extend_alias(_, f, Id.mk(), t(Var(a)));
      let ty = t(Poly(tvar("A"), t(Var(f))));
      let actual = Typ.function_form(ctx, ty);
      let s = Definition.scope(ctx);
      let expected = Definition.function_form(s, Definition.of_typ(s, ty));
      check(
        bool,
        "outer alias still resolves to an arrow",
        true,
        Poly.equal(actual, Some(`Arrow)),
      );
      check(
        bool,
        "agrees with Definition.function_form",
        true,
        Poly.equal(actual, expected),
      );
      check(
        bool,
        "original context still sees the alias as an arrow",
        true,
        Typ.is_arrow(ctx, t(Var(f))),
      );
      check(
        bool,
        "the shadowed binder itself is abstract",
        true,
        Poly.equal(
          Typ.function_form(ctx, t(Poly(tvar("A"), t(Var(a))))),
          None,
        ),
      );
    },
  ),
  test_case(
    "a type argument group is neither a hole nor a product",
    `Quick,
    () => {
      let args = [int_(), bool_()];
      let group = t(TypTuple(args));
      let (ctx, alias) = through_alias(group);
      check(
        bool,
        "known arguments",
        false,
        Typ.is_unknown(Ctx.empty, group),
      );
      check(
        bool,
        "product classification",
        true,
        Poly.equal(Typ.tuple_type(Ctx.empty, group), Typ.NoTuple),
      );
      check(
        bool,
        "arguments and their annotations through a name",
        true,
        Poly.equal(Typ.view(ctx, alias), Typ.View.TypTuple(args)),
      );
    },
  ),
  test_case("an unbound name remains a variable", `Quick, () =>
    switch (Typ.view(Ctx.empty, var("free"))) {
    | Variable(x, []) =>
      check(string, "free name", "free", TyVar.written(x))
    | _ => fail("expected the free variable without arguments")
    }
  ),
  test_case(
    "a variable keeps each argument group in application order",
    `Quick,
    () => {
      let (ctx, h, _) =
        Typ.bind_tvar(
          Ctx.empty,
          ~name=name("H"),
          ~typ_kind=Arrow([Type, Type], Arrow([Type], Type)),
          tvar("H"),
          Abstract,
        );
      let fn = t(TypParamAp(t(Var(h)), pair()));
      switch (Typ.view(ctx, t(TypParamAp(fn, bool_())))) {
      | Variable(x, [first, second]) =>
        check(bool, "callee", true, TyVar.equal(h, x));
        same("first group", pair(), first);
        same("second group", bool_(), second);
      | _ => fail("expected H(Int, Bool)(Bool) with two argument groups")
      };
    },
  ),
  test_case(
    "a lone deferral has the empty hole as its head",
    `Quick,
    () => {
      let ty = deferred();
      let hole = t(Unknown(Hole(EmptyHole)));
      let empty = head =>
        Poly.equal(Typ.written_term(hole), Typ.written_term(head));
      check(bool, "head", true, empty(Typ.head(Ctx.empty, ty)));
      check(
        bool,
        "matched head",
        true,
        empty(MatchedTyp.head(Ctx.empty, ty)),
      );
      check(
        bool,
        "view",
        true,
        Poly.equal(Typ.view(Ctx.empty, ty), Typ.view(Ctx.empty, hole)),
      );
    },
  ),
  test_case(
    "each form equals, meets and differs from itself not at all", `Quick, () =>
    each((n, ty) => {
      check(bool, n ++ " fast_equal", true, Typ.fast_equal(ty, ty));
      check(bool, n ++ " equal", true, Typ.equal(ty, ty));
      let (aliased, alias) = through_alias(ty);
      check_equal_up_to_aliases(
        n ++ " equal_up_to_aliases",
        true,
        aliased,
        ty,
        alias,
      );
      check(
        bool,
        n ++ " meet",
        true,
        Option.is_some(Typ.meet(ctx(), ty, ty)),
      );
      check(
        bool,
        n ++ " consistent",
        true,
        Typ.is_consistent(ctx(), ty, ty),
      );
      check(int, n ++ " diff", 0, List.length(Typ.diff(ty, ty)));
    })
  ),
  test_case("a form with one part changed is told apart", `Quick, () =>
    List.iter(
      one_part_changed(),
      ~f=((n, changed)) => {
        let ty = List.Assoc.find_exn(forms(), n, ~equal=String.equal);
        let (aliased, alias) = through_alias(changed);
        check_equal_up_to_aliases(n, false, aliased, ty, alias);
      },
    )
  ),
  test_case("meet is defined the same way round for every pair", `Quick, () =>
    each((n1, a) =>
      each((n2, b) => {
        let meets = (x, y) => Option.is_some(Typ.meet(ctx(), x, y));
        check(bool, n1 ++ " and " ++ n2, meets(a, b), meets(b, a));
        /* Forms that are equal are consistent. */
        if (Typ.fast_equal(a, b)) {
          check(bool, n1 ++ " ~ " ++ n2, true, meets(a, b));
        };
        ignore(Typ.equal_up_to_aliases(ctx(), a, b): bool);
        ignore(Typ.diff(~ctx=ctx(), a, b): list(Id.t));
        ignore(Typ.match_synswitch(a, b): Typ.t);
      })
    )
  ),
  test_case("a synswitch is filled by any form", `Quick, () =>
    each((n, ty) =>
      same(n, ty, Typ.match_synswitch(t(Unknown(SynSwitch)), ty))
    )
  ),
  test_case("substituting an absent variable changes nothing", `Quick, () =>
    each((n, ty) => {
      same(n, ty, Typ.subst(int_(), tvar("zz"), ty));
      same(n, ty, Typ.subst_many([int_()], [tvar("zz")], ty));
      /* A replacement naming a binder of the type renames it apart. */
      ignore(Typ.subst(var("a"), tvar("zz"), ty): Typ.t);
      ignore(Typ.subst(var("r"), tvar("a"), ty): Typ.t);
      ignore(
        Typ.subst_many([var("b"), var("a")], [tvar("a"), tvar("b")], ty): Typ.t,
      );
    })
  ),
  test_case("binding names and resolving them leaves closed forms", `Quick, () =>
    each((n, ty) => {
      /* Resolution records what a quoted value refers to, even when
         it is free. unbound_to_unknown then closes the type variables. */
      let resolved = Typ.resolve_vars(ctx(), ty);
      same(n, resolved, Typ.resolve_vars(ctx(), resolved));
      let closed = Typ.unbound_to_unknown(ctx(), resolved);
      check(int, n, 0, List.length(Typ.free_vars(closed)));
      same(n, closed, Typ.resolve_vars(ctx(), closed));
      let (ctx, _, _) =
        Typ.bind_tvar(ctx(), ~name=name("a"), tvar("a"), Ctx.Abstract);
      ignore(Typ.resolve_vars(ctx, ty): Typ.t);
      let (_, shown) = Typ.show_vars_in(~ctx, [ty], ty);
      ignore(shown: Id.Map.t(Typ.shown_var));
    })
  ),
  test_case("printing and copying keep the form", `Quick, () =>
    each((n, ty) => {
      same(n ++ " all_ids_temp", ty, Typ.all_ids_temp(ty));
      same(
        n ++ " replace_temp",
        ty,
        Typ.replace_temp(Typ.all_ids_temp(ty)),
      );
      same(n ++ " uniquify_ids", ty, fst(Typ.uniquify_ids(ty)));
      same(n ++ " written_apart", ty, Typ.written_apart(ty));
      ignore(Typ.forget_tokens(ty): Typ.t);
      ignore(Typ.pretty_print(ty): string);
      same(n ++ " sexp", ty, Typ.t_of_sexp(Typ.sexp_of_t(ty)));
    })
  ),
  test_case("equal forms hash alike", `Quick, () =>
    each((n, ty) =>
      check(
        bool,
        n,
        true,
        Stdlib.(TypHash.hash(ty) == TypHash.hash(Typ.all_ids_temp(ty))),
      )
    )
  ),
  test_case("a type that is its own head has nothing to unfold", `Quick, () =>
    each((n, ty) =>
      if (Typ.is_own_head(ty)) {
        same(n ++ " head", ty, Typ.head(ctx(), ty));
        check(bool, n, false, Option.is_some(Typ.folded(ctx(), ty)));
      }
    )
  ),
  test_case("an alias preserves the view, including its parts", `Quick, () =>
    each((n, ty) => {
      let (ctx, alias) = through_alias(ty);
      check(
        bool,
        n,
        true,
        Poly.equal(Typ.view(ctx, ty), Typ.view(ctx, alias)),
      );
    })
  ),
  test_case(
    "a hidden type function keeps its path and its arguments",
    `Quick,
    () => {
      let member = tp(Param(tvar("F"), [tvar("a")]));
      let typ = signature([sig_item(SigType(member, None))]);
      let (ctx, m) =
        Typ.bind_var(Ctx.empty, ~name="m", ~id=Id.mk(), ~typ, ());
      let path = Typ.project(t(Var(m)), ["F"]);
      let ctx = Ctx.extend_alias(ctx, name("A"), Id.mk(), path);
      switch (Typ.view(ctx, t(TypParamAp(var("A"), int_())))) {
      | Hidden(owner, [arg]) =>
        same("member", path, owner);
        same("argument", int_(), arg);
      | _ => fail("expected m.F applied to Int")
      };
    },
  ),
  test_case("reducing is stable on its own result", `Quick, () =>
    each((n, ty) => {
      let head = Typ.head(ctx(), ty);
      same(n ++ " head", head, Typ.head(ctx(), head));
      let normal = Typ.normalize(ctx(), ty);
      same(n ++ " normalize", normal, Typ.normalize(ctx(), normal));
      ignore(TypeDecl.close(ctx(), ty): Typ.t);
      ignore(Typ.has_fun_up_to_aliases(ctx(), ty): bool);
      ignore(Typ.get_sum_constructors(ctx(), ty): option(Typ.sum_map));
      ignore(Typ.beta(ty, int_()): option(Typ.t));
      ignore(
        Typ.beta(t(TypParamAp(var("F"), deferred())), ty): option(Typ.t),
      );
      ignore(Typ.last_call(ctx(), ty): Typ.t);
      ignore(Typ.folded(ctx(), ty): option(Typ.t));
      ignore(Definition.is_contractive(ctx(), ty): bool);
    })
  ),
  test_case("every form inside every type former", `Quick, () =>
    each((n, ty) => {
      let (aliased, alias) = through_alias(ty);
      /* What the former holds, all of which its type depends on. */
      let holding = [
        ty => t(List(ty)),
        ty => t(Parens(ty)),
        ty => arrow(ty, ty),
        /* An entry that is `?` as written may take a label, and one that is an
           alias of it takes none. */
        ty =>
          t(
            Prod([
              TupleEntry.close_type_if(true, Unlabeled(ty)),
              Unlabeled(int_()),
            ]),
          ),
        ty => record("x", ty),
        ty => t(Prod([entry_of(ExplicitNonlabel, ty)])),
        ty => t(Sum([variant("C", Some(ty))])),
        ty => t(Rec(tvar("s"), ty)),
        ty => t(Poly(tvar("s"), ty)),
        ty => t(TypAbs(tvar("s"), ty)),
        ty =>
          t(
            Sig(
              Closed(
                ClosedSig.of_items([
                  sig_item(SigType(tvar("S"), Some(ty))),
                ]),
              ),
            ),
          ),
      ];
      /* Those whose type may not depend on it: projecting from or extending
         what is not a product, applying what is no type function and a group of
         arguments are unknown. */
      let dropping = [
        ty => t(TypTuple([ty, int_()])),
        ty => t(TypParamAp(ty, int_())),
        ty => t(ProdProjection(ty, label_of(Label("x")))),
        ty => t(ProdExtension(ty, ty)),
      ];
      List.iter(holding, ~f=former =>
        check_equal_up_to_aliases(
          n ++ " or another",
          false,
          aliased,
          former(other()),
          former(alias),
        )
      );
      List.iter(holding @ dropping, ~f=former =>
        check_equal_up_to_aliases(
          n,
          true,
          aliased,
          former(ty),
          former(alias),
        )
      );
      /* `F` applied to each is compared with the other applications, in
         "every form applies, and is applied, without expanding". */
      List.iter(
        [ty => t(TypParamAp(var("F"), ty)), ...holding @ dropping],
        ~f=former => {
          let outer = former(ty);
          ignore(Typ.meet(ctx(), outer, outer): option(Typ.t));
          ignore(Typ.normalize(ctx(), outer): Typ.t);
          ignore(Typ.has_fun_up_to_aliases(ctx(), outer): bool);
          ignore(Typ.pretty_print(outer): string);
          ignore(Typ.free_vars(outer): list(TyVar.t));
          ignore(Typ.unbound_to_unknown(ctx(), outer): Typ.t);
          ignore(Kinding.kind_of_typ(ctx(), outer): TypKind.t);
          ignore(Kinding.erase_kind_errors(ctx(), outer): Typ.t);
          ignore(Ctx.result_head_name_of(outer): option(TyVar.t));
        },
      );
    })
  ),
  test_case(
    "a projection from a type variable, or what is only itself, is unknown",
    `Quick,
    () => {
      let (ctx, alias) = through_alias(unknown());
      let wrap = ty => t(Rec(tvar("r"), ty));
      let dot = ty => t(ProdProjection(ty, label_of(Label("x"))));
      /* The family returns its argument, discarding the recursive call. */
      let call = t(TypParamAp(var("r"), var("z")));
      let body = t(TypParamAp(t(TypAbs(tvar("u"), var("z"))), call));
      let family = wrap(t(TypAbs(tvar("z"), body)));
      let apply = arg => t(TypParamAp(family, arg));
      let check = (expected, ty) =>
        check_equal_up_to_aliases(
          Typ.pretty_print(ty),
          expected,
          ctx,
          ty,
          unknown(),
        );
      /* An error where it is written, at whatever arguments. */
      let of_variable = dot(var("a"));
      List.iter(
        [
          wrap(alias),
          apply(dot(record("x", alias))),
          wrap(of_variable),
          apply(of_variable),
          wrap(var("r")),
        ],
        ~f=check(true),
      );
      check(false, apply(int_()));
    },
  ),
];

/* A type alias context: two parameterized families, and an alias of an alias
   of one instance. */
let ctx_in = (src: string): Ctx.t => {
  let parsed = Test_Abbreviate.parse(src ++ " in 0");
  let (map, _) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Operators.default_mode)),
      parsed,
    );
  let rec body = (e: Exp.t) =>
    switch (e.term) {
    | TyAlias(_, _, e) => body(e)
    /* A wildcard on purpose: the first expression that is not a type alias,
       whatever its form, is the body being looked for. */
    | _ => e
    };
  Info.ctx_of(Language.Id.Map.find_exn(map, Exp.rep_id(body(parsed))));
};

let aliases = "type Color = Red + Green in type Option(a) = None + Some(a) in type Both(a, b) = + Two(a, b) in type Flip(a, b) = Both(b, a) in type Flag = Option(Bool) in type Again = Flag";

let ap = (f, args) =>
  switch (args) {
  | [] => failf("%s is applied to no arguments", f)
  | [arg] => t(TypParamAp(var(f), arg))
  /* Several arguments are applied as one group. */
  | _ => t(TypParamAp(var(f), t(TypTuple(args))))
  };

let constructor_tests = [
  test_case(
    "a recursive type keeps its name through a chain of others",
    `Quick,
    () => {
      let trees = "type T(a) = + E + N(a, T(a)) in type A = T(Int) in type B = A in type R = + Z + S(R) in type Q = R in type P = Q";
      let payload = (ctr, name) => {
        let ctx = ctx_in(trees);
        switch (Typ.view(ctx, Typ.resolve_vars(ctx, var(name)))) {
        | Sum(sm) =>
          Option.join(ConstructorMap.get_entry(ctr, sm))
          |> Option.value_map(~default="none", ~f=Typ.pretty_print)
        /* Each of these is a sum. */
        | _ => "no sum"
        };
      };
      check(string, "a function's use", "(Int, T(Int))", payload("N", "B"));
      /* As its definition writes it. */
      check(string, "a type's", "R", payload("S", "P"));
    },
  ),
  test_case(
    "a constructor takes its type arguments from the expected type",
    `Quick,
    () => {
      let ctx = ctx_in(aliases);
      let args = (ctr, ana) =>
        ConstructorStaticsHelpers.resolve(
          ctx,
          ctr,
          Typ.resolve_vars(ctx, ana),
          None,
        ).
          type_args;
      let check_args = (what, ctr, ana, expected) => {
        let got = args(ctr, ana);
        check(
          int,
          what ++ " arity",
          List.length(expected),
          List.length(got),
        );
        List.iter2_exn(expected, got, ~f=(e, g) => same(what, e, g));
      };
      let check_int = (what, ana) =>
        check_args(what, "Some", ana, [int_()]);
      check_int("applied", ap("Option", [int_()]));
      check_int("parenthesized", t(Parens(ap("Option", [int_()]))));
      check_int("arrow result", arrow(bool_(), ap("Option", [int_()])));
      check_int(
        "projected",
        t(
          ProdProjection(
            record("o", ap("Option", [int_()])),
            label_of(Label("o")),
          ),
        ),
      );
      check_args("through an alias", "Some", var("Again"), [bool_()]);
      check_args(
        "two parameters",
        "Two",
        ap("Both", [int_(), bool_()]),
        [int_(), bool_()],
      );
      check_args(
        "through an alias that reorders them",
        "Two",
        ap("Flip", [int_(), bool_()]),
        [bool_(), int_()],
      );
      check_args(
        "no expected type",
        "Two",
        unknown(),
        [unknown(), unknown()],
      );
      check_args("monomorphic", "Red", var("Color"), []);
      check_args("undeclared", "Unbound", int_(), []);
      /* Against any form, one argument per parameter, except that a `poly`
         expected type leaves the constructor polymorphic. */
      each((n, ana) => {
        let arity = k => String.is_prefix(n, ~prefix="poly") ? 0 : k;
        check(int, n, arity(1), List.length(args("Some", ana)));
        check(int, n, arity(2), List.length(args("Two", ana)));
        check(
          int,
          n ++ " in a pattern",
          1,
          List.length(
            ConstructorStaticsHelpers.resolve(
              ~allow_poly=false,
              ctx,
              "Some",
              ana,
              None,
            ).
              type_args,
          ),
        );
        ignore(args("Some", arrow(int_(), ana)): list(Typ.t));
        ignore(
          args("Some", t(ProdProjection(ana, label_of(Label("x"))))):
                                                                    list(
                                                                    Typ.t,
                                                                    ),
        );
        ignore(
          args(
            "Some",
            t(ProdProjection(tuple([ana]), label_of(EmptyHole))),
          ): list(Typ.t),
        );
        ignore(args("Some", t(TypParamAp(ana, int_()))): list(Typ.t));
        ignore(
          ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, "Some"):
                                                                    option(
                                                                    Typ.t,
                                                                    ),
        );
        ignore(ConstructorStaticsHelpers.exp_typ(ctx, "Some", ana, None));
        ignore(MatchedTyp.ana_ctr_decl(ctx, "Some", ana));
      });
    },
  ),
  test_case(
    "a type application on a constructor bundles its arguments",
    `Quick,
    () => {
      let ctor = exp(Constructor("C", None));
      let wrap = args =>
        ConstructorStaticsHelpers.wrap_typ_param_aps(ctor, args).term;
      check(bool, "none", true, Stdlib.(wrap([]) == ctor.term));
      switch (wrap([int_()]), wrap([int_(), bool_()])) {
      | (TypAp(_, one), TypAp(_, args)) =>
        let two =
          switch (Typ.written_term(args)) {
          | TypTuple(ts) => ts
          | _ => fail("expected a type tuple")
          };
        same("one", int_(), one);
        check(int, "two", 2, List.length(two));
      /* A wildcard on purpose: any shape but the two applications means the
         arguments were not bundled as expected. */
      | _ => fail("expected type applications")
      };
    },
  ),
];

let shape_tests = [
  test_case("matched shapes of every form", `Quick, () =>
    each((n, ty) => {
      let ctx = ctx();
      ignore(MatchedTyp.head(ctx, ty): Typ.t);
      ignore(MatchedTyp.arrow(ctx, ty));
      let (a, b) = MatchedTyp.arrow_tolerant(ctx, ty);
      ignore((a, b): (Typ.t, Typ.t));
      ignore(MatchedTyp.poly_pair_tolerant(ctx, ty));
      ignore(MatchedTyp.list_tolerant(ctx, ty): Typ.t);
      ignore(
        MatchedTyp.args(ctx, ty, 2):
                                      result(
                                        list(TupleEntry.t(Typ.t)),
                                        int,
                                      ),
      );
      let (items, tys) =
        MatchedTyp.prod(ctx, [1, 2], _ => TupleEntry.Open, ty);
      check(int, n, List.length(items), List.length(tys));
      ignore(MatchedTyp.ana_ctr_decl(ctx, "A", ty));
    })
  ),
  test_case(
    "deferred slots make a type function",
    `Quick,
    () => {
      check(
        list(string),
        "only a bare _",
        ["deferral"],
        holding(TypDeferral.is_deferral),
      );
      check_holding("group", ["group"], ty =>
        Option.is_some(TypDeferral.group(ty))
      );
      each((n, ty) => {
        let expands = arg =>
          Option.is_some(
            TypDeferral.expand(
              ~annotation=Grammar.written(ty).annotation,
              var("F"),
              arg,
            ),
          );
        check(bool, n, TypDeferral.has_deferral(ty), expands(ty));
        /* A group with one deferred slot binds one argument. */
        check(bool, n, true, expands(t(TypTuple([ty, deferred()]))));
        check(
          bool,
          n,
          true,
          expands(t(TypTuple([deferred(), ty, deferred()]))),
        );
        ignore(TypDeferral.expand_ap(ty));
        ignore(TypDeferral.expand_ap(t(TypParamAp(ty, deferred()))));
        /* The binder is named apart from whatever the type mentions. */
        ignore(
          TypDeferral.expand(
            ~annotation=Grammar.written(ty).annotation,
            ty,
            deferred(),
          ),
        );
      });
    },
  ),
  test_case(
    "type pattern names and binders",
    `Quick,
    () => {
      let param = tp(Param(tvar("F"), [tvar("a")]));
      let samples = [
        ("var", tvar("T"), Some("T"), 1),
        ("param", param, Some("F"), 1),
        ("parens", tp(Parens(tvar("T"))), Some("T"), 1),
        ("tuple", tp(Tuple([tvar("a"), tvar("b")])), None, 2),
        ("invalid", tp(Invalid("x")), None, 1),
        ("hole", tp(EmptyHole), None, 1),
        ("multi", tp(MultiHole([])), None, 1),
      ];
      List.iter(
        samples,
        ~f=((n, p, head, binders)) => {
          check(
            option(string),
            n,
            head,
            Option.map(TPat.head_name_of(p), ~f=TyVar.written),
          );
          check(int, n, binders, List.length(TPat.binders_of(p)));
          ignore(TPat.to_written(p): TPat.t);
          ignore(TPat.rename(name("z"), p): TPat.t);
          check(bool, n, true, TPat.equal(p, p));
          let cls = TPat.cls_of_term(p.term);
          check(
            bool,
            n,
            true,
            TPat.equal_cls(cls, TPat.cls_of_sexp(TPat.sexp_of_cls(cls))),
          );
          check(bool, n, true, String.length(TPat.show_cls(cls)) > 0);
          ignore(Typ.pretty_print_tvar(p): string);
          ignore(Typ.bind_apart(ctx(), p): Ctx.t);
          ignore(Typ.bind_tpat_abstract(~site=false, ctx(), p));
        },
      );
    },
  ),
  test_case(
    "kinds print and compare by shape",
    `Quick,
    () => {
      let unary = TypKind.of_param_count(1);
      let binary = TypKind.of_param_count(2);
      let nested = TypKind.arrows([unary], TypKind.Type);
      check(string, "unary", "Type -> Type", TypKind.to_string(unary));
      check(
        string,
        "binary",
        "(Type, Type) -> Type",
        TypKind.to_string(binary),
      );
      check(
        string,
        "higher",
        "(Type -> Type) -> Type",
        TypKind.to_string(nested),
      );
      let kinds = [TypKind.Unknown, Type, unary, binary, nested];
      List.iter(kinds, ~f=a =>
        List.iter(
          kinds,
          ~f=b => {
            check(
              bool,
              TypKind.show(a) ++ " / " ++ TypKind.show(b),
              TypKind.equal(a, Unknown)
              || TypKind.equal(b, Unknown)
              || TypKind.equal(a, b),
              TypKind.consistent(a, b),
            );
            check(
              bool,
              "sexp",
              true,
              TypKind.equal(a, TypKind.t_of_sexp(TypKind.sexp_of_t(a))),
            );
          },
        )
      );
    },
  ),
];

let show_typ = (ty: Typ.t): string =>
  Haz3lcore.ExpToSegment.any_to_segment(
    ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
    ~settings=Test_Abbreviate.abbrev_settings,
    Typ(ty),
  )
  |> Test_Abbreviate.seg_to_str;

/* At every limit, [ty] fits, and what it lacks is marked. */
let abbreviated_typ = (~every=1, ty: Typ.t) => {
  let full = show_typ(ty);
  for (i in 0 to (String.length(full) + 9) / every) {
    let limit = 1 + i * every;
    let shown =
      show_typ(fst(Test_Abbreviate.abbreviate_typ(~available=limit, ty)));
    if (Test_Abbreviate.display_width(shown) > limit) {
      failf("%s within %d columns is %s", full, limit, shown);
    };
    if (!Test_AbbreviateCuts.is_a_cut_of(~shown, full)) {
      failf("%s is cut to %s, which is not it with marks", full, shown);
    };
  };
};

let pat = (term: Pat.term): Pat.t => IdTagged.fresh(term);
let mod_item = (term: Mod.term): Mod.t => IdTagged.fresh(term);
let mpat = (term: MPat.term): MPat.t => IdTagged.fresh(term);
let evar = s => exp(Var(s));

/* One term of each sort and shape that can end a signature item. */
let endings = (): list((string, Any.t)) => {
  let exps: list(Exp.term) = [
    Var("abc"),
    Invalid("?!"),
    EmptyHole,
    Undefined,
    LabelLit("abc"),
    Constructor("Abc", None),
    Tuple([]),
    ListLit(([evar("abc")], Typ.unsettled)),
    Parens(evar("abc")),
    Tuple([Unlabeled(evar("a")), Unlabeled(evar("b"))]),
    Ap(Forward, evar("f"), evar("a")),
    Test(evar("abc")),
  ];
  let pats: list(Pat.term) = [
    Var("abc"),
    Wild,
    EmptyHole,
    LabelLit("abc"),
    ListLit([pat(Var("abc"))]),
    Parens(pat(Var("abc"))),
    Tuple([Unlabeled(pat(Var("a"))), Unlabeled(pat(Var("b")))]),
    Asc(pat(Var("a")), var("abc")),
  ];
  let tpats: list(TPat.term) = [
    Var(name("abc")),
    Invalid("abc"),
    EmptyHole,
    Parens(tvar("abc")),
    Tuple([tvar("a"), tvar("b")]),
    Param(tvar("F"), [tvar("a")]),
  ];
  List.map(exps, ~f=e => ("exp", Exp(exp(e)): Any.t))
  @ List.map(pats, ~f=p => ("pat", Pat(pat(p)): Any.t))
  @ List.map(tpats, ~f=p => ("tpat", TPat(tp(p)): Any.t))
  @ [
    ("mod type", Mod(mod_item(ModType(tvar("T"), var("abc"))))),
    ("mod let", Mod(mod_item(ModLet(pat(Var("x")), evar("abc"))))),
    ("mod exp", Mod(mod_item(ModExp(evar("abc"))))),
    ("mpat var", MPat(mpat(Var("Abc")))),
    ("mpat asc", MPat(mpat(Asc(mpat(Var("M")), var("abc"))))),
    ("sig let", Sig(sig_item(SigLet(pat(Var("abc")))))),
    ("sig type", Sig(sig_item(SigType(tvar("T"), Some(var("abc")))))),
    (
      "sig module",
      Sig(
        sig_item(SigModule(mpat(Asc(mpat(Var("Name")), var("abc"))))),
      ),
    ),
    ("sig module name", Sig(sig_item(SigModule(mpat(Var("Name")))))),
  ];
};

/* Measure the complete sweep in the full run. Keep representative cuts
   in the quick run, which now prints several candidates at each width. */
let at_budgets = (name, holds: (~every: int) => unit) => [
  test_case(name, `Quick, () => holds(~every=16)),
  test_case(name ++ ", every one", `Slow, () => holds(~every=1)),
];

let abbreviate_tests =
  at_budgets(
    "each type form fits its budget, alone and as an operand", (~every) => {
    let abbreviated_typ = abbreviated_typ(~every);
    List.iter(
      forms(),
      ~f=((_, ty)) => {
        abbreviated_typ(ty);
        if (every == 1) {
          abbreviated_typ(arrow(ty, int_()));
          abbreviated_typ(arrow(int_(), ty));
          abbreviated_typ(t(List(ty)));
          abbreviated_typ(
            t(Sig(Open([sig_item(SigType(tvar("T"), Some(ty)))]))),
          );
        };
      },
    );
  })
  @ [
    test_case(
      "a distant reference may change the first visible binder",
      `Quick,
      () => {
        let member = (x, ty) => sig_item(SigType(tvar(x), Some(ty)));
        let middle =
          List.init(100, ~f=i => member("A" ++ string_of_int(i), int_()));
        let ty =
          t(
            Sig(
              Closed(
                ClosedSig.of_items(
                  [member("T", int_()), ...middle]
                  @ [member("U", var("T"))],
                ),
              ),
            ),
          );
        let full = show_typ(ty);
        List.iter(
          [12, 24, 48, 96],
          ~f=budget => {
            let shown =
              show_typ(
                fst(Test_Abbreviate.abbreviate_typ(~available=budget, ty)),
              );
            check(
              bool,
              "a cut of the full spelling",
              true,
              Test_AbbreviateCuts.is_a_cut_of(~shown, full),
            );
          },
        );
      },
    ),
    test_case(
      "a cut still names an outer type apart",
      `Quick,
      () => {
        let member = (x, ty) => sig_item(SigType(tvar(x), Some(ty)));
        /* In a closed signature only a TypeMember can name a sibling. */
        let inner =
          t(
            Sig(
              Closed(
                ClosedSig.of_items([
                  member("T", int_()),
                  member("U", var("T")),
                ]),
              ),
            ),
          );
        abbreviated_typ(t(Sig(Open([member("T", inner)]))));
      },
    ),
    test_case(
      "a list type applied to unit needs a space",
      `Quick,
      () => {
        let unit = () => tuple([]);
        let ty = t(TypParamAp(t(List(unit())), unit()));
        check(string, "full", "[()] (())", show_typ(ty));
        abbreviated_typ(ty);
      },
    ),
    test_case(
      "an ample budget keeps a signature ending in any term whole", `Quick, () =>
      List.iter(
        endings(),
        ~f=((n, thing)) => {
          let ty = t(Sig(Open([sig_item(MultiHole([thing]))])));
          let (kept, _) = Test_Abbreviate.abbreviate_typ(~available=200, ty);
          check(string, n, show_typ(ty), show_typ(kept));
        },
      )
    ),
  ];

let qcheck_room_enough =
  QuickAndSlow.law(
    ~quick=80,
    ~count=1000,
    "With room enough, a type is kept as it is",
    QCheck_Util.arb_typ(~minimal_idents=true, 12),
    ty =>
    String.equal(
      show_typ(ty),
      show_typ(fst(Test_Abbreviate.abbreviate_typ(~available=10_000, ty))),
    )
  );

/* Programs using the parameterized and type-function forms. */
let programs = [
  "type T(a, b) = (a, b) in let x : T(Int, Bool) = ? in x",
  "type F = abs a -> a in let x : F(Int) = 1 in x",
  "type G = abs (a, b) -> (a -> b) in let f : G(Int, Bool) = ? in f",
  "type P(a) = + N + C((a, P(a))) in (C((1, N)) : P(Int))",
  "(typfun a, b -> fun (x : a, y : b) -> (x, y))@<Int, Bool>",
  "let f : poly (a) -> a -> a = typfun (a) -> fun x : a -> x in f@<Int>",
  "let x : { module M : { type T = Int }; module n } = ? in x",
];

let menhir_tests = [
  test_case("type forms survive conversion to the Menhir AST", `Quick, () =>
    List.iter(
      programs,
      ~f=source => {
        open MenhirParser;
        let ast = Haz3lcore.FastParse.parse_program(source);
        let again =
          Conversion.Exp.of_core(Conversion.Exp.of_menhir_ast(ast));
        check(string, source, AST.show_exp(ast), AST.show_exp(again));
      },
    )
  ),
  test_case(
    "shrinking a type drops what cannot stand alone",
    `Quick,
    () => {
      open MenhirParser.AST;
      let shrunk = ty => List.length(standalone_typs(ty));
      check(int, "group", 2, shrunk(TypTuple([IntType, BoolType])));
      check(int, "deferred slot", 0, shrunk(ExplicitNonlabelType));
      check(int, "item", 1, shrunk(TupLabelType(LabelType("x"), IntType)));
      check(
        int,
        "application",
        1,
        shrunk(TypParamAp(TypVar("F"), IntType)),
      );
    },
  ),
];

/* Ill-kinded and ill-bound programs, each with its message. */
let kind_errors = [
  ("let x : Int(Int) = ? in x", "Only type functions take type arguments"),
  (
    "type T(a, b) = (a, b) in let x : T(Int) = ? in x",
    "expects 2 type arguments, got 1",
  ),
  ("type T(a) = [a] in let x : T = ? in x", "Expected a type, but found"),
  ("(typfun a, b -> 1)@<Int>", "takes 2 type arguments, got 1"),
  ("type T(a, a) = a in 1", "Duplicate type variable a"),
  (
    "let x : poly F(a) -> Int = ? in x",
    "only allowed as the name in a type alias",
  ),
  (
    "type U(a) = a in type T(f) = f in let x : T(U) = ? in x",
    "found a type function of kind Type -> Type",
  ),
];

let message_tests = [
  test_case("kind errors are explained", `Quick, () =>
    List.iter(kind_errors, ~f=((source, message)) =>
      Test_ErrorPrint.check_has(source, message)
    )
  ),
  test_case(
    "type messages round-trip through sexp",
    `Quick,
    () => {
      let kind = TypKind.of_param_count(2);
      let messages: list(Message.t) = [
        TypOk(Kind(kind)),
        TypOk(TypeFunction(var("F"), kind)),
        TPatOk(
          TypeAlias({
            name: "T",
            kind,
          }),
        ),
        TPatOk(
          TypeParameter({
            name: "a",
            kind: TypKind.Type,
          }),
        ),
      ];
      List.iter(messages, ~f=m =>
        check(
          string,
          Message.show(m),
          Message.show(m),
          Message.show(Message.t_of_sexp(Message.sexp_of_t(m))),
        )
      );
    },
  ),
  test_case(
    "kind marks round-trip through sexp",
    `Quick,
    () => {
      let marks: list(Mark.t) = [
        TPatParamNotAtAliasHead("F"),
        TypKindMismatch({
          expected: TypKind.Type,
          actual: TypKind.of_param_count(1),
        }),
        TypParamApplyNonArrowKind(TypKind.Type),
        TypParamApplyArityMismatch({
          callee: var("F"),
          callee_kind: TypKind.of_param_count(2),
          expected: 2,
          actual: 1,
        }),
        TypFunApplyArityMismatch({
          expected: 2,
          actual: 1,
        }),
      ];
      List.iter(marks, ~f=m => {
        check(
          string,
          Mark.show(m),
          Mark.show(m),
          Mark.show(Mark.t_of_sexp(Mark.sexp_of_t(m))),
        )
      });
    },
  ),
];

let elaboration_tests = [
  test_case(
    "simultaneous type substitution captures nothing",
    `Quick,
    () => {
      let binders = [tvar("a"), tvar("b"), tp(EmptyHole)];
      /* `(x : (a, b, c))` under a `typfun` binding the first name a renaming
         of the binder `a` would try. */
      let first_candidate =
        TyVar.fresh(~taken=x => TyVar.equal(x, name("a")), name("a"));
      let body = (a, b) =>
        exp(
          TypFun(
            tp(Var(first_candidate)),
            exp(Asc(exp(Var("x")), tuple([a, b, var("c")]))),
            None,
          ),
        );
      let swapped =
        DHExp.ty_subst_many(
          ~into_closures=false,
          [var("b"), var("a"), int_()],
          binders,
          body(var("a"), var("b")),
        );
      check(
        bool,
        "swapped",
        true,
        /* Up to the name of the `typfun`'s binder, which may be renamed. */
        Equality.semantic.exp(body(var("b"), var("a")), swapped),
      );
      let closed =
        DHExp.ty_subst_many(
          ~into_closures=false,
          [int_(), bool_(), int_()],
          binders,
          body(var("a"), var("b")),
        );
      check(
        bool,
        "closed",
        true,
        Exp.fast_equal(body(int_(), bool_()), closed),
      );
      /* A name free only in a constructor's stored type is also avoided. */
      let annotated = (a, b) =>
        exp(
          ListLit((
            [
              exp(Constructor("C", Some(Some(t(Var(first_candidate)))))),
              exp(Asc(exp(Var("x")), tuple([a, b]))),
            ],
            Typ.unsettled,
          )),
        );
      let swapped =
        DHExp.ty_subst_many(
          ~into_closures=false,
          [var("b"), var("a")],
          [tvar("a"), tvar("b")],
          annotated(var("a"), var("b")),
        );
      check(
        bool,
        "constructor type",
        true,
        Exp.fast_equal(annotated(var("b"), var("a")), swapped),
      );
      /* Of two binders in one `typfun`, only the capturing one is renamed. */
      let renamed =
        DHExp.ty_subst(
          ~into_closures=false,
          var("d"),
          tvar("a"),
          exp(
            TypFun(
              tp(Tuple([tvar("d"), tvar("e")])),
              exp(Asc(exp(Var("x")), tuple([var("a"), var("e")]))),
              None,
            ),
          ),
        );
      switch (DHExp.term_of(renamed)) {
      | TypFun(binders, _, _) =>
        switch (TPat.tyvars_of(binders)) {
        | [d, e] =>
          check(bool, "capturing binder", false, TyVar.equal(d, name("d")));
          check(
            bool,
            "unaffected binder keeps its name",
            true,
            TyVar.equal(e, name("e")),
          );
        /* Any other binder count means the substitution changed the pattern. */
        | _ => fail("expected two binders")
        }
      /* Substitution must keep a `TypFun`; any other result is a failure. */
      | _ => fail("expected a typfun")
      };
      /* When both binders capture, each gets its own fresh name. */
      let renamed =
        DHExp.ty_subst(
          ~into_closures=false,
          tuple([var("d"), var("e")]),
          tvar("a"),
          exp(
            TypFun(
              tp(Tuple([tvar("d"), tvar("e")])),
              exp(
                Asc(
                  exp(Var("x")),
                  tuple([var("a"), var("d"), var("e")]),
                ),
              ),
              None,
            ),
          ),
        );
      switch (DHExp.term_of(renamed)) {
      | TypFun(binders, body, _) =>
        switch (TPat.tyvars_of(binders)) {
        | [d, e] =>
          let free = [name("d"), name("e")];
          let is_free = List.mem(free, ~equal=TyVar.equal);
          check(bool, "first binder avoids free names", false, is_free(d));
          check(bool, "second binder avoids free names", false, is_free(e));
          check(bool, "binders stay distinct", false, TyVar.equal(d, e));
          /* Bound uses follow their binders; the argument stays free. */
          check(
            bool,
            "body",
            true,
            Exp.fast_equal(
              exp(
                Asc(
                  exp(Var("x")),
                  tuple([
                    tuple([var("d"), var("e")]),
                    t(Var(d)),
                    t(Var(e)),
                  ]),
                ),
              ),
              body,
            ),
          );
        /* Any other binder count means the substitution changed the pattern. */
        | _ => fail("expected two binders")
        }
      /* Substitution must keep a `TypFun`; any other result is a failure. */
      | _ => fail("expected a typfun")
      };
    },
  ),
  test_case(
    "type arguments are matched to binders",
    `Quick,
    () => {
      let one = tvar("a");
      let two = tp(Tuple([tvar("a"), tvar("b")]));
      let args = (binder, tau) => snd(DHExp.type_args(binder, tau));
      let check_args = (what, expected, got) => {
        check(int, what, List.length(expected), List.length(got));
        List.iter2_exn(expected, got, ~f=(e, g) => same(what, e, g));
      };
      check_args("one", [int_()], args(one, int_()));
      check_args("group for one", [unknown()], args(one, pair()));
      check_args("group for two", [int_(), bool_()], args(two, pair()));
      check_args("one for two", [unknown(), unknown()], args(two, int_()));
    },
  ),
  test_case("keywords of the type sort", `Quick, () =>
    List.iter(
      Haz3lcore.Sort.[Any, Pat, TPat, Rul, Exp, Mod, Sig, MPat], ~f=sort =>
      check(
        bool,
        "abs is a name outside types",
        false,
        Haz3lcore.Token.is_keyword_for_sort(sort, "abs"),
      )
    )
  ),
];

/* Signatures declaring a type under each shape of pattern, the second
   member mentioning a renamed variable, so printing has to tell names
   apart. */
let member_patterns = (): list(TPat.t) => [
  tvar("A"),
  tp(Parens(tvar("B"))),
  tp(Parens(tp(Param(tvar("C"), [tvar("c")])))),
  tp(Tuple([tvar("d"), tvar("e")])),
  tp(Invalid("x")),
  tp(EmptyHole),
  tp(MultiHole([])),
  tp(Param(tp(EmptyHole), [tvar("g")])),
];

/* Sources for expressions of each shape a projection or an abbreviated
   module item can hold. */
/* Quick covers folding, ascription, projection, a tuple and an operator.
   The full sweep puts every shape under both parents at every width. */
let quick_shapes = ["fun x -> x", "(1 : Int)", "x.a", "(1, 2)", "[1] @ [2]"];

let shapes =
  quick_shapes
  @ [
    "?",
    "undefined",
    "typfun a -> 1",
    "fix f -> f",
    "let x = 1 in x",
    "if true then 1 else 2",
    "1; 2",
    "1 :: []",
    "-1",
    "1 + 2",
    "case 1 | _ => 2 end",
    "test true end",
    "type T = Int in 1",
    "f@<Int>",
    "f(_, 1)",
    "f(a)",
    "x |> f",
    "()",
    "[1, 2]",
    "true",
    "1.5",
    "\"text\"",
    "Abc",
    "_",
  ];

let show_any = (any: Any.t): string =>
  Haz3lcore.(
    ExpToSegment.any_to_segment(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~settings=Test_Abbreviate.abbrev_settings,
      any,
    )
    |> Test_Abbreviate.seg_to_str
  );

/* Every budget yields the term with marks for parts, no wider than it, and an
   ample one the whole term, except that a function the printer folds is shown as
   `<function>`. */
let sweep_exp = (~every, e: Exp.t) => {
  let full = show_any(Exp(e));
  /* `<function>` is invalid text, so a space sets it off from a `.`. */
  let whole =
    List.fold(
      [
        ("^^fold((fun x -> x)).", "<function> ."),
        ("^^fold(fun x -> x)", "<function>"),
      ],
      ~init=full,
      ~f=(shown, (folded, abbreviated)) =>
      String.substr_replace_all(shown, ~pattern=folded, ~with_=abbreviated)
    );
  for (i in 0 to (String.length(full) + 3) / every) {
    let budget = i * every;
    let (kept, _) = Test_Abbreviate.abbreviate_exp(~available=budget, e);
    let shown = show_any(Exp(kept));
    check(
      bool,
      Printf.sprintf("%s within %d columns: %s", whole, budget, shown),
      true,
      Test_Abbreviate.display_width(shown) <= max(1, budget)
      && Test_AbbreviateCuts.is_a_cut_of(~shown, whole),
    );
  };
  let (kept, _) = Test_Abbreviate.abbreviate_exp(~available=200, e);
  check(string, "ample budget", whole, show_any(Exp(kept)));
};

let coverage_tests =
  [
    test_case(
      "signature members under each pattern are resolved and named", `Quick, () =>
      List.iter(
        member_patterns(),
        ~f=p => {
          let renamed =
            TyVar.fresh(~taken=x => TyVar.equal(x, name("a")), name("a"));
          let ty =
            t(
              Sig(
                Open([
                  sig_item(
                    SigType(p, Some(arrow(t(Var(renamed)), var("a")))),
                  ),
                  sig_item(SigLet(IdTagged.fresh(Var("v"): Pat.term))),
                  sig_item(EmptyHole),
                ]),
              ),
            );
          let outer = t(Poly(tvar("a"), ty));
          same("resolve", outer, Typ.resolve_vars(ctx(), outer));
          check(
            bool,
            "printed",
            true,
            !String.is_empty(Typ.pretty_print(outer)),
          );
          ignore(Typ.written_apart(outer): Typ.t);
          ignore(
            Typ.written_apart(t(TypAbs(p, t(Var(renamed))))): Typ.t,
          );
          ignore(Typ.show_vars_in(~ctx=ctx(), [outer], outer));
          ignore(TypeDecl.close(ctx(), ty): Typ.t);
        },
      )
    ),
    test_case(
      "every form applies, and is applied, without expanding",
      `Quick,
      () => {
        let family = () =>
          t(Rec(tvar("R"), t(TypAbs(tvar("a"), t(List(var("a")))))));
        each((n, ty) => {
          let (aliased, alias) = through_alias(ty);
          /* `_` defers only where it is written as the argument, so an alias
             of it does not. Nor is an alias of a group several arguments. */
          let as_argument =
            !TypDeferral.has_deferral(ty)
            && Option.is_none(TypDeferral.group(ty));
          List.iter(
            [
              (ty => t(TypParamAp(family(), ty)), as_argument, true),
              /* What is no type function is unknown at any argument. */
              (
                ty => t(TypParamAp(ty, int_())),
                true,
                List.mem(["abs", "deferred"], n, ~equal=String.equal),
              ),
              (ty => t(TypParamAp(var("F"), ty)), as_argument, true),
            ],
            ~f=((applying, same_through_alias, depends_on_it)) => {
              let app = applying(ty);
              check_equal_up_to_aliases(
                n,
                same_through_alias,
                aliased,
                app,
                applying(alias),
              );
              check_equal_up_to_aliases(
                n ++ " or another",
                !depends_on_it,
                aliased,
                applying(other()),
                applying(alias),
              );
              ignore(Typ.has_fun_up_to_aliases(ctx(), app): bool);
              ignore(Typ.head(ctx(), app): Typ.t);
              ignore(Kinding.kind_of_typ(ctx(), app): TypKind.t);
              ignore(Kinding.erase_kind_errors(ctx(), app): Typ.t);
              ignore(Typ.meet(ctx(), app, t(TypParamAp(var("F"), ty))));
            },
          );
        });
      },
    ),
    test_case(
      "binders named after types in scope are kept apart",
      `Quick,
      () => {
        let ctx = ctx_in(aliases);
        let poly = (x, body) => t(Poly(tvar(x), body));
        let identity = x => poly(x, arrow(var(x), var(x)));
        List.iter(
          [
            ("Flag", "Flag"),
            ("Flag", "b"),
            ("b", "Flag"),
            ("Flag", "Again"),
          ],
          ~f=((x, y)) =>
          check(
            bool,
            x ++ " " ++ y,
            true,
            Option.is_some(Typ.meet(ctx, identity(x), identity(y))),
          )
        );
        check(
          bool,
          "an alias and its definition in an application",
          true,
          Typ.equal_up_to_aliases(
            ctx,
            t(TypParamAp(var("Option"), var("Flag"))),
            t(TypParamAp(var("Option"), ap("Option", [bool_()]))),
          ),
        );
      },
    ),
    test_case("patterns cover a scrutinee of any annotated type", `Quick, () =>
      List.iter(
        [
          "abs a -> a",
          "Int(Int)",
          "(Int, Bool)",
          "? (Int)",
          "rec r -> r",
          "poly a -> a",
        ],
        ~f=ty => {
          let errors =
            Test_ErrorPrint.errors_of(
              "fun (x : " ++ ty ++ ") -> case x | 1 => 1 | _ => 2 end",
            );
          check(
            bool,
            ty,
            false,
            List.exists(
              errors,
              ~f=Test_ErrorPrint.contains("Match is not exhaustive"),
            ),
          );
        },
      )
    ),
    test_case("a type projection abbreviates", `Quick, () =>
      abbreviated_typ(
        t(ProdProjection(var("t"), label_of(Label("abc")))),
      )
    ),
  ]
  @ at_budgets("projections and module items abbreviate", (~every) => {
      let sweep_exp = sweep_exp(~every);
      List.iter(
        every == 1 ? shapes : quick_shapes,
        ~f=source => {
          let e = AtOnce.exp(source);
          sweep_exp(exp(Dot(e, label_of(Label("abc")))));
          sweep_exp(
            exp(Module([mod_item(ModExp(e)), mod_item(EmptyHole)])),
          );
        },
      );
    })
  @ at_budgets("signatures of each item abbreviate at every budget", (~every) =>
      List.iter(
        endings()
        @ [
          ("sig hole", Sig(sig_item(EmptyHole)): Any.t),
          ("sig invalid", Sig(sig_item(Invalid("abc")))),
        ],
        ~f=((n, thing)) => {
          let item =
            switch (thing) {
            | Sig(item) => item
            | Pat(p) => sig_item(SigLet(p))
            | TPat(p) => sig_item(SigType(p, Some(int_())))
            | Typ(ty) => sig_item(SigType(tvar("T"), Some(ty)))
            | Exp(_)
            | Mod(_)
            | Hyp(_)
            | MPat(_)
            | Rul(_)
            | Drv(_)
            | Label(_)
            | Any(_) => sig_item(MultiHole([thing]))
            };
          let ty =
            t(Sig(Open([item, sig_item(SigLet(pat(Var("z"))))])));
          for (i in 0 to 60 / every) {
            let budget = i * every;
            let (kept, _) =
              Test_Abbreviate.abbreviate_typ(~available=budget, ty);
            let shown = show_any(Typ(kept));
            check(bool, n, true, !String.is_empty(shown));
            check(
              bool,
              Printf.sprintf("%s within %d columns: %s", n, budget, shown),
              true,
              Test_Abbreviate.display_width(shown) <= max(1, budget),
            );
          };
        },
      )
    );

let tests = [
  (
    "TypForms",
    classification_tests
    @ law_tests
    @ constructor_tests
    @ shape_tests
    @ abbreviate_tests
    @ qcheck_room_enough
    @ menhir_tests
    @ message_tests
    @ elaboration_tests
    @ coverage_tests,
  ),
];
