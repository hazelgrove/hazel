open Alcotest;
open Language;

/* Types up to the names of their own binders, whether each refers to them
   by number, as statics holds it, or by name, as it is written. */
let typ =
  testable(Fmt.using(Typ.show, Fmt.string), (a, b) =>
    Typ.fast_equal(Typ.named(a), Typ.named(b))
  );

/* [Typ.free_vars] by written name, for types with no renamed variable. */
let free_vars = (~binder=?, ty) =>
  List.map(~f=TyVar.written, Typ.free_vars(~binder?, ty));

let meet_tests = (
  "Typ.meet",
  IdTagged.FreshGrammar.Typ.[
    test_case(
      "Typ meet on polymorphic types",
      `Quick,
      () => {
        let id = x =>
          Typ.resolve_vars(
            Ctx.empty,
            Poly(
              Var(TyVar.of_written(x)) |> TPat.temp,
              Var(TyVar.of_written(x)) |> Typ.temp,
            )
            |> Typ.temp,
          );
        let t = Typ.meet(Builtins.ctx_init(Some(Int)), id("a"), id("b"));
        check(
          option(typ),
          "Type all alpha equivalent",
          Some(
            Poly(
              Var(TyVar.of_written("a")) |> TPat.temp,
              Var(TyVar.of_written("a")) |> Typ.temp,
            )
            |> Typ.temp,
          ),
          t,
        );
      },
    ),
    /* The empty label (written ``) is a label like any other, not a
       wildcard */
    test_case(
      "An empty label meets only itself",
      `Quick,
      () => {
        let labeled_int = l => prod([tup_label(label(l), int())]);
        check(
          option(typ),
          "`` and a",
          None,
          Typ.meet(
            Builtins.ctx_init(None),
            labeled_int(""),
            labeled_int("a"),
          ),
        );
        check(
          Alcotest.bool,
          "`` and ``",
          true,
          Option.is_some(
            Typ.meet(
              Builtins.ctx_init(None),
              labeled_int(""),
              labeled_int(""),
            ),
          ),
        );
      },
    ),
    test_case(
      "Typ meet on product projection with fully known types",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(None),
            int(),
            prod_projection(
              prod([
                tup_label(label("a"), int()),
                tup_label(label("b"), bool()),
              ]),
              label("a"),
            ),
          );
        check(option(typ), "Meet product projections", Some(int()), t);
      },
    ),
    test_case(
      "Typ meet on product projection with unknown types",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(None),
            int(),
            prod_projection(unknown(Internal), label("a")),
          );
        check(
          option(typ),
          "Meet product projections with unknown",
          Some(int()),
          t,
        );
      },
    ),
    test_case(
      "Typ meet on product projection with unknown label",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(None),
            int(),
            prod_projection(
              prod([
                tup_label(label("a"), int()),
                tup_label(label("b"), bool()),
              ]),
              unknown(Internal),
            ),
          );
        check(
          option(typ),
          "Meet product projections with unknown label",
          Some(int()),
          t,
        );
      },
    ),
    test_case(
      "Typ meet on product extension with fully known extension types",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(None),
            prod_extension(
              prod([
                tup_label(label("a"), int()),
                bool(),
                tup_label(label("b"), float()),
              ]),
              prod([
                tup_label(label("c"), string()),
                tup_label(label("b"), bool()),
                nat(),
              ]),
            ),
            prod([
              tup_label(unknown(Internal), int()),
              unknown(Internal),
              tup_label(label("b"), unknown(Internal)),
              unknown(Internal),
              nat(),
            ]),
          );
        check(
          option(typ),
          "Meet product extensions",
          Some(
            prod([
              tup_label(label("a"), int()),
              bool(),
              tup_label(label("b"), bool()),
              tup_label(label("c"), string()),
              nat(),
            ]),
          ),
          t,
        );
      },
    ),
    test_case(
      "Typ meet on two product extensions with known extension types",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(None),
            prod_extension(
              prod([
                tup_label(label("a"), int()),
                tup_label(label("b"), bool()),
              ]),
              prod([string(), tup_label(label("b"), float())]),
            ),
            prod_extension(
              prod([tup_label(label("a"), int())]),
              prod([tup_label(label("b"), float()), string()]),
            ),
          );
        check(
          option(typ),
          "Meet product extensions",
          Some(
            prod([
              tup_label(label("a"), int()),
              tup_label(label("b"), float()),
              string(),
            ]),
          ),
          t,
        );
      },
    ),
    /* An unbound type name is made unknown with its name as the token, which
       says what it was written as; meeting it with an unknown statics made
       keeps it. */
    test_case(
      "Typ meet keeps the token of a written unknown",
      `Quick,
      () => {
        let written = Typ.temp(Unknown(Hole(Invalid("T"))): Typ.term);
        List.iter(
          [(Unknown(SynSwitch): Typ.term), Unknown(Internal)],
          ~f=other => {
            let other = Typ.temp(other);
            List.iter(
              [
                Typ.meet(Ctx.empty, written, other),
                Typ.meet(Ctx.empty, other, written),
              ],
              ~f=met =>
              check(
                Alcotest.bool,
                "Unknown(Hole(Invalid(\"T\")))",
                true,
                switch (Option.map(~f=Typ.term_of, met)) {
                | Some(Unknown(Hole(Invalid("T")))) => true
                | _ => false
                },
              )
            );
          },
        );
      },
    ),
  ],
);

let fast_equal_tests = (
  "Typ.fast_equal",
  [
    test_case(
      "Equality alpha equivalent",
      `Quick,
      () => {
        check(
          bool,
          "Poly alpha equivalent",
          true,
          Typ.fast_equal(
            Poly(
              Var(TyVar.of_written("a")) |> TPat.temp,
              Var(TyVar.of_written("a")) |> Typ.temp,
            )
            |> Typ.temp,
            Poly(
              Var(TyVar.of_written("b")) |> TPat.temp,
              Var(TyVar.of_written("b")) |> Typ.temp,
            )
            |> Typ.temp,
          ),
        );
        check(
          bool,
          "Poly non alpha equivalent",
          false,
          Equality.syntactic.typ(
            Poly(
              Var(TyVar.of_written("a")) |> TPat.temp,
              Var(TyVar.of_written("a")) |> Typ.temp,
            )
            |> Typ.temp,
            Poly(
              Var(TyVar.of_written("b")) |> TPat.temp,
              Var(TyVar.of_written("b")) |> Typ.temp,
            )
            |> Typ.temp,
          ),
        );
      },
    ),
  ],
);
/* `type A = B in type B = A` bound raw: B captures A's forward reference
   and the aliases cycle. Statics never binds so (Typ.unshadow renames the
   second binder), but a cycle must still not hang normalization. */
let alias_cycle_tests = {
  /* Which name the cap stops on depends on its parity, so either is
     stuck. */
  let check_stuck = (msg, ty) =>
    switch (Typ.term_of(ty)) {
    | Var(x)
        when List.mem(["A", "B"], TyVar.written(x), ~equal=String.equal) =>
      ()
    | _ => failf("%s: expected A or B unexpanded, got %s", msg, Typ.show(ty))
    };
  (
    "Typ alias cycles",
    [
      test_case(
        "a raw alias cycle normalizes to a stuck alias rather than throwing",
        `Quick,
        () => {
          let ctx =
            Ctx.extend_alias(
              Ctx.empty,
              TyVar.of_written("A"),
              Id.mk(),
              Var(TyVar.of_written("B")) |> Typ.temp,
            )
            |> Ctx.extend_alias(
                 _,
                 TyVar.of_written("B"),
                 Id.mk(),
                 Var(TyVar.of_written("A")) |> Typ.temp,
               );
          let var_a = Var(TyVar.of_written("A")) |> Typ.temp;
          check_stuck("normalize", Typ.normalize(ctx, var_a));
          /* Out of fuel, the weak head is unknown: a stuck alias would be
             re-expanded by every caller, exponentially for a chain of them. */
          check(
            bool,
            "weak_head_normalize",
            true,
            switch (Typ.term_of(Typ.weak_head_normalize(ctx, var_a))) {
            | Unknown(Internal) => true
            | _ => false
            },
          );
        },
      ),
    ],
  );
};

/* Typ.normalize of a type whose binder is named as something in ctx. */
let normalize_binder_tests = {
  module F = TyVar_Util.Resolved;
  /* As statics binds an alias: named by its site, its definition read
     where the earlier aliases are in scope. */
  let alias = (ctx, name, id, ty) =>
    Ctx.extend_alias(
      ctx,
      TyVar.at(name, Binder(id)),
      id,
      Typ.resolve_vars(ctx, ty),
    );
  let read = Typ.resolve_vars;
  (
    "Typ.normalize under binders",
    [
      test_case(
        "an alias of a binder's name is still its definition under the binder",
        `Quick,
        () => {
          let ctx =
            alias(Ctx.empty, "b", Id.mk(), F.Typ.int())
            |> alias(_, "is_b", Id.mk(), F.Typ.var("b"));
          let over = (wrap, body) =>
            wrap(F.TPat.var("b"), F.Typ.arrow(F.Typ.var("b"), body));
          List.iter([F.Typ.poly, F.Typ.rec_], ~f=wrap =>
            check(
              typ,
              "is_b is Int",
              over(wrap, F.Typ.int()),
              Typ.normalize(ctx, read(ctx, over(wrap, F.Typ.var("is_b")))),
            )
          );
        },
      ),
      test_case(
        "the binder of the recursive type an alias is bound as keeps its name",
        `Quick,
        () => {
          let tpat = F.TPat.var("L");
          let list =
            F.Typ.rec_(tpat, F.Typ.prod([F.Typ.int(), F.Typ.var("L")]));
          check(
            testable(
              Fmt.using(Typ.show, Fmt.string),
              Equality.syntactic.typ,
            ),
            "L",
            list,
            {
              let ctx = alias(Ctx.empty, "L", TPat.rep_id(tpat), list);
              Typ.normalize(ctx, read(ctx, F.Typ.var("L")));
            },
          );
        },
      ),
      test_case(
        "the binder of a recursive alias whose body names another alias keeps its name",
        `Quick,
        () => {
          let tpat = F.TPat.var("L");
          let list = elem =>
            F.Typ.rec_(tpat, F.Typ.prod([elem, F.Typ.var("L")]));
          let ctx =
            alias(Ctx.empty, "Elem", Id.mk(), F.Typ.int())
            |> alias(_, "L", TPat.rep_id(tpat), list(F.Typ.var("Elem")));
          check(
            testable(
              Fmt.using(Typ.show, Fmt.string),
              Equality.syntactic.typ,
            ),
            "L",
            list(F.Typ.int()),
            Typ.normalize(ctx, read(ctx, F.Typ.var("L"))),
          );
        },
      ),
      test_case(
        "another body under a recursive alias's binder does not capture the alias",
        `Quick,
        () => {
          let tpat = F.TPat.var("L");
          let list =
            F.Typ.rec_(tpat, F.Typ.prod([F.Typ.int(), F.Typ.var("L")]));
          let ctx =
            alias(Ctx.empty, "L", TPat.rep_id(tpat), list)
            |> alias(_, "is_L", Id.mk(), F.Typ.var("L"));
          /* The alias's own binder over a body that reaches the alias: the
             alias there is the list, so the type is not recursive. */
          let other =
            read(
              ctx,
              F.Typ.rec_(
                tpat,
                F.Typ.prod([F.Typ.var("is_L"), F.Typ.bool()]),
              ),
            );
          check(
            bool,
            "normalize reads is_L as the list",
            true,
            Option.is_some(
              Typ.meet(
                Ctx.empty,
                Typ.normalize(ctx, other),
                F.Typ.prod([list, F.Typ.bool()]),
              ),
            ),
          );
          /* A type recursive through that position is another type. */
          let knot =
            F.Typ.rec_(
              F.TPat.var("L"),
              F.Typ.prod([F.Typ.var("L"), F.Typ.bool()]),
            );
          check(
            bool,
            "meet reads is_L as the list",
            true,
            Option.is_none(Typ.meet(ctx, other, knot)),
          );
          check(
            bool,
            "meet reads is_L as the list, the other way",
            true,
            Option.is_none(Typ.meet(ctx, knot, other)),
          );
        },
      ),
    ],
  );
};

/* Typ.fun_in and Typ.equal_up_to_aliases, which expand
   alias heads where they reach them, under binders that may be named as
   an alias in ctx. */
let up_to_aliases_tests = {
  module F = TyVar_Util.Resolved;
  let alias = (ctx, name, ty) =>
    Ctx.extend_alias(ctx, TyVar.of_written(name), Id.mk(), ty);
  let int_to_int = F.Typ.arrow(F.Typ.int(), F.Typ.int());
  /* F is a function type; G is F under another name. */
  let ctx =
    alias(Ctx.empty, "F", int_to_int)
    |> alias(_, "G", F.Typ.var("F"))
    |> alias(_, "I", F.Typ.int());
  let has_fun = (name, ty, expected) =>
    test_case(name, `Quick, () =>
      check(bool, name, expected, Option.is_some(Typ.fun_in(ctx, ty)))
    );
  let equal = (name, a, b, expected) =>
    test_case(
      name,
      `Quick,
      () => {
        check(bool, name, expected, Typ.equal_up_to_aliases(ctx, a, b));
        check(
          bool,
          name ++ " (swapped)",
          expected,
          Typ.equal_up_to_aliases(ctx, b, a),
        );
      },
    );
  (
    "Typ.up_to_aliases",
    [
      has_fun("has_fun: a function type", int_to_int, true),
      has_fun("has_fun: an alias of a function type", F.Typ.var("G"), true),
      has_fun("has_fun: an alias of Int", F.Typ.var("I"), false),
      has_fun(
        "has_fun: a function type inside a list and a tuple",
        F.Typ.list(F.Typ.prod([F.Typ.int(), F.Typ.var("F")])),
        true,
      ),
      has_fun(
        "has_fun: an unbound name is not a function",
        F.Typ.var("Nope"),
        false,
      ),
      has_fun(
        "has_fun: a recursive type's binder named as an alias is not the alias",
        F.Typ.rec_(
          F.TPat.var("F"),
          F.Typ.prod([F.Typ.int(), F.Typ.var("F")]),
        ),
        false,
      ),
      has_fun(
        "has_fun: an alias under a binder of its name still means the alias",
        F.Typ.rec_(
          F.TPat.var("F"),
          F.Typ.prod([F.Typ.var("F"), F.Typ.var("G")]),
        ),
        true,
      ),
      equal(
        "equal: an alias and its definition",
        F.Typ.var("I"),
        F.Typ.int(),
        true,
      ),
      equal(
        "equal: an alias of an alias and the definition",
        F.Typ.var("G"),
        int_to_int,
        true,
      ),
      equal(
        "equal: different aliases",
        F.Typ.var("I"),
        F.Typ.var("F"),
        false,
      ),
      equal(
        "equal: aliases inside a structure",
        F.Typ.list(F.Typ.var("G")),
        F.Typ.list(F.Typ.arrow(F.Typ.var("I"), F.Typ.int())),
        true,
      ),
      equal(
        "equal: a binder named as an alias is not the alias",
        F.Typ.poly(F.TPat.var("I"), F.Typ.var("I")),
        F.Typ.poly(F.TPat.var("I"), F.Typ.int()),
        false,
      ),
      equal(
        "equal: an alias under a binder of its name still means the alias",
        F.Typ.poly(
          F.TPat.var("F"),
          F.Typ.arrow(F.Typ.var("F"), F.Typ.var("G")),
        ),
        F.Typ.poly(
          F.TPat.var("F"),
          F.Typ.arrow(F.Typ.var("F"), int_to_int),
        ),
        true,
      ),
      equal(
        "equal: the same under a recursive binder named as an alias",
        F.Typ.rec_(
          F.TPat.var("F"),
          F.Typ.prod([F.Typ.var("F"), F.Typ.var("G")]),
        ),
        F.Typ.rec_(
          F.TPat.var("F"),
          F.Typ.prod([F.Typ.var("F"), int_to_int]),
        ),
        true,
      ),
    ],
  );
};

let testable_id = testable(Fmt.using(Id.show, Fmt.string), Id.equal);

let unshadow_tests = {
  let written = TyVar.of_written;
  let abstract = (~id=Id.mk(), name): Ctx.tvar_entry => {
    name,
    id,
    kind: Abstract,
  };
  let in_scope = names =>
    List.fold(names, ~init=Ctx.empty, ~f=(ctx, name) =>
      Ctx.extend_tvar(ctx, abstract(name))
    );
  let renamed = TyVar_Util.renamed;
  let tyvar = testable(TyVar.pp, TyVar.equal);
  let poly = (x, body) =>
    Poly(Var(x) |> TPat.temp, body(Var(x) |> Typ.temp)) |> Typ.temp;
  let arrow = (t1, t2) => Arrow(t1, t2) |> Typ.temp;
  let var = x => Var(x) |> Typ.temp;
  let t = written("T");
  let var_at = (id, x) => IdTagged.mk_internal([id], Var(x): Typ.term);
  let poly_at = (id, x, body) =>
    Poly(IdTagged.mk_internal([id], Var(x): TPat.term), body) |> Typ.temp;
  /* A binder at [binder] renamed apart from `T`, used at [use] beside `T`:
     two of them in one type are sibling binders of one written name. */
  let sibling = (binder, use) =>
    poly_at(
      binder,
      renamed("T", 1),
      arrow(var_at(use, renamed("T", 1)), var(t)),
    );
  /* `T` bound twice, at sites whose ids start alike, then once more: each
     of the first two is shadowed. */
  let twice_shadowed =
    Ctx.extend_tvar(
      Ctx.empty,
      abstract(~id=Id.v("5b7a0000-0000-4000-8000-000000000000"), t),
    )
    |> Ctx.extend_tvar(
         _,
         abstract(
           ~id=Id.v("5b7c0000-0000-4000-8000-000000000000"),
           renamed("T", 1),
         ),
       )
    |> Ctx.extend_tvar(_, abstract(renamed("T", 2)));
  /* How [ty], shown alone, shows the type variables at [ids]: the name,
     then its tag. */
  let shown_at = (~ctx=?, ids, ty) => {
    let (_, shown) = Typ.show_vars_in(~ctx?, [ty], ty);
    List.map(ids, ~f=id =>
      Id.Map.find(shown, id)
      |> Option.map(~f=({written, tag, _}: Typ.shown_var) =>
           written ++ Option.value(tag, ~default="")
         )
    );
  };
  /* Where [ty], shown alone, links the type variables at [ids]. */
  let sites_at = (~ctx=?, ids, ty) => {
    let (_, shown) = Typ.show_vars_in(~ctx?, [ty], ty);
    List.map(ids, ~f=id =>
      Option.bind(Id.Map.find(shown, id), ~f=(var: Typ.shown_var) =>
        var.site
      )
    );
  };
  (
    "Typ.bind_tvar",
    [
      test_case(
        "a binder is named by its site",
        `Quick,
        () => {
          let tp = Var(t) |> TPat.fresh;
          let (ctx, name, bound) =
            Typ.bind_tvar(Ctx.empty, ~name=t, tp, Abstract);
          check(bool, "not the written name", false, TyVar.equal(name, t));
          check(string, "written", "T", TyVar.written(name));
          check(option(string), "as written", None, TyVar.as_written(name));
          check(
            option(tyvar),
            "the pattern names it",
            Some(name),
            TPat.tyvar_of_utpat(bound),
          );
          check(bool, "bound", true, Ctx.is_abstract(ctx, name));
          check(bool, "T is not", false, Ctx.is_abstract(ctx, t));
        },
      ),
      test_case(
        "two binders of one written name are different variables",
        `Quick,
        () => {
          let bind = ctx => {
            let (ctx, name, _) =
              Typ.bind_tvar(ctx, ~name=t, Var(t) |> TPat.fresh, Abstract);
            (ctx, name);
          };
          let (ctx, outer) = bind(Ctx.empty);
          let (ctx, inner) = bind(ctx);
          check(bool, "apart", false, TyVar.equal(outer, inner));
          check(
            bool,
            "outer still bound",
            true,
            Ctx.is_abstract(ctx, outer),
          );
          check(
            typ,
            "T is the inner one",
            var(inner),
            Typ.resolve_vars(ctx, var(t)),
          );
        },
      ),
      test_case(
        "one binder bound again is the same variable",
        `Quick,
        () => {
          let tp = Var(t) |> TPat.fresh;
          let (_, first, _) =
            Typ.bind_tvar(Ctx.empty, ~name=t, tp, Abstract);
          let (_, again, _) =
            Typ.bind_tvar(Ctx.empty, ~name=t, tp, Abstract);
          check(tyvar, "same", first, again);
        },
      ),
      test_case(
        "a binder captures nothing Typ.subst puts under it",
        `Quick,
        () => {
          let x = written("X");
          check(
            typ,
            "poly T/1 -> T -> T/1",
            poly(renamed("T", 1), bound => arrow(var(t), bound)),
            Typ.subst(
              var(t),
              Var(x) |> TPat.temp,
              Typ.resolve_vars(
                in_scope([x]),
                poly(t, bound => arrow(var(x), bound)),
              ),
            ),
          );
        },
      ),
      test_case(
        "Typ.unbound_to_unknown makes only the names ctx does not bind unknown",
        `Quick,
        () =>
        check(
          typ,
          "poly U -> U -> S -> ?",
          poly(written("U"), u =>
            arrow(
              u,
              arrow(
                var(written("S")),
                Unknown(Hole(Invalid("T"))) |> Typ.temp,
              ),
            )
          ),
          Typ.unbound_to_unknown(
            in_scope([written("S")]),
            poly(written("U"), u =>
              arrow(u, arrow(var(written("S")), var(t)))
            ),
          ),
        )
      ),
      test_case(
        "Typ.forget_tokens makes an unknown written as a token a plain unknown",
        `Quick,
        () => {
          let token = Typ.temp(Unknown(Hole(Invalid("T"))): Typ.term);
          check(
            Alcotest.bool,
            "T -> [T], with T unbound, is ? -> [?]",
            true,
            switch (
              Typ.term_of(
                Typ.forget_tokens(arrow(token, Typ.temp(List(token)))),
              )
            ) {
            | Arrow(
                {term: Unknown(Internal), _},
                {term: List({term: Unknown(Internal), _}), _},
              ) =>
              true
            | _ => false
            },
          );
        },
      ),
      test_case(
        "Typ.resolve_vars names the latest binding, and a type's own binder apart from it",
        `Quick,
        () =>
        check(
          typ,
          "T/1 -> poly T/2 -> T/2",
          arrow(var(renamed("T", 1)), poly(renamed("T", 2), t => t)),
          Typ.resolve_vars(
            in_scope([t, renamed("T", 1)]),
            arrow(var(t), poly(t, t => t)),
          ),
        )
      ),
      test_case(
        "a renamed name is shown as written",
        `Quick,
        () => {
          let (binder, use) = (Id.mk(), Id.mk());
          check(
            list(option(string)),
            "binder, use",
            [Some("T"), Some("T")],
            shown_at(
              [binder, use],
              poly_at(
                binder,
                renamed("T", 1),
                var_at(use, renamed("T", 1)),
              ),
            ),
          );
        },
      ),
      test_case(
        "a name a binder inside the type shadows is tagged, the binder is not",
        `Quick,
        () => {
          let (outer, inner, use) = (Id.mk(), Id.mk(), Id.mk());
          let ty =
            poly_at(
              outer,
              t,
              arrow(
                var(t),
                poly_at(inner, renamed("T", 1), var_at(use, t)),
              ),
            );
          check(
            list(option(string)),
            "T's binder, T/1's binder, T under it",
            [Some("T"), Some("T"), Some("T~" ++ Id.str3(outer))],
            shown_at([outer, inner, use], ty),
          );
        },
      ),
      test_case(
        "a name is tagged only where a binder shadows it",
        `Quick,
        () => {
          let outer = Id.mk();
          let ctx = Ctx.extend_tvar(Ctx.empty, abstract(~id=outer, t));
          let (beside, under) = (Id.mk(), Id.mk());
          let ty =
            Prod([
              var_at(beside, t),
              poly_at(Id.mk(), renamed("T", 1), var_at(under, t)),
            ])
            |> Typ.temp;
          check(
            list(option(string)),
            "T beside the binder, T under it",
            [Some("T"), Some("T~" ++ Id.str3(outer))],
            shown_at(~ctx, [beside, under], ty),
          );
        },
      ),
      test_case(
        "of two bindings with one written name, the one ctx means shows plain",
        `Quick,
        () => {
          let outer = Id.mk();
          let ctx =
            Ctx.extend_tvar(Ctx.empty, abstract(~id=outer, t))
            |> Ctx.extend_tvar(_, abstract(renamed("T", 1)));
          let (use_renamed, use_t) = (Id.mk(), Id.mk());
          let ty =
            Prod([var_at(use_renamed, renamed("T", 1)), var_at(use_t, t)])
            |> Typ.temp;
          check(
            list(option(string)),
            "T/1, T",
            [Some("T"), Some("T~" ++ Id.str3(outer))],
            shown_at(~ctx, [use_renamed, use_t], ty),
          );
        },
      ),
      test_case(
        "a binding its name does not mean in ctx is tagged even shown alone",
        `Quick,
        () => {
          let outer = Id.mk();
          let ctx =
            Ctx.extend_tvar(Ctx.empty, abstract(~id=outer, t))
            |> Ctx.extend_tvar(_, abstract(renamed("T", 1)));
          let use = Id.mk();
          check(
            list(option(string)),
            "T",
            [Some("T~" ++ Id.str3(outer))],
            shown_at(~ctx, [use], var_at(use, t)),
          );
        },
      ),
      test_case(
        "a type variable is linked to its binder in the type, else in ctx",
        `Quick,
        () => {
          let (outer, inner) = (Id.mk(), Id.mk());
          let ctx =
            Ctx.extend_tvar(Ctx.empty, abstract(~id=outer, t))
            |> Ctx.extend_tvar(_, abstract(~id=Id.invalid, written("B")));
          let (use_t, use_b, use_u) = (Id.mk(), Id.mk(), Id.mk());
          let ty =
            Prod([
              var_at(use_t, t),
              var_at(use_b, written("B")),
              poly_at(inner, written("U"), var_at(use_u, written("U"))),
            ])
            |> Typ.temp;
          check(
            list(option(testable_id)),
            "T, B, U, U's binder",
            [Some(outer), None, Some(inner), Some(inner)],
            sites_at(~ctx, [use_t, use_b, use_u, inner], ty),
          );
        },
      ),
      test_case(
        "two bindings of one name are linked apart",
        `Quick,
        () => {
          let (outer, inner) = (Id.mk(), Id.mk());
          let ctx =
            Ctx.extend_tvar(Ctx.empty, abstract(~id=outer, t))
            |> Ctx.extend_tvar(_, abstract(~id=inner, renamed("T", 1)));
          let (use_t, use_renamed) = (Id.mk(), Id.mk());
          let ty =
            Prod([var_at(use_t, t), var_at(use_renamed, renamed("T", 1))])
            |> Typ.temp;
          check(
            list(option(testable_id)),
            "T, T/1",
            [Some(outer), Some(inner)],
            sites_at(~ctx, [use_t, use_renamed], ty),
          );
          check(
            list(option(string)),
            "T, T/1",
            [Some("T~" ++ Id.str3(outer)), Some("T")],
            shown_at(~ctx, [use_t, use_renamed], ty),
          );
        },
      ),
      test_case(
        "sibling binders of one name each link as their own and show as written",
        `Quick,
        () => {
          let outer = Id.mk();
          let ctx = Ctx.extend_tvar(Ctx.empty, abstract(~id=outer, t));
          let (first, second) = (Id.mk(), Id.mk());
          let (use_first, use_second) = (Id.mk(), Id.mk());
          let ty =
            Prod([sibling(first, use_first), sibling(second, use_second)])
            |> Typ.temp;
          check(
            list(option(testable_id)),
            "each use, its own binder",
            [Some(first), Some(second)],
            sites_at(~ctx, [use_first, use_second], ty),
          );
          check(
            list(option(string)),
            "each use, as written",
            [Some("T"), Some("T")],
            shown_at(~ctx, [use_first, use_second], ty),
          );
        },
      ),
      test_case(
        "a path's root is linked to the module value it names",
        `Quick,
        () => {
          let m = Id.mk();
          let ctx =
            Ctx.extend(
              Ctx.empty,
              VarEntry({
                name: TyVar.of_written("m"),
                id: m,
                typ: Unknown(Internal) |> Typ.temp,
                custom_statics: None,
              }),
            );
          let root = Id.mk();
          let ty =
            ProdProjection(
              var_at(root, written("m")),
              Label("T") |> Typ.temp,
            )
            |> Typ.temp;
          check(
            list(option(testable_id)),
            "m",
            [Some(m)],
            sites_at(~ctx, [root], ty),
          );
        },
      ),
      test_case(
        "tags of one name show as much of their sites' ids as tells them apart",
        `Quick,
        () => {
          let (use_first, use_second) = (Id.mk(), Id.mk());
          check(
            list(option(string)),
            "each use, a tag of its own",
            [Some("T~5b7a"), Some("T~5b7c")],
            shown_at(
              ~ctx=twice_shadowed,
              [use_first, use_second],
              Prod([
                var_at(use_first, t),
                var_at(use_second, renamed("T", 1)),
              ])
              |> Typ.temp,
            ),
          );
        },
      ),
      test_case(
        "types shown together tag their sites apart from each other's",
        `Quick,
        () => {
          let ctx = twice_shadowed;
          let (use_first, use_second) = (Id.mk(), Id.mk());
          let (ty1, ty2) = (
            var_at(use_first, t),
            var_at(use_second, renamed("T", 1)),
          );
          let shown = (ty, use) => {
            let (_, shown) = Typ.show_vars_in(~ctx, [ty1, ty2], ty);
            Option.bind(Id.Map.find(shown, use), ~f=(var: Typ.shown_var) =>
              var.tag
            );
          };
          check(
            list(option(string)),
            "each type's use, a tag of its own",
            [Some("~5b7a"), Some("~5b7c")],
            [shown(ty1, use_first), shown(ty2, use_second)],
          );
        },
      ),
      test_case(
        "Typ.named keeps the id of a binder it names apart",
        `Quick,
        () => {
          let binder = Id.mk();
          let (a, b) = (written("A"), written("B"));
          /* poly B -> B -> A, with the B in scope outside it put for A */
          let renamed =
            Typ.named(
              Typ.subst(
                var(b),
                Var(a) |> TPat.temp,
                Typ.resolve_vars(
                  in_scope([a]),
                  poly_at(binder, b, arrow(var(b), var(a))),
                ),
              ),
            );
          switch (Typ.term_of(renamed)) {
          | Poly(tp, _) =>
            check(testable_id, "binder id", binder, TPat.rep_id(tp));
            check(
              bool,
              "renamed",
              false,
              Option.equal(
                TyVar.equal,
                TPat.tyvar_of_utpat(tp),
                Some(written("B")),
              ),
            );
          | Unknown(_)
          | Atom(_)
          | DrvQuoteTy(_)
          | ExplicitNonlabel
          | Label(_)
          | ProofOf(_)
          | Var(_)
          | Rec(_)
          | Parens(_)
          | Projector(_)
          | List(_)
          | TupLabel(_)
          | ProdProjection(_)
          | ProdExtension(_)
          | Arrow(_)
          | Sum(_)
          | Prod(_)
          | Sig(_)
          | TypeMember(_)
          | Escaped(_)
          | Implicit(_) => fail("expected a poly type")
          };
        },
      ),
      test_case(
        "a shadowed name whose binder the program does not hold has no site and is tagged with primes",
        `Quick,
        () => {
          /* The binder's id was lost, as Typ.all_ids_temp loses it */
          let (first, second) = (Id.mk(), Id.mk());
          let lost = use =>
            Poly(
              Var(t) |> TPat.temp,
              poly_at(Id.mk(), renamed("T", 1), var_at(use, t)),
            )
            |> Typ.temp;
          let ty = Prod([lost(first), lost(second)]) |> Typ.temp;
          check(
            list(option(testable_id)),
            "no sites",
            [None, None],
            sites_at([first, second], ty),
          );
          check(
            list(option(string)),
            "a prime more for each",
            [Some("T'"), Some("T''")],
            shown_at([first, second], ty),
          );
        },
      ),
      test_case(
        "a builtin shadowed in ctx is tagged with a prime, not an id",
        `Quick,
        () => {
          let ctx =
            Ctx.extend_tvar(
              Ctx.empty,
              abstract(~id=Id.invalid, written("HTML")),
            )
            |> Ctx.extend_tvar(_, abstract(renamed("HTML", 1)));
          let use = Id.mk();
          check(
            list(option(string)),
            "HTML",
            [Some("HTML'")],
            shown_at(~ctx, [use], var_at(use, written("HTML"))),
          );
        },
      ),
      test_case(
        "a builtin recursive type's binder and its uses have no site",
        `Quick,
        () =>
        List.iter(
          [BuiltinsADT.JSON.t, BuiltinsADT.Color.typ],
          ~f=ty => {
            let (_, shown) = Typ.show_vars_in([ty], ty);
            check(
              list(testable_id),
              "sites",
              [],
              Id.Map.to_alist(shown)
              |> List.filter_map(~f=((_, var: Typ.shown_var)) => var.site),
            );
          },
        )
      ),
      test_case(
        "Typ.pretty_print tells a renaming from the name it shadows",
        `Quick,
        () => {
          check(
            string,
            "captures: apart",
            "poly T1 -> T",
            Typ.pretty_print(poly(renamed("T", 1), _ => var(t))),
          );
          check(
            string,
            "nothing to capture: as written",
            "poly T -> T",
            Typ.pretty_print(poly(renamed("T", 1), x => x)),
          );
        },
      ),
    ],
  );
};

/* Type variables that share written names. */
let shadowing_pool =
  TyVar.[
    of_written("T"),
    TyVar_Util.renamed("T", 1),
    TyVar_Util.renamed("T", 2),
    of_written("T1"),
    of_written("U"),
    TyVar_Util.renamed("U", 1),
  ];

/* Types over shadowing_pool: arrows and binders, any of which may shadow. */
let gen_shadowing: QCheck.Gen.t(Typ.t) =
  QCheck.Gen.(
    sized_size(
      int_range(0, 7),
      fix((self, n) => {
        let var = map(x => Var(x) |> Typ.temp, oneofl(shadowing_pool));
        let binder = (mk, n) =>
          map2(
            (x, body) => mk(Var(x) |> TPat.temp, body) |> Typ.temp,
            oneofl(shadowing_pool),
            self(n - 1),
          );
        n <= 0
          ? var
          : frequency([
              (2, var),
              (
                3,
                map2(
                  (t1, t2) => Arrow(t1, t2) |> Typ.temp,
                  self(n / 2),
                  self(n / 2),
                ),
              ),
              (4, binder((tp, body): Typ.term => Poly(tp, body), n)),
              (1, binder((tp, body): Typ.term => Rec(tp, body), n)),
            ]);
      }),
    )
  );

/* A variable where it occurs in a type. */
type reference = {
  id: Id.t,
  var: TyVar.t,
  /* The binder of the type it refers to, the nth, if one binds it. */
  binder: option(int),
  /* The binder its written name refers to, read there. */
  read: option(int),
};

/* The variables of a type gen_shadowing gives, in order. */
let references = (ty: Typ.t): list(reference) => {
  let binders = ref(0);
  let rec go = (bound: list((TyVar.t, int)), ty: Typ.t): list(reference) => {
    let under = (tp: TPat.t, body) => {
      binders := binders^ + 1;
      go(
        Option.to_list(TPat.tyvar_of_utpat(tp))
        |> List.map(~f=x => (x, binders^))
        |> List.append(_, bound),
        body,
      );
    };
    switch (IdTagged.term_of(ty)) {
    | Var(var) => [
        {
          id: Typ.rep_id(ty),
          var,
          binder: List.Assoc.find(bound, var, ~equal=TyVar.equal),
          read:
            List.Assoc.find(bound, var, ~equal=(x, y) =>
              String.equal(TyVar.written(x), TyVar.written(y))
            ),
        },
      ]
    | Arrow(t1, t2) =>
      let left = go(bound, t1);
      left @ go(bound, t2);
    | Poly(tp, body)
    | Rec(tp, body) => under(tp, body)
    | Unknown(
        Hole(Invalid(_) | EmptyHole | MultiHole(_)) | SynSwitch | Internal,
      )
    | Atom(_)
    | DrvQuoteTy(_)
    | ExplicitNonlabel
    | Label(_)
    | ProofOf(_)
    | Parens(_)
    | Projector(_)
    | List(_)
    | TupLabel(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sum(_)
    | Prod(_)
    | Sig(_)
    | TypeMember(_)
    | Escaped(_)
    | Implicit(_) => fail("not generated: " ++ Typ.show(ty))
    };
  };
  go([], ty);
};

/* Typ.written_apart renames for printing only, so read by name the printed
   type must bind as the type did: each variable has the binder it had, or
   none, and a variable no binder in the type binds keeps its written name,
   since what is in scope where the type is read is not known. */
let written_apart_tests = {
  /* What each variable in [ty] refers to, in order: `#n` for the nth
     binder of [ty], or its written name where no binder binds it. */
  let refers_to = (ty: Typ.t): list(string) =>
    List.map(references(ty), ~f=({var, binder, _}) =>
      switch (binder) {
      | Some(n) => "#" ++ Int.to_string(n)
      | None => TyVar.written(var)
      }
    );
  (
    "Typ.written_apart",
    [
      QCheck_alcotest.to_alcotest(
        QCheck.Test.make(
          ~name=
            "printed apart, every name refers to what it did, and one bound outside keeps its name",
          ~count=5000,
          QCheck.make(~print=Typ.show, gen_shadowing),
          ty =>
          List.equal(
            String.equal,
            refers_to(ty),
            refers_to(Typ.written_apart(ty)),
          )
        ),
      ),
    ],
  );
};

let show_vars_in_tests = {
  let same_written = (x, y) =>
    String.equal(TyVar.written(x), TyVar.written(y));
  /* Every name of the pool bound, in its order: a written name means the
     last of the pool written so. */
  let ctx =
    List.fold(shadowing_pool, ~init=Ctx.empty, ~f=(ctx, name) =>
      Ctx.extend_tvar(
        ctx,
        {
          name,
          id: Id.mk(),
          kind: Abstract,
        },
      )
    );
  let means_in_ctx = (x: TyVar.t): bool =>
    Option.equal(
      TyVar.equal,
      List.find(List.rev(shadowing_pool), ~f=same_written(x)),
      Some(x),
    );
  /* Whether a variable's written name, read where it is, refers to what
     the variable does. */
  let reads_as_itself = ({var, binder, read, _}) =>
    switch (binder, read) {
    | (Some(n), Some(m)) => n == m
    | (None, None) => means_in_ctx(var)
    | (Some(_), None)
    | (None, Some(_)) => false
    };
  let same_binding = (a, b) =>
    Option.equal(Int.equal, a.binder, b.binder)
    && (Option.is_some(a.binder) || TyVar.equal(a.var, b.var));
  /* Each variable of [ty], shown where ctx is in scope, with its tag.
     None if one is not shown. */
  let tags = (ty: Typ.t): option(list((reference, option(string)))) => {
    let (ty, shown) = Typ.show_vars_in(~ctx, [ty], ty);
    List.map(references(ty), ~f=var =>
      Id.Map.find(shown, var.id)
      |> Option.map(~f=(shown: Typ.shown_var) => (var, shown.tag))
    )
    |> Option.all;
  };
  let property = (name, gen, holds) =>
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name, ~count=2000, QCheck.make(~print=Typ.show, gen), ty =>
        switch (tags(ty)) {
        | Some(tags) => holds(tags)
        | None => false
        }
      ),
    );
  (
    "Typ.show_vars_in",
    [
      property(
        "a name is tagged exactly where, read as written, it would mean another binding",
        gen_shadowing,
        List.for_all(~f=((var, tag)) =>
          Bool.equal(Option.is_none(tag), reads_as_itself(var))
        ),
      ),
      /* Beside a copy of itself, each binder of a type has a twin of its
         name. */
      property(
        "beside a copy of the type, names tagged alike under one written name are one binding",
        QCheck.Gen.map(ty => Arrow(ty, ty) |> Typ.temp, gen_shadowing),
        tags => {
          let tagged =
            List.filter_map(tags, ~f=((var, tag)) =>
              Option.map(tag, ~f=tag => (var, tag))
            );
          List.for_all(tagged, ~f=((a, tag_a)) =>
            List.for_all(tagged, ~f=((b, tag_b)) =>
              !same_written(a.var, b.var)
              || Bool.equal(String.equal(tag_a, tag_b), same_binding(a, b))
            )
          );
        },
      ),
    ],
  );
};

let diff_tests = (
  "Typ.diff",
  [
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name="diff identity",
        ~count=1000,
        QCheck_Util.arb_typ(~minimal_idents=true, 7),
        typ =>
        List.is_empty(Typ.diff(typ, typ))
      ),
    ),
    test_case(
      "diff root different atom types",
      `Quick,
      () => {
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let float_typ = Typ.fresh(Atom(Atom.Float));
        let expected = [Typ.rep_id(float_typ)];
        check(
          list(testable_id),
          "diff on different atom types",
          expected,
          Typ.diff(int_typ, float_typ),
        );
      },
    ),
    test_case(
      "diff Unknown on the dynamic side",
      `Quick,
      () => {
        /* Runtime can know less than statics -- a closure's domain reads as
           `?` -- and what it did not supply is not marked. */
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let unknown = Typ.fresh(Unknown(Internal));
        check(
          list(testable_id),
          "`?` against a concrete type marks nothing",
          [],
          Typ.diff(int_typ, unknown),
        );
        check(
          list(testable_id),
          "and nothing inside an arrow either",
          [],
          Typ.diff(
            Typ.fresh(Arrow(int_typ, int_typ)),
            Typ.fresh(Arrow(unknown, int_typ)),
          ),
        );
      },
    ),
    test_case(
      "diff arrow different codomain",
      `Quick,
      () => {
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let float_typ = Typ.fresh(Atom(Atom.Float));
        let arrow1 = Typ.fresh(Arrow(int_typ, int_typ));
        let arrow2 = Typ.fresh(Arrow(int_typ, float_typ));
        let expected = [Typ.rep_id(float_typ)];
        check(
          list(testable_id),
          "diff on arrows with different codomains",
          expected,
          Typ.diff(arrow1, arrow2),
        );
      },
    ),
    test_case(
      "diff list different element",
      `Quick,
      () => {
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let float_typ = Typ.fresh(Atom(Atom.Float));
        let list1 = Typ.fresh(List(int_typ));
        let list2 = Typ.fresh(List(float_typ));
        let expected = [Typ.rep_id(float_typ)];
        check(
          list(testable_id),
          "diff on lists with different elements",
          expected,
          Typ.diff(list1, list2),
        );
      },
    ),
    test_case(
      "diff arrow different domain",
      `Quick,
      () => {
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let float_typ = Typ.fresh(Atom(Atom.Float));
        let string_typ = Typ.fresh(Atom(Atom.String));
        let arrow1 = Typ.fresh(Arrow(int_typ, string_typ));
        let arrow2 = Typ.fresh(Arrow(float_typ, string_typ));
        let expected = [Typ.rep_id(float_typ)];
        check(
          list(testable_id),
          "diff on arrows with different domains",
          expected,
          Typ.diff(arrow1, arrow2),
        );
      },
    ),
    test_case(
      "(Int, a) ~ (Int, String)",
      `Quick,
      () => {
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let string_typ = Typ.fresh(Atom(Atom.String));
        let var_a = Typ.fresh(Var(TyVar.of_written("a")));
        let expected = [Typ.rep_id(string_typ)];
        check(
          list(testable_id),
          "diff on (Int, a) ~ (Int, String)",
          expected,
          Typ.diff(
            Typ.fresh(Prod([int_typ, var_a])),
            Typ.fresh(Prod([int_typ, string_typ])),
          ),
        );
      },
    ),
    test_case(
      "diff var different names",
      `Quick,
      () => {
        let var1 = Typ.fresh(Var(TyVar.of_written("x")));
        let var2 = Typ.fresh(Var(TyVar.of_written("y")));
        let expected = [Typ.rep_id(var2)];
        check(
          list(testable_id),
          "diff on vars with different names",
          expected,
          Typ.diff(var1, var2),
        );
      },
    ),
    test_case(
      "Recursive types with same tpat and type",
      `Quick,
      () => {
        let tpat_x = TPat.fresh(Var(TyVar.of_written("x")));
        let var_x = Typ.fresh(Var(TyVar.of_written("x")));
        let rec1 = Typ.fresh(Rec(tpat_x, var_x));
        let rec2 = Typ.fresh(Rec(tpat_x, var_x));
        let expected = [];
        check(
          list(testable_id),
          "diff on recursive types with same tpats",
          expected,
          Typ.diff(rec1, rec2),
        );
      },
    ),
    test_case(
      "Recursive types with different tpats",
      `Quick,
      () => {
        let rec1 =
          Typ.fresh(
            Rec(
              TPat.fresh(Var(TyVar.of_written("x"))),
              Typ.fresh(Var(TyVar.of_written("x"))),
            ),
          );
        let tpat_y = TPat.fresh(Var(TyVar.of_written("y")));
        let var_y = Typ.fresh(Var(TyVar.of_written("y")));
        let rec2 = Typ.fresh(Rec(tpat_y, var_y));

        let expected = [
          TPat.rep_id(tpat_y),
          Typ.rep_id(var_y),
          Typ.rep_id(rec2),
        ];
        check(
          list(testable_id),
          "diff on recursive types with different tpats",
          expected,
          Typ.diff(rec1, rec2),
        );
      },
    ),
    test_case(
      "diff Var alias expanded on right side",
      `Quick,
      () => {
        let ctx =
          Ctx.extend_tvar(
            Ctx.empty,
            {
              name: TyVar.of_written("MyList"),
              id: Id.mk(),
              kind: Singleton(Typ.fresh(List(Typ.fresh(Atom(Atom.Int))))),
            },
          );
        let static_typ = Typ.fresh(List(Typ.fresh(Atom(Atom.Int))));
        let dynamic_typ = Typ.fresh(Var(TyVar.of_written("MyList")));
        check(
          list(testable_id),
          "alias on right expands to same type",
          [],
          Typ.diff(~ctx, static_typ, dynamic_typ),
        );
      },
    ),
    test_case(
      "diff Var alias on right with partial diff",
      `Quick,
      () => {
        let ctx =
          Ctx.extend_tvar(
            Ctx.empty,
            {
              name: TyVar.of_written("Pair"),
              id: Id.mk(),
              kind:
                Singleton(
                  Typ.fresh(
                    Prod([
                      Typ.fresh(Atom(Atom.Int)),
                      Typ.fresh(Atom(Atom.Bool)),
                    ]),
                  ),
                ),
            },
          );
        let string_typ = Typ.fresh(Atom(Atom.String));
        let static_typ =
          Typ.fresh(Prod([Typ.fresh(Atom(Atom.Int)), string_typ]));
        let dynamic_typ = Typ.fresh(Var(TyVar.of_written("Pair")));
        /* The Bool in Pair's expansion differs from String, so the alias
           differs -- but it prints as the single token `Pair`, so the ids
           are that node's, not the expansion's, which appear nowhere. */
        check(
          list(testable_id),
          "a differing alias marks its own token",
          [Typ.rep_id(dynamic_typ)],
          Typ.diff(~ctx, static_typ, dynamic_typ),
        );
      },
    ),
    test_case(
      "diff both sides parenthesized",
      `Quick,
      () => {
        /* Preparing for printing parenthesizes both sides. The wrapped node is
           wholly replaced, so the parens go with it. */
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let dynamic_typ = Typ.fresh(Parens(int_typ));
        check(
          list(testable_id),
          "parens around a replaced node are marked with it",
          [Typ.rep_id(dynamic_typ), Typ.rep_id(int_typ)],
          Typ.diff(
            Typ.fresh(Parens(Typ.fresh(Var(TyVar.of_written("a"))))),
            dynamic_typ,
          ),
        );
      },
    ),
    test_case(
      "diff terminates on a cyclic alias chain",
      `Quick,
      () => {
        /* `type A = B in type B = A` -- neither side is self-referential, so
           TyAlias wraps neither in a Rec, and nothing but expanded_aliases
           stops diff following the chain forever. */
        let a_body = Typ.fresh(Var(TyVar.of_written("B")));
        let b_body = Typ.fresh(Var(TyVar.of_written("A")));
        let extend = (ctx, name, kind) =>
          Ctx.extend_tvar(
            ctx,
            {
              name: TyVar.of_written(name),
              id: Id.mk(),
              kind,
            },
          );
        let ctx =
          Ctx.empty
          |> extend(_, "A", Singleton(a_body))
          |> extend(_, "B", Singleton(b_body));
        let int_typ = Typ.fresh(Atom(Atom.Int));
        check(
          list(testable_id),
          "an unexpandable alias on the left marks the whole right side",
          [Typ.rep_id(int_typ)],
          Typ.diff(~ctx, Typ.fresh(Var(TyVar.of_written("A"))), int_typ),
        );
        let var_a = Typ.fresh(Var(TyVar.of_written("A")));
        check(
          list(testable_id),
          "on the right, the alias token's own id",
          [Typ.rep_id(var_a)],
          Typ.diff(~ctx, Typ.fresh(List(int_typ)), var_a),
        );
      },
    ),
    test_case(
      "diff terminates on a cyclic alias chain through parens",
      `Quick,
      () => {
        /* `type A = (B) in type B = (A)` -- the same cycle with a node that
           carries no meaning of its own in the way. */
        let extend = (ctx, name, kind) =>
          Ctx.extend_tvar(
            ctx,
            {
              name: TyVar.of_written(name),
              id: Id.mk(),
              kind,
            },
          );
        let ctx =
          Ctx.empty
          |> extend(
               _,
               "A",
               Singleton(
                 Typ.fresh(Parens(Typ.fresh(Var(TyVar.of_written("B"))))),
               ),
             )
          |> extend(
               _,
               "B",
               Singleton(
                 Typ.fresh(Parens(Typ.fresh(Var(TyVar.of_written("A"))))),
               ),
             );
        let int_typ = Typ.fresh(Atom(Atom.Int));
        check(
          list(testable_id),
          "an unexpandable alias on the left marks the whole right side",
          [Typ.rep_id(int_typ)],
          Typ.diff(~ctx, Typ.fresh(Var(TyVar.of_written("A"))), int_typ),
        );
      },
    ),
    test_case(
      "diff Sum missing constructor in dynamic",
      `Quick,
      () => {
        let ann = ConstructorMap.empty_variant_ann;
        let static_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant("None", ann, None),
              ConstructorMap.Variant(
                "Some",
                ann,
                Some(Typ.fresh(Atom(Atom.Int))),
              ),
            ]),
          );
        let some_int = Typ.fresh(Atom(Atom.Int));
        let dynamic_typ =
          Typ.fresh(
            Sum([ConstructorMap.Variant("Some", ann, Some(some_int))]),
          );
        let result = Typ.diff(static_typ, dynamic_typ);
        /* A constructor missing on the right makes the whole Sum different. */
        check(
          bool,
          "missing constructor marks all dynamic IDs",
          true,
          List.length(result) > 0,
        );
      },
    ),
    test_case(
      "diff Sum extra constructor in dynamic",
      `Quick,
      () => {
        let ann = ConstructorMap.empty_variant_ann;
        let ann_with_id = ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ());
        let static_typ =
          Typ.fresh(Sum([ConstructorMap.Variant("A", ann, None)]));
        let dynamic_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant("A", ann, None),
              ConstructorMap.Variant("B", ann_with_id, None),
            ]),
          );
        let result = Typ.diff(static_typ, dynamic_typ);
        /* B is extra on the right, so its variant_ann id is in the diff. */
        check(
          bool,
          "extra constructor produces diff",
          true,
          List.length(result) > 0,
        );
      },
    ),
    test_case(
      "diff Sum same constructors no diff",
      `Quick,
      () => {
        let ann = ConstructorMap.empty_variant_ann;
        let static_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant("A", ann, None),
              ConstructorMap.Variant("B", ann, None),
            ]),
          );
        let dynamic_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant("A", ann, None),
              ConstructorMap.Variant("B", ann, None),
            ]),
          );
        check(
          list(testable_id),
          "same constructors produce no diff",
          [],
          Typ.diff(static_typ, dynamic_typ),
        );
      },
    ),
  ],
);

module F = TyVar_Util.Resolved;
let sv = (x, ty) => F.Sig.sig_let(F.Pat.asc(F.Pat.var(x), ty));
let st = (t, ty) => F.Sig.sig_type(F.TPat.var(t), ty);
let sg = items => F.Typ.sig_(items);
/* A signature already closed, as Typ.close leaves one. */
let cs = items => Typ.temp(Sig(Closed(ClosedSig.of_items(items))));

/* A written type closed as statics closes it: resolved first, so each
   mention of a signature member names the member it means. */
let close = (ctx, ty) => Typ.close(ctx, Typ.resolve_vars(ctx, ty));

/* Signature types: consistency is exact (same member names), normalization
   keeps the Sig constructor, and member projection substitutes the
   signature's own type members. */
let sig_tests = {
  let ti = F.Typ.int();
  let tb = F.Typ.bool();
  let tu = F.Typ.unknown(Internal);
  let ctx = Builtins.ctx_init(None);
  let opt_typ = option(typ);
  (
    "Typ.Sig",
    [
      test_case("meet of identical signatures", `Quick, () =>
        check(
          opt_typ,
          "same",
          Some(cs([sv("x", ti)])),
          Typ.meet(ctx, cs([sv("x", ti)]), cs([sv("x", ti)])),
        )
      ),
      test_case(
        "meet keeps a shadowed type member an earlier item mentions",
        `Quick,
        () => {
          let s =
            close(
              ctx,
              sg([st("T", ti), sv("x", F.Typ.var("T")), st("T", tb)]),
            );
          check(
            option(typ),
            "x projects to Int",
            Some(ti),
            switch (Option.map(~f=Typ.term_of, Typ.meet(ctx, s, s))) {
            | Some(Sig(s)) => Sig.find_value(Typ.sig_members(s), "x")
            | _ => None
            },
          );
        },
      ),
      test_case("meet refines an unknown member", `Quick, () =>
        check(
          opt_typ,
          "refined",
          Some(cs([sv("x", ti)])),
          Typ.meet(ctx, cs([sv("x", ti)]), cs([sv("x", tu)])),
        )
      ),
      test_case("meet is exact: no width", `Quick, () =>
        check(
          opt_typ,
          "width rejected",
          None,
          Typ.meet(
            ctx,
            cs([sv("x", ti)]),
            cs([sv("x", ti), sv("y", tb)]),
          ),
        )
      ),
      test_case("meet rejects different member names", `Quick, () =>
        check(
          opt_typ,
          "names differ",
          None,
          Typ.meet(ctx, cs([sv("x", ti)]), cs([sv("y", ti)])),
        )
      ),
      test_case("meet matches members by name, left order", `Quick, () =>
        check(
          opt_typ,
          "reordered",
          Some(cs([sv("x", ti), sv("y", tb)])),
          Typ.meet(
            ctx,
            cs([sv("x", ti), sv("y", tb)]),
            cs([sv("y", tb), sv("x", ti)]),
          ),
        )
      ),
      test_case("meet of signatures with a type member", `Quick, () =>
        check(
          opt_typ,
          "type member",
          Some(cs([st("T", ti), sv("x", F.Typ.var("T"))])),
          Typ.meet(
            ctx,
            cs([st("T", ti), sv("x", F.Typ.var("T"))]),
            cs([st("T", ti), sv("x", F.Typ.var("T"))]),
          ),
        )
      ),
      test_case("meet rejects different manifest type members", `Quick, () =>
        check(
          opt_typ,
          "manifest differ",
          None,
          Typ.meet(ctx, cs([st("T", ti)]), cs([st("T", tb)])),
        )
      ),
      test_case(
        "signatures and labeled tuples are inconsistent",
        `Quick,
        () => {
          let prod = F.Typ.prod([F.Typ.tup_label(F.Typ.label("x"), ti)]);
          check(
            bool,
            "sig vs prod",
            false,
            Typ.is_consistent(ctx, cs([sv("x", ti)]), prod),
          );
          check(
            bool,
            "prod vs sig",
            false,
            Typ.is_consistent(ctx, prod, cs([sv("x", ti)])),
          );
          check(
            bool,
            "empty sig vs unit",
            false,
            Typ.is_consistent(ctx, cs([]), F.Typ.prod([])),
          );
        },
      ),
      test_case(
        "meet with unknown",
        `Quick,
        () => {
          check(
            opt_typ,
            "sig meet ?",
            Some(cs([sv("x", ti)])),
            Typ.meet(ctx, cs([sv("x", ti)]), tu),
          );
          check(
            opt_typ,
            "? meet sig",
            Some(cs([sv("x", ti)])),
            Typ.meet(ctx, tu, cs([sv("x", ti)])),
          );
        },
      ),
      test_case(
        "normalize keeps the Sig and expands aliases",
        `Quick,
        () => {
          let ctx =
            Ctx.extend_alias(ctx, TyVar.of_written("A"), Id.invalid, ti);
          check(
            typ,
            "alias expanded",
            cs([sv("x", ti)]),
            Typ.normalize(ctx, cs([sv("x", F.Typ.var("A"))])),
          );
        },
      ),
      test_case(
        "sig_members does not capture a member's free variable",
        `Quick,
        () => {
          /* `T = a` names an outer `a`, named by its binding site as
             statics names it. `f`'s own binder is also `a`, but a type
             refers to its own binders by number, so the outer `a` put
             under it by resolving `T` stays free. */
          let a =
            Typ.temp(Var(Typ.named_at(TyVar.of_written("a"), Id.mk())));
          let f_ty =
            Sig.find_value(
              Typ.sig_members(
                Grammar.Closed(
                  ClosedSig.of_items([
                    st("T", a),
                    sv(
                      "f",
                      F.Typ.poly(F.TPat.var("a"), F.Typ.type_member("T")),
                    ),
                  ]),
                ),
              ),
              "f",
            );
          check(
            list(string),
            "f's free type variables",
            ["a"],
            Option.value_map(f_ty, ~default=[], ~f=ty =>
              List.map(Typ.free_vars(ty), ~f=TyVar.written)
            ),
          );
        },
      ),
      test_case(
        "close names an earlier type member in later items by its leaf",
        `Quick,
        () => {
          let closed =
            close(ctx, sg([st("T", ti), sv("x", F.Typ.var("T"))]));
          check(
            typ,
            "closed",
            cs([st("T", ti), sv("x", F.Typ.type_member("T"))]),
            closed,
          );
          check(
            option(typ),
            "read independently, x is Int",
            Some(ti),
            switch (Typ.term_of(closed)) {
            | Sig(s) => Sig.find_value(Typ.sig_members(s), "x")
            | _ => None
            },
          );
        },
      ),
      test_case(
        "close: a member before the type member means the outer alias, expanded",
        `Quick,
        () => {
          let ctx =
            Ctx.extend_alias(ctx, TyVar.of_written("T"), Id.invalid, tb);
          check(
            typ,
            "closed",
            cs([sv("x", tb), st("T", ti)]),
            close(ctx, sg([sv("x", F.Typ.var("T")), st("T", ti)])),
          );
        },
      ),
      /* The same signature with a member naming its sibling and with the
         member spelled out: statics compares them through the members'
         independent types, so they are one type. */
      test_case(
        "a member naming its sibling is the same type as one spelled out",
        `Quick,
        () => {
          let named =
            close(ctx, sg([st("T", ti), sv("x", F.Typ.var("T"))]));
          let spelled = cs([st("T", ti), sv("x", ti)]);
          check(
            bool,
            "equal up to aliases",
            true,
            Typ.equal_up_to_aliases(ctx, named, spelled)
            && Typ.equal_up_to_aliases(ctx, spelled, named),
          );
          check(
            bool,
            "they meet, both ways",
            true,
            Option.is_some(Typ.meet(ctx, named, spelled))
            && Option.is_some(Typ.meet(ctx, spelled, named)),
          );
        },
      ),
      test_case(
        "close makes a self-mentioning type member recursive",
        `Quick,
        () => {
          let pair_t = F.Typ.prod([ti, F.Typ.var("T")]);
          let rec_t = F.Typ.rec_(F.TPat.var("T"), pair_t);
          check(
            typ,
            "closed",
            cs([st("T", rec_t), sv("x", F.Typ.type_member("T"))]),
            close(ctx, sg([st("T", pair_t), sv("x", F.Typ.var("T"))])),
          );
        },
      ),
      test_case(
        "close roots a path at an earlier module member",
        `Quick,
        () => {
          let sm = (x, ty) =>
            F.Sig.sig_module(F.MPat.asc(F.MPat.var(x), ty));
          let p_u = F.Typ.prod_projection(F.Typ.var("P"), F.Typ.label("U"));
          check(
            typ,
            "closed",
            cs([sm("P", cs([st("U", ti)])), sv("y", ti)]),
            close(ctx, sg([sm("P", sg([st("U", ti)])), sv("y", p_u)])),
          );
        },
      ),
      test_case(
        "free_vars: a closed signature's members bind nothing",
        `Quick,
        () => {
          check(
            list(string),
            "outer alias free",
            ["A"],
            free_vars(cs([sv("x", F.Typ.var("A"))])),
          );
          check(
            list(string),
            "a closed member mentioning a sibling's name means the outer one",
            ["T"],
            free_vars(cs([st("T", ti), sv("x", F.Typ.var("T"))])),
          );
          check(
            list(string),
            "closed: nothing free",
            [],
            free_vars(
              close(ctx, sg([st("T", ti), sv("x", F.Typ.var("T"))])),
            ),
          );
          let p_u = F.Typ.prod_projection(F.Typ.var("P"), F.Typ.label("U"));
          check(
            list(string),
            "~binder=`Var: path roots only",
            ["P"],
            free_vars(~binder=`Var, F.Typ.arrow(p_u, F.Typ.var("Q"))),
          );
        },
      ),
      test_case(
        "close: a nested signature's same-named type member does not make the outer one recursive",
        `Quick,
        () => {
          let inner = sg([st("T", ti), sv("x", F.Typ.var("T"))]);
          check(
            typ,
            "closed",
            cs([
              st("T", cs([st("T", ti), sv("x", F.Typ.type_member("T"))])),
            ]),
            close(ctx, sg([st("T", inner)])),
          );
        },
      ),
      test_case(
        "close reads a closed signature's members alone, not in order",
        `Quick,
        () => {
          let s = cs([st("T", ti), sv("x", F.Typ.var("T"))]);
          check(typ, "x keeps the outer T", s, close(ctx, s));
        },
      ),
      test_case(
        "an operation reading an open signature's members raises",
        `Quick,
        () => {
          let s = sg([sv("x", ti)]);
          check_raises("subst", Sig.OpenSignature, () =>
            ignore(Typ.subst(ti, F.TPat.var("a"), s))
          );
          check_raises("normalize", Sig.OpenSignature, () =>
            ignore(Typ.normalize(ctx, s))
          );
          check_raises("meet", Sig.OpenSignature, () =>
            ignore(Typ.meet(ctx, s, cs([sv("x", ti)])))
          );
          check_raises("meet against a non-signature", Sig.OpenSignature, () =>
            ignore(Typ.meet(ctx, s, ti))
          );
          check_raises("has_fun", Sig.OpenSignature, () =>
            ignore(Typ.has_fun(s))
          );
          check_raises("count_unknowns", Sig.OpenSignature, () =>
            ignore(Typ.count_unknowns(s))
          );
        },
      ),
      test_case(
        "a hole item is an unknown",
        `Quick,
        () => {
          check(
            bool,
            "with a hole item",
            true,
            Typ.contains_unknown(cs([sv("x", ti), F.Sig.empty_hole()])),
          );
          check(
            bool,
            "without",
            false,
            Typ.contains_unknown(cs([sv("x", ti)])),
          );
        },
      ),
      test_case(
        "free_vars scopes an open signature's items sequentially",
        `Quick,
        () => {
          let p_t = F.Typ.prod_projection(F.Typ.var("P"), F.Typ.label("T"));
          check(
            list(string),
            "an outer path root and an outer alias; sibling-bound names are not free",
            ["P", "Q"],
            free_vars(
              sg([
                sv("x", p_t),
                F.Sig.sig_module(
                  F.MPat.asc(F.MPat.var("P"), sg([st("T", tb)])),
                ),
                sv("y", p_t),
                st("T", F.Typ.var("Q")),
                sv("z", F.Typ.var("T")),
              ]),
            ),
          );
        },
      ),
      test_case(
        "pretty printing",
        `Quick,
        () => {
          check(
            string,
            "as written",
            "{ let x : Int; type T = Int }",
            Typ.pretty_print(sg([sv("x", ti), st("T", ti)])),
          );
          check(
            string,
            "closed members as they are",
            "{ type T = Int; let x : Int }",
            Typ.pretty_print(cs([st("T", ti), sv("x", ti)])),
          );
        },
      ),
    ],
  );
};

/* `m.T` in the inner `m`'s own signature resolves to the inner `m`: the
   path has no weak head normal form. Nor has a cyclic alias, which the walk
   gives up on instead of exploring once per branch. */
let cyclic_path_tests = {
  let m_t = F.Typ.prod_projection(F.Typ.var("m"), F.Typ.label("T"));
  let self_sig = cs([F.Sig.sig_type(F.TPat.var("T"), m_t)]);
  let ctx =
    Ctx.extend(
      Builtins.ctx_init(None),
      VarEntry({
        name: TyVar.of_written("m"),
        id: Id.invalid,
        typ: self_sig,
        custom_statics: None,
      }),
    );
  (
    "Typ.CyclicPath",
    [
      test_case(
        "a member path through a same-named binding normalizes to unknown",
        `Quick,
        () =>
        check(
          typ,
          "unknown",
          F.Typ.unknown(Internal),
          Typ.weak_head_normalize(ctx, m_t),
        )
      ),
      test_case(
        "a cyclic alias through a tuple extension normalizes to unknown",
        `Quick,
        () => {
          let alias = (name, def): Ctx.entry =>
            TVarEntry({
              name: TyVar.of_written(name),
              id: Id.invalid,
              kind: Singleton(def),
            });
          let ctx =
            Ctx.extend(
              Ctx.extend(
                Builtins.ctx_init(None),
                alias("A", F.Typ.var("B")),
              ),
              alias(
                "B",
                F.Typ.prod_extension(F.Typ.var("A"), F.Typ.var("A")),
              ),
            );
          check(
            typ,
            "unknown",
            F.Typ.unknown(Internal),
            Typ.weak_head_normalize(ctx, F.Typ.var("A")),
          );
        },
      ),
    ],
  );
};

/* [fun_in] names the signature members the function is found under. */
let fun_in_tests = {
  let ctx = Builtins.ctx_init(None);
  let ti = F.Typ.int();
  let to_int = F.Typ.arrow(ti, ti);
  let sm = (x, ty) => F.Sig.sig_module(F.MPat.asc(F.MPat.var(x), ty));
  let members = (found: option(Typ.fun_in)) =>
    Option.map(~f=(f: Typ.fun_in) => f.members, found);
  (
    "Typ.fun_in",
    [
      test_case("a type without a function has none", `Quick, () =>
        check(
          option(list(string)),
          "none",
          None,
          members(Typ.fun_in(ctx, F.Typ.prod([ti, F.Typ.list(ti)]))),
        )
      ),
      test_case("a function in a tuple is under no member", `Quick, () =>
        check(
          option(list(string)),
          "no members",
          Some([]),
          members(Typ.fun_in(ctx, F.Typ.prod([ti, to_int]))),
        )
      ),
      test_case(
        "a function in a sub-module's member is under both members", `Quick, () =>
        check(
          option(list(string)),
          "Inner.g",
          Some(["Inner", "g"]),
          members(
            Typ.fun_in(
              ctx,
              cs([sm("Inner", cs([sv("g", to_int)])), sv("x", ti)]),
            ),
          ),
        )
      ),
      test_case(
        "an alias to a function is a function",
        `Quick,
        () => {
          let ctx =
            Ctx.extend_alias(ctx, TyVar.of_written("F"), Id.invalid, to_int);
          check(
            option(list(string)),
            "through the alias",
            Some([]),
            members(Typ.fun_in(ctx, F.Typ.var("F"))),
          );
        },
      ),
    ],
  );
};

let subst_tests = {
  let ti = F.Typ.int();
  let a = F.TPat.var("a");
  let t_var = F.Typ.var("T");
  let a_to_int = F.Typ.arrow(F.Typ.var("a"), ti);
  let t_to_int = F.Typ.arrow(t_var, ti);
  /* A closed signature's members bind nothing: [subst] substitutes into
     each item, and a free name of `s` named like a member is the outer one. */
  let case = (name, ty, expected) =>
    test_case(name, `Quick, () =>
      check(typ, "substituted", expected, Typ.subst(t_var, a, ty))
    );
  (
    "Typ.Subst",
    [
      case(
        "a member named like a free variable of s does not capture it",
        cs([st("T", ti), sv("v", a_to_int)]),
        cs([st("T", ti), sv("v", t_to_int)]),
      ),
      case(
        "a member's own definition is substituted into",
        cs([sv("v", F.Typ.var("a")), st("T", F.Typ.var("a"))]),
        cs([sv("v", t_var), st("T", t_var)]),
      ),
      case(
        "a member named like x does not shadow it",
        cs([st("a", ti), sv("v", a_to_int)]),
        cs([st("a", ti), sv("v", t_to_int)]),
      ),
      case(
        "a type binder named like x shadows it",
        F.Typ.poly(a, cs([st("T", ti), sv("v", a_to_int)])),
        F.Typ.poly(a, cs([st("T", ti), sv("v", a_to_int)])),
      ),
      case(
        "a member's signature type is substituted into",
        cs([sv("m", cs([st("T", ti), sv("v", a_to_int)]))]),
        cs([sv("m", cs([st("T", ti), sv("v", t_to_int)]))]),
      ),
      case(
        "a variant's payload is substituted into",
        F.Typ.sum([
          ConstructorMap.Variant(
            "A",
            ConstructorMap.empty_variant_ann,
            Some(F.Typ.var("a")),
          ),
          ConstructorMap.Variant("B", ConstructorMap.empty_variant_ann, None),
        ]),
        F.Typ.sum([
          ConstructorMap.Variant(
            "A",
            ConstructorMap.empty_variant_ann,
            Some(t_var),
          ),
          ConstructorMap.Variant("B", ConstructorMap.empty_variant_ann, None),
        ]),
      ),
      test_case(
        "subst leaves a signature it touches nothing in equal to itself",
        `Quick,
        () => {
          let s = cs([st("T", F.Typ.prod([ti, t_var]))]);
          check(typ, "unchanged", s, Typ.subst(ti, a, s));
        },
      ),
    ],
  );
};

/* coercion: the meet, or a wider signature sealed to the one it is coerced
   to; nothing else is directional. */
let coercion_tests = {
  module F = IdTagged.FreshGrammar;
  let ctx = Builtins.ctx_init(None);
  let sv = (x, ty) => F.Sig.sig_let(F.Pat.asc(F.Pat.var(x), ty));
  let st = (t, ty) => F.Sig.sig_type(F.TPat.var(t), ty);
  /* The relation takes closed signatures, as statics hands it. */
  let sg = items => Typ.close(ctx, F.Typ.sig_(items));
  let ti = F.Typ.int();
  let tb = F.Typ.bool();
  let tu = F.Typ.unknown(Internal);
  let opt_typ = option(typ);
  let coercion = (to_, from) => Typ.coercion(ctx, ~from, ~to_);
  (
    "Typ.Coercion",
    [
      test_case("wider module fits a narrower signature", `Quick, () =>
        check(
          opt_typ,
          "sealed to ana",
          Some(sg([sv("x", ti)])),
          coercion(sg([sv("x", ti)]), sg([sv("x", ti), sv("y", tb)])),
        )
      ),
      test_case("narrower module does not fit a wider signature", `Quick, () =>
        check(
          opt_typ,
          "missing member",
          None,
          coercion(sg([sv("x", ti), sv("y", tb)]), sg([sv("x", ti)])),
        )
      ),
      test_case("member types must fit", `Quick, () =>
        check(
          opt_typ,
          "wrong member type",
          None,
          coercion(sg([sv("x", ti)]), sg([sv("x", tb)])),
        )
      ),
      test_case("unknown member type refines, extras dropped", `Quick, () =>
        check(
          opt_typ,
          "refined",
          Some(sg([sv("x", tu)])),
          coercion(sg([sv("x", tu)]), sg([sv("x", ti), sv("y", tb)])),
        )
      ),
      test_case(
        "manifest type members must agree",
        `Quick,
        () => {
          check(
            opt_typ,
            "same manifest",
            Some(sg([st("T", ti), sv("x", F.Typ.var("T"))])),
            coercion(
              sg([st("T", ti), sv("x", F.Typ.var("T"))]),
              sg([st("T", ti), sv("x", F.Typ.var("T")), sv("y", tb)]),
            ),
          );
          check(
            opt_typ,
            "different manifest",
            None,
            coercion(sg([st("T", ti)]), sg([st("T", tb), sv("y", tb)])),
          );
        },
      ),
      test_case(
        "signatures never fit labeled tuples",
        `Quick,
        () => {
          let prod = F.Typ.prod([F.Typ.tup_label(F.Typ.label("x"), ti)]);
          check(
            opt_typ,
            "sig vs prod",
            None,
            coercion(sg([sv("x", ti)]), prod),
          );
          check(
            opt_typ,
            "prod vs sig",
            None,
            coercion(prod, sg([sv("x", ti)])),
          );
        },
      ),
      test_case(
        "unknown on either side",
        `Quick,
        () => {
          check(
            opt_typ,
            "? ana",
            Some(sg([sv("x", ti)])),
            coercion(tu, sg([sv("x", ti)])),
          );
          check(
            opt_typ,
            "? syn",
            Some(sg([sv("x", ti)])),
            coercion(sg([sv("x", ti)]), tu),
          );
        },
      ),
      test_case(
        "seals through tuple components",
        `Quick,
        () => {
          let narrow = sg([sv("x", ti)]);
          let wide = sg([sv("x", ti), sv("y", ti)]);
          check(
            opt_typ,
            "componentwise, holes refined",
            Some(F.Typ.prod([ti, narrow])),
            coercion(F.Typ.prod([tu, narrow]), F.Typ.prod([ti, wide])),
          );
          check(
            opt_typ,
            "arity must agree",
            None,
            coercion(F.Typ.prod([narrow]), F.Typ.prod([ti, wide])),
          );
        },
      ),
      test_case(
        "agrees with meet unless the expected type is a signature",
        `Quick,
        () => {
          let narrow = sg([sv("x", ti)]);
          let wide = sg([sv("x", ti), sv("y", ti)]);
          let pairs = [
            (ti, ti),
            (ti, tb),
            (F.Typ.list(ti), F.Typ.list(tu)),
            (F.Typ.arrow(ti, tb), F.Typ.arrow(ti, tb)),
            /* no contravariance: function types match exactly */
            (F.Typ.arrow(wide, ti), F.Typ.arrow(narrow, ti)),
            (F.Typ.arrow(narrow, ti), F.Typ.arrow(wide, ti)),
            /* no depth through lists */
            (F.Typ.list(narrow), F.Typ.list(wide)),
            (
              F.Typ.prod([F.Typ.tup_label(F.Typ.label("x"), ti)]),
              F.Typ.prod([
                F.Typ.tup_label(F.Typ.label("x"), ti),
                F.Typ.tup_label(F.Typ.label("y"), ti),
              ]),
            ),
          ];
          List.iter(
            ~f=
              ((a, b)) =>
                check(
                  opt_typ,
                  "same as meet",
                  Typ.meet(ctx, a, b),
                  coercion(a, b),
                ),
            pairs,
          );
        },
      ),
    ],
  );
};

/* Abstract type members and the paths that name them: `M.T` is a stuck
   normal form equal only to itself, a member read through a module path is
   typed by such a path, and sealing at a coercion site realizes an abstract
   member by whatever the module provides. */
let sig_paths_tests = {
  module F = IdTagged.FreshGrammar;
  let base_ctx = Builtins.ctx_init(None);
  let sv = (x, ty) => F.Sig.sig_let(F.Pat.asc(F.Pat.var(x), ty));
  let st = (t, ty) => F.Sig.sig_type(F.TPat.var(t), ty);
  let sa = t => F.Sig.sig_type_abstract(F.TPat.var(t));
  /* As statics closes a written signature: its names resolved first. */
  let close = (ctx, ty) => Typ.close(ctx, Typ.resolve_vars(ctx, ty));
  let sg = items => close(base_ctx, F.Typ.sig_(items));
  let ti = F.Typ.int();
  let tu = F.Typ.unknown(Internal);
  let tv = F.Typ.var;
  let path = (m, t) => F.Typ.prod_projection(F.Typ.var(m), F.Typ.label(t));
  let abstract_sig = sg([sa("T"), sv("x", tv("T"))]);
  let manifest_sig = sg([st("T", ti), sv("x", tv("T"))]);
  let var_entry = (name, typ) =>
    Ctx.VarEntry({
      name: TyVar.of_written(name),
      id: Id.invalid,
      typ,
      custom_statics: None,
    });
  /* M is sealed, N is transparent, S is a signature alias. */
  let ctx =
    base_ctx
    |> Ctx.extend(_, var_entry("M", abstract_sig))
    |> Ctx.extend(_, var_entry("N", manifest_sig))
    |> Ctx.extend_alias(_, TyVar.of_written("S"), Id.invalid, abstract_sig);
  let opt_typ = option(typ);
  let meet = (a, b) => Typ.meet(ctx, a, b);
  let coercion = (to_, from) => Typ.coercion(ctx, ~from, ~to_);
  (
    "Typ.SigPaths",
    [
      test_case("abstract members meet exactly", `Quick, () =>
        check(
          opt_typ,
          "same",
          Some(abstract_sig),
          meet(abstract_sig, abstract_sig),
        )
      ),
      test_case(
        "abstract and manifest members do not meet",
        `Quick,
        () => {
          check(
            opt_typ,
            "abstract/manifest",
            None,
            meet(abstract_sig, manifest_sig),
          );
          check(
            opt_typ,
            "manifest/abstract",
            None,
            meet(manifest_sig, abstract_sig),
          );
        },
      ),
      test_case(
        "a path meets itself and unknown only",
        `Quick,
        () => {
          check(
            opt_typ,
            "self",
            Some(path("M", "T")),
            meet(path("M", "T"), path("M", "T")),
          );
          check(
            opt_typ,
            "unknown",
            Some(path("M", "T")),
            meet(path("M", "T"), tu),
          );
          check(opt_typ, "int", None, meet(path("M", "T"), ti));
          check(
            opt_typ,
            "other path",
            None,
            meet(path("M", "T"), path("N", "T")),
          );
          check(
            opt_typ,
            "manifest path reduces",
            Some(ti),
            meet(path("N", "T"), ti),
          );
        },
      ),
      test_case(
        "weak head normalization of paths",
        `Quick,
        () => {
          check(
            typ,
            "abstract member is stuck",
            path("M", "T"),
            Typ.weak_head_normalize(ctx, path("M", "T")),
          );
          check(
            typ,
            "manifest member reduces",
            ti,
            Typ.weak_head_normalize(ctx, path("N", "T")),
          );
          check(
            typ,
            "alias route has no path to name the member",
            tu,
            Typ.weak_head_normalize(ctx, path("S", "T")),
          );
        },
      ),
      test_case(
        "a member read through a path is typed by the path",
        `Quick,
        () => {
          let s =
            switch (Typ.term_of(abstract_sig)) {
            | Sig(s) => s
            | _ => failwith("a signature")
            };
          let x = (~self=?, ()) =>
            Sig.find_value(Typ.sig_members(~self?, s), "x");
          check(
            opt_typ,
            "through M",
            Some(path("M", "T")),
            x(~self=tv("M"), ()),
          );
          check(opt_typ, "no path", Some(tu), x());
        },
      ),
      test_case(
        "sealing at a coercion site",
        `Quick,
        () => {
          check(
            opt_typ,
            "manifest fits abstract",
            Some(abstract_sig),
            coercion(abstract_sig, manifest_sig),
          );
          check(
            opt_typ,
            "abstract does not fit manifest",
            None,
            coercion(manifest_sig, abstract_sig),
          );
          check(
            opt_typ,
            "abstract fits abstract",
            Some(abstract_sig),
            coercion(abstract_sig, abstract_sig),
          );
        },
      ),
      test_case("normalize keeps abstract members", `Quick, () =>
        check(
          typ,
          "normalized",
          abstract_sig,
          Typ.normalize(ctx, abstract_sig),
        )
      ),
      test_case(
        "sibling paths survive normalize and meet",
        `Quick,
        () => {
          let inner =
            F.Sig.sig_module(F.MPat.asc(F.MPat.var("Inner"), abstract_sig));
          let s = sg([inner, sv("y", path("Inner", "T"))]);
          check(typ, "normalized", s, Typ.normalize(ctx, s));
          check(opt_typ, "met", Some(s), Typ.meet(ctx, s, s));
          check(
            opt_typ,
            "distinct roots do not meet",
            None,
            Typ.meet(
              ctx,
              s,
              close(ctx, F.Typ.sig_([inner, sv("y", path("M", "T"))])),
            ),
          );
        },
      ),
      test_case("pretty printing", `Quick, () =>
        check(
          string,
          "printed",
          "{ type T; let x : T }",
          Typ.pretty_print(abstract_sig),
        )
      ),
    ],
  );
};

/* Avoidance: a path rooted at a binder that goes out of scope is reduced,
   then, if still abstract, named by an enclosing signature member or
   replaced by `?`. */
let avoid_tests = {
  module F = IdTagged.FreshGrammar;
  let base_ctx = Builtins.ctx_init(None);
  let sv = (x, ty) => F.Sig.sig_let(F.Pat.asc(F.Pat.var(x), ty));
  let st = (t, ty) => F.Sig.sig_type(F.TPat.var(t), ty);
  let sa = t => F.Sig.sig_type_abstract(F.TPat.var(t));
  /* As statics closes a written signature: its names resolved first. */
  let close = (ctx, ty) => Typ.close(ctx, Typ.resolve_vars(ctx, ty));
  let sg = items => close(base_ctx, F.Typ.sig_(items));
  let ti = F.Typ.int();
  let tv = F.Typ.var;
  let path = (m, t) => F.Typ.prod_projection(F.Typ.var(m), F.Typ.label(t));
  let abstract_sig = sg([sa("T"), sv("x", tv("T"))]);
  let manifest_sig = sg([st("T", ti), sv("x", tv("T"))]);
  let var_entry = (name, typ) =>
    Ctx.VarEntry({
      name: TyVar.of_written(name),
      id: Id.invalid,
      typ,
      custom_statics: None,
    });
  let ctx =
    base_ctx
    |> Ctx.extend(_, var_entry("M", abstract_sig))
    |> Ctx.extend(_, var_entry("N", manifest_sig));
  let site = Id.mk_str("avoid-tests");
  let avoid = (escaping, ty) =>
    Typ.avoid(
      ctx,
      ~escape_to=EscapesAt(site),
      ~escaping=List.map(~f=TyVar.of_written, escaping),
      ty,
    );
  /* A signature mentioning M or N is closed where they are bound. */
  let sgc = items => close(ctx, F.Typ.sig_(items));
  (
    "Typ.Avoid",
    [
      test_case(
        "identity without escaping paths",
        `Quick,
        () => {
          check(typ, "int", ti, avoid(["M"], ti));
          check(
            typ,
            "other root",
            path("M", "T"),
            avoid(["N"], path("M", "T")),
          );
          check(
            typ,
            "abstract signature",
            abstract_sig,
            avoid(["M"], abstract_sig),
          );
        },
      ),
      test_case(
        "an escaping abstract path becomes an escaped abstract type",
        `Quick,
        () => {
          let esc = F.Typ.escaped("M.T");
          check(typ, "bare", esc, avoid(["M"], path("M", "T")));
          check(
            typ,
            "nested",
            F.Typ.arrow(esc, ti),
            avoid(["M"], F.Typ.arrow(path("M", "T"), ti)),
          );
        },
      ),
      test_case("an escaping manifest path reduces", `Quick, () =>
        check(typ, "reduced", ti, avoid(["N"], path("N", "T")))
      ),
      test_case(
        "a member defined as an escaping path becomes abstract",
        `Quick,
        () => {
          check(
            typ,
            "strengthened signature",
            abstract_sig,
            avoid(
              ["M"],
              sgc([st("T", path("M", "T")), sv("x", tv("T"))]),
            ),
          );
          check(
            typ,
            "later mentions use the member",
            sgc([sa("V"), sv("w", tv("V"))]),
            avoid(
              ["M"],
              sgc([st("V", path("M", "T")), sv("w", path("M", "T"))]),
            ),
          );
        },
      ),
      test_case("path roots", `Quick, () =>
        check(
          list(string),
          "roots",
          ["M", "N"],
          Typ.path_roots(
            F.Typ.arrow(
              path("M", "T"),
              F.Typ.sig_([sv("x", path("N", "U"))]),
            ),
          ),
        )
      ),
    ],
  );
};

/* An escaped abstract type: what avoidance leaves where a path outlived the
   binder it was rooted at. Its identity is its id, it is consistent with `?`
   and with itself and with nothing else, and it is closed. */
let escaped_tests = {
  module F = IdTagged.FreshGrammar;
  let ctx = Builtins.ctx_init(None);
  let esc = (~id, label) => F.Typ.escaped(~id, label);
  let a = esc(~id=Id.mk_str("a"), "m.T");
  let a' = esc(~id=Id.mk_str("a"), "m.T");
  let b = esc(~id=Id.mk_str("b"), "m.T");
  let ti = F.Typ.int();
  let tu = F.Typ.unknown(Internal);
  let meet = (t1, t2) => Typ.meet(ctx, t1, t2);
  let coercion = (~to_, ~from) => Typ.coercion(ctx, ~from, ~to_);
  let opt_typ = option(typ);
  (
    "Typ.Escaped",
    [
      test_case(
        "consistent with itself",
        `Quick,
        () => {
          check(opt_typ, "same id", Some(a), meet(a, a'));
          check(opt_typ, "idempotent", Some(a), meet(a, a));
        },
      ),
      test_case(
        "inconsistent with a different escape of the same path",
        `Quick,
        () => {
          check(opt_typ, "different ids", None, meet(a, b));
          check(opt_typ, "symmetric", None, meet(b, a));
        },
      ),
      test_case(
        "inconsistent with everything concrete",
        `Quick,
        () => {
          check(opt_typ, "int", None, meet(a, ti));
          check(opt_typ, "int flipped", None, meet(ti, a));
          check(
            opt_typ,
            "at an analysis position",
            None,
            coercion(~to_=ti, ~from=a),
          );
          check(
            opt_typ,
            "analysis flipped",
            None,
            coercion(~to_=a, ~from=ti),
          );
        },
      ),
      test_case(
        "consistent with unknown, which it refines",
        `Quick,
        () => {
          check(opt_typ, "unknown on the right", Some(a), meet(a, tu));
          check(opt_typ, "unknown on the left", Some(a), meet(tu, a));
          check(
            opt_typ,
            "analyzed against unknown",
            Some(a),
            coercion(~to_=tu, ~from=a),
          );
        },
      ),
      test_case(
        "closed: it names no binder",
        `Quick,
        () => {
          check(list(string), "no path roots", [], Typ.path_roots(a));
          check(list(string), "no free variables", [], free_vars(a));
          check(
            list(string),
            "nor inside an arrow",
            [],
            Typ.path_roots(F.Typ.arrow(a, b)),
          );
        },
      ),
      test_case(
        "normalization and avoidance leave it alone",
        `Quick,
        () => {
          check(typ, "normalize", a, Typ.normalize(ctx, a));
          check(typ, "whnf", a, Typ.weak_head_normalize(ctx, a));
          check(
            typ,
            "avoid",
            a,
            Typ.avoid(
              ctx,
              ~escape_to=EscapesAt(Id.mk_str("s")),
              ~escaping=[TyVar.of_written("m")],
              a,
            ),
          );
        },
      ),
      test_case("prints as the path it came from, plus a tag", `Quick, () =>
        check(
          bool,
          "printed",
          true,
          String.is_prefix(Typ.pretty_print(a), ~prefix="m.T~"),
        )
      ),
      test_case(
        "freshening derives a new identity per site, stable per site",
        `Quick,
        () => {
          let site1 = Id.mk_str("site1");
          let site2 = Id.mk_str("site2");
          let f1 = Typ.freshen_escaped(~site=site1, a);
          let f2 = Typ.freshen_escaped(~site=site2, a);
          check(opt_typ, "not the original", None, meet(a, f1));
          check(opt_typ, "not another site", None, meet(f1, f2));
          check(
            opt_typ,
            "stable for the same site",
            Some(f1),
            meet(f1, Typ.freshen_escaped(~site=site1, a)),
          );
          check(
            bool,
            "keeps its path",
            true,
            String.is_prefix(Typ.pretty_print(f1), ~prefix="m.T~"),
          );
          check(
            opt_typ,
            "reaches inside a type",
            None,
            meet(
              F.Typ.arrow(ti, a),
              Typ.freshen_escaped(~site=site1, F.Typ.arrow(ti, a)),
            ),
          );
        },
      ),
      test_case(
        "a hand-written escape matches by label",
        `Quick,
        () => {
          /* Id.invalid is the wildcard a test writes, since real ids come from
             the term whose scope closed. */
          let any = F.Typ.escaped("m.T");
          check(
            opt_typ,
            "matches an id-carrying escape",
            Some(any),
            meet(any, a),
          );
          check(
            opt_typ,
            "but not a different label",
            None,
            meet(F.Typ.escaped("m.U"), a),
          );
        },
      ),
    ],
  );
};

/* Implicit module binders: `implicit S : SIG` as a component of an arrow
   domain binds S in the later components and in the codomain. */
let implicit_tests = {
  module F = IdTagged.FreshGrammar;
  let sv = (x, ty) => F.Sig.sig_let(F.Pat.asc(F.Pat.var(x), ty));
  let st = (t, ty) => F.Sig.sig_type(F.TPat.var(t), ty);
  let sa = t => F.Sig.sig_type_abstract(F.TPat.var(t));
  let sg = items => F.Typ.sig_(items);
  let ti = F.Typ.int();
  let tv = F.Typ.var;
  let path = (m, t) => F.Typ.prod_projection(F.Typ.var(m), F.Typ.label(t));
  let imp = (s, sig_) => F.Typ.implicit_(F.MPat.asc(F.MPat.var(s), sig_));
  let abstract_sig = sg([sa("T")]);
  /* (implicit s : { type T }, s.T) -> s.T */
  let shower = s =>
    F.Typ.arrow(
      F.Typ.prod([imp(s, abstract_sig), path(s, "T")]),
      path(s, "T"),
    );
  let ctx = Builtins.ctx_init(None);
  let ctx_x = Ctx.extend_alias(ctx, TyVar.of_written("X"), Id.invalid, ti);
  (
    "Typ.Implicit",
    [
      test_case("meet renames the right binder to the left", `Quick, () =>
        check(
          option(typ),
          "S vs R",
          Some(shower("S")),
          Typ.meet(ctx, shower("S"), shower("R")),
        )
      ),
      test_case("meet rejects differing implicit positions", `Quick, () =>
        check(
          option(typ),
          "positions",
          None,
          Typ.meet(
            ctx,
            F.Typ.arrow(F.Typ.prod([imp("S", abstract_sig), ti]), ti),
            F.Typ.arrow(F.Typ.prod([ti, imp("S", abstract_sig)]), ti),
          ),
        )
      ),
      test_case(
        "an implicit component meets a plain type as its signature", `Quick, () =>
        check(
          option(typ),
          "sig",
          Some(sg([sv("x", ti)])),
          Typ.meet(ctx, imp("S", sg([sv("x", ti)])), sg([sv("x", ti)])),
        )
      ),
      test_case(
        "coercion: function types with implicit binders match exactly",
        `Quick,
        () => {
          /* No contravariance: a function taking a narrower binder is not
             coerced to a wider expectation, nor the reverse; only equal
             binder signatures fit (eta-expand to adapt). */
          let wide =
            F.Typ.arrow(imp("S", sg([sv("x", ti), sv("y", ti)])), ti);
          let narrow = F.Typ.arrow(imp("S", sg([sv("x", ti)])), ti);
          check(
            option(typ),
            "narrow does not fit wide",
            None,
            Typ.coercion(ctx, ~from=narrow, ~to_=wide),
          );
          check(
            option(typ),
            "wide does not fit narrow",
            None,
            Typ.coercion(ctx, ~from=wide, ~to_=narrow),
          );
          check(
            option(typ),
            "equal fits",
            Some(narrow),
            Typ.coercion(ctx, ~from=narrow, ~to_=narrow),
          );
        },
      ),
      test_case(
        "normalize resolves a manifest member through the binder", `Quick, () =>
        check(
          typ,
          "S.T becomes Int",
          F.Typ.arrow(F.Typ.prod([imp("S", sg([st("T", ti)])), ti]), ti),
          Typ.normalize(
            ctx_x,
            F.Typ.arrow(
              F.Typ.prod([
                imp("S", sg([st("T", tv("X"))])),
                path("S", "T"),
              ]),
              path("S", "T"),
            ),
          ),
        )
      ),
      test_case(
        "a module substitution renames a root and stops at a shadowing binder",
        `Quick,
        () =>
        check(
          typ,
          "renamed",
          F.Typ.arrow(path("M", "T"), shower("S")),
          Typ.subst(
            ~binder=`Var,
            F.Typ.var("M"),
            F.TPat.var("S"),
            F.Typ.arrow(path("S", "T"), shower("S")),
          ),
        )
      ),
      test_case(
        "avoid keeps a path rooted at the arrow's own binder", `Quick, () =>
        check(
          typ,
          "kept",
          shower("S"),
          Typ.avoid(
            ctx,
            ~escape_to=EscapesAt(Id.mk_str("implicit-tests")),
            ~escaping=[TyVar.of_written("S")],
            shower("S"),
          ),
        )
      ),
      test_case(
        "path_roots and free_vars do not report the binder",
        `Quick,
        () => {
          check(list(string), "roots", [], Typ.path_roots(shower("S")));
          check(list(string), "free", [], free_vars(shower("S")));
        },
      ),
      test_case("pretty_print", `Quick, () =>
        check(
          string,
          "printed",
          "(implicit S : { type T }) -> S.T",
          Typ.pretty_print(
            F.Typ.arrow(imp("S", abstract_sig), path("S", "T")),
          ),
        )
      ),
    ],
  );
};

/* `type x = x.a in ?` once aborted the whole analysis when the projection
   was handed back to the walk that expanded it. A cyclic alias has no weak
   head normal form, so the type comes back stuck; the QCheck property only
   catches this on seeds that happen to generate one. */
let cyclic_alias_tests = {
  module F = IdTagged.FreshGrammar;
  let cyclic =
    F.Typ.rec_(
      F.TPat.var("x"),
      F.Typ.prod_projection(F.Typ.var("x"), F.Typ.label("a")),
    );
  let ctx =
    Builtins.ctx_init(None)
    |> Ctx.extend_alias(_, TyVar.of_written("x"), Id.invalid, cyclic);
  (
    "Typ.CyclicAlias",
    [
      test_case(
        "a cyclic alias normalizes to a stuck type instead of crashing",
        `Quick,
        () =>
        check(
          typ,
          "type x = x.a is stuck",
          cyclic,
          Typ.weak_head_normalize(ctx, F.Typ.var("x")),
        )
      ),
    ],
  );
};

let meet_rec_binder_tests = {
  module F = TyVar_Util.Resolved;
  let ctx = Builtins.ctx_init(None);
  let rec_ = (x, body) => F.Typ.rec_(F.TPat.var(x), body(F.Typ.var(x)));
  let poly = (x, body) => F.Typ.poly(F.TPat.var(x), body(F.Typ.var(x)));
  let case = (name, ty1, ty2, expected) =>
    test_case(name, `Quick, () =>
      check(option(typ), name, expected, Typ.meet(ctx, ty1, ty2))
    );
  /* With `x` and `b` aliases of Int, a free `x` or `b` is Int, and must not
     become the other type's bound variable; nor must the `b` that `is_b`
     is an alias of, when `is_b` is read under a binder named `b`. Each pair
     is met both ways. */
  let binder_capture_cases = {
    /* As statics binds an alias: named by its site, its definition read
       where the earlier aliases are in scope. */
    let alias = (ctx, name, ty) => {
      let id = Id.mk();
      Ctx.extend_alias(
        ctx,
        TyVar.at(name, Binder(id)),
        id,
        Typ.resolve_vars(ctx, ty),
      );
    };
    let ctx =
      List.fold_left(["x", "b"], ~init=ctx, ~f=(ctx, name) =>
        alias(ctx, name, F.Typ.int())
      )
      |> alias(_, "is_b", F.Typ.var("b"));
    let consistent = (name, ty1, ty2, expected) =>
      test_case(
        name,
        `Quick,
        () => {
          let ty1 = Typ.resolve_vars(ctx, ty1);
          let ty2 = Typ.resolve_vars(ctx, ty2);
          List.iter([(ty1, ty2), (ty2, ty1)], ~f=((ty1, ty2)) =>
            check(
              bool,
              name,
              expected,
              Option.is_some(Typ.meet(ctx, ty1, ty2)),
            )
          );
        },
      );
    let hole_rec = body => F.Typ.rec_(F.TPat.empty_hole(), body);
    [
      consistent(
        "a name free beside a hole binder is not the other's bound variable",
        rec_("x", x => F.Typ.prod([x, F.Typ.int()])),
        hole_rec(F.Typ.prod([F.Typ.var("x"), F.Typ.int()])),
        false,
      ),
      consistent(
        "renaming to the other binder captures no free name",
        rec_("b", b => F.Typ.prod([b, b])),
        rec_("a", a => F.Typ.prod([a, F.Typ.var("b")])),
        false,
      ),
      consistent(
        "a free name meets what it stands for",
        rec_("b", b => F.Typ.prod([b, F.Typ.int()])),
        rec_("a", a => F.Typ.prod([a, F.Typ.var("b")])),
        true,
      ),
      consistent(
        "a polymorphic identity is not a function returning a free name",
        poly("b", b => F.Typ.arrow(b, b)),
        poly("a", a => F.Typ.arrow(a, F.Typ.var("b"))),
        false,
      ),
      consistent(
        "a name free beside a hole type binder is not the other's bound variable",
        poly("x", x => F.Typ.prod([x, F.Typ.int()])),
        F.Typ.poly(
          F.TPat.empty_hole(),
          F.Typ.prod([F.Typ.var("x"), F.Typ.int()]),
        ),
        false,
      ),
      consistent(
        "an alias of a binder's name is not that binder's variable",
        poly("b", b => F.Typ.arrow(b, b)),
        poly("a", a => F.Typ.arrow(a, F.Typ.var("is_b"))),
        false,
      ),
      consistent(
        "an alias of a binder's name is still its definition under the binder",
        rec_("b", b => F.Typ.prod([b, F.Typ.int()])),
        rec_("a", a => F.Typ.prod([a, F.Typ.var("is_b")])),
        true,
      ),
      consistent(
        "an alias of the name both binders share is neither's variable",
        poly("b", b => F.Typ.arrow(b, b)),
        poly("b", b => F.Typ.arrow(b, F.Typ.var("is_b"))),
        false,
      ),
      consistent(
        "a polymorphic type meets a hole type binder over an unknown body",
        poly("a", a => F.Typ.arrow(a, a)),
        F.Typ.poly(F.TPat.empty_hole(), F.Typ.unknown(Internal)),
        true,
      ),
    ];
  };
  (
    "Typ.meet on recursive and polymorphic types",
    [
      case(
        "differently named binders are the same variable",
        rec_("a", a => F.Typ.prod([a, F.Typ.int()])),
        rec_("b", b => F.Typ.prod([b, F.Typ.int()])),
        Some(rec_("a", a => F.Typ.prod([a, F.Typ.int()]))),
      ),
      case(
        "a recursive occurrence is not a hole",
        rec_("a", a => F.Typ.prod([a, F.Typ.int()])),
        rec_("b", _ => F.Typ.prod([F.Typ.bool(), F.Typ.int()])),
        None,
      ),
    ]
    @ binder_capture_cases,
  );
};

let alias_def =
  testable(
    Fmt.using(Typ.show_alias_def, Fmt.string),
    (a: Typ.alias_def, b: Typ.alias_def) =>
    switch (a, b) {
    | (Plain, Plain) => true
    | (Recursive(a), Recursive(b)) => Typ.fast_equal(a, b)
    | (Plain | Recursive(_), _) => false
    }
  );

let recursive_def_tests = {
  module F = TyVar_Util.Resolved;
  let int_and = ty => F.Typ.prod([F.Typ.int(), ty]);
  let case = (name, alias, def, expected) =>
    test_case(name, `Quick, () =>
      check(
        alias_def,
        name,
        expected,
        Typ.recursive_def(F.TPat.var(alias), def),
      )
    );
  (
    "Typ.recursive_def",
    [
      case(
        "a definition not mentioning the alias is plain",
        "T",
        int_and(F.Typ.int()),
        Typ.Plain,
      ),
      case(
        "a definition mentioning the alias is recursive, as written",
        "T",
        int_and(F.Typ.var("T")),
        Typ.Recursive(
          F.Typ.rec_(F.TPat.var("T"), int_and(F.Typ.var("T"))),
        ),
      ),
      case(
        "a definition mentioning the alias only through a projection is recursive, as written",
        "M",
        F.Typ.prod([
          F.Typ.tup_label(
            F.Typ.label("T"),
            F.Typ.prod_projection(F.Typ.var("M"), F.Typ.label("T")),
          ),
        ]),
        Typ.Recursive(
          F.Typ.rec_(
            F.TPat.var("M"),
            F.Typ.prod([
              F.Typ.tup_label(
                F.Typ.label("T"),
                F.Typ.prod_projection(F.Typ.var("M"), F.Typ.label("T")),
              ),
            ]),
          ),
        ),
      ),
      case(
        "the alias alone is the non-contractive recursive type",
        "T",
        F.Typ.var("T"),
        Typ.Recursive(F.Typ.rec_(F.TPat.var("T"), F.Typ.var("T"))),
      ),
      case(
        "the alias in parentheses is the non-contractive recursive type",
        "T",
        F.Typ.parens(F.Typ.var("T")),
        Typ.Recursive(F.Typ.rec_(F.TPat.var("T"), F.Typ.var("T"))),
      ),
      test_case(
        "the recursive type is bound by the alias itself",
        `Quick,
        () => {
          let alias = F.TPat.var("T");
          let loop =
            switch (Typ.recursive_def(alias, F.Typ.var("T"))) {
            | Recursive(ty) => Typ.non_contractive(ty)
            | Plain => None
            };
          check(
            option(testable_id),
            "the loop's binder is the alias's",
            Some(TPat.rep_id(alias)),
            Option.map(loop, ~f=TPat.rep_id),
          );
        },
      ),
    ],
  );
};

let unroll_tests = {
  module F = TyVar_Util.Resolved;
  let x = F.TPat.var("x");
  let y = F.TPat.var("y");
  let int_list = F.Typ.rec_(x, F.Typ.prod([F.Typ.int(), F.Typ.var("x")]));
  let case = (name, expected, ty) =>
    test_case(name, `Quick, () =>
      check(option(typ), name, expected, Typ.unroll(ty))
    );
  (
    "Typ.unroll",
    [
      case(
        "a productive type unrolls one level",
        Some(F.Typ.prod([F.Typ.int(), int_list])),
        int_list,
      ),
      case(
        "a self-loop has no unrolling",
        None,
        F.Typ.rec_(x, F.Typ.var("x")),
      ),
      case(
        "binders around a self-loop have no unrolling",
        None,
        F.Typ.rec_(x, F.Typ.rec_(y, F.Typ.var("x"))),
      ),
      case(
        "a self-loop in parentheses has no unrolling",
        None,
        F.Typ.rec_(x, F.Typ.parens(F.Typ.var("x"))),
      ),
      case(
        "a self-loop under a binder with a hole has no unrolling",
        None,
        F.Typ.rec_(x, F.Typ.rec_(F.TPat.empty_hole(), F.Typ.var("x"))),
      ),
      case(
        "a self-loop under a projector has no unrolling",
        None,
        F.Typ.rec_(
          x,
          F.Typ.projector(
            {
              kind: Fold,
              model: "",
            },
            F.Typ.var("x"),
          ),
        ),
      ),
      case(
        "a self-loop under a non-label has no unrolling",
        None,
        F.Typ.rec_(
          x,
          F.Typ.tup_label(F.Typ.explicit_non_label(), F.Typ.var("x")),
        ),
      ),
      {
        /* each binder stands for the type it binds: the outer for the
           whole, the inner for the outer's body at the whole */
        let whole =
          F.Typ.rec_(
            x,
            F.Typ.rec_(y, F.Typ.prod([F.Typ.var("x"), F.Typ.var("y")])),
          );
        case(
          "nested binders unroll to the first non-Rec head",
          Some(
            F.Typ.prod([
              whole,
              F.Typ.rec_(y, F.Typ.prod([whole, F.Typ.var("y")])),
            ]),
          ),
          whole,
        );
      },
      {
        let whole =
          F.Typ.rec_(
            x,
            F.Typ.rec_(
              F.TPat.empty_hole(),
              F.Typ.prod([F.Typ.int(), F.Typ.var("x")]),
            ),
          );
        case(
          "a binder with a hole unrolls to its body",
          Some(F.Typ.prod([F.Typ.int(), whole])),
          whole,
        );
      },
      case(
        "a non-recursive type is unchanged",
        Some(F.Typ.int()),
        F.Typ.int(),
      ),
    ],
  );
};

let meet_rec_tests = {
  module F = TyVar_Util.Resolved;
  let ctx = Builtins.ctx_init(None);
  let t = F.TPat.var("T");
  let unknown = () => F.Typ.unknown(Internal);
  let rec_prod = F.Typ.rec_(t, F.Typ.prod([F.Typ.var("T"), F.Typ.int()]));
  let rec_prod_with_unknown =
    F.Typ.rec_(t, F.Typ.prod([unknown(), F.Typ.var("T")]));
  let case = (name, ctx, ty1, ty2, expected) =>
    test_case(name, `Quick, () =>
      check(option(typ), name, expected, Typ.meet(ctx, ty1, ty2))
    );
  (
    "Typ.meet through recursive types",
    [
      case(
        "a recursive type meets the shape of its unrolling as itself",
        ctx,
        rec_prod,
        F.Typ.prod([unknown(), F.Typ.int()]),
        Some(rec_prod),
      ),
      case(
        "on either side",
        ctx,
        F.Typ.prod([unknown(), F.Typ.int()]),
        rec_prod,
        Some(rec_prod),
      ),
      case(
        "a more precise other side gives the meet of the unrolling",
        ctx,
        rec_prod_with_unknown,
        F.Typ.prod([F.Typ.int(), unknown()]),
        Some(F.Typ.prod([F.Typ.int(), rec_prod_with_unknown])),
      ),
      case(
        "a shape the unrolling does not have meets nothing",
        ctx,
        rec_prod,
        F.Typ.bool(),
        None,
      ),
      case(
        "a self-loop meets nothing",
        ctx,
        F.Typ.rec_(F.TPat.var("x"), F.Typ.var("x")),
        F.Typ.int(),
        None,
      ),
      case(
        "through the alias name",
        Ctx.extend_alias(ctx, TyVar.of_written("T"), Id.invalid, rec_prod),
        F.Typ.var("T"),
        F.Typ.prod([unknown(), F.Typ.int()]),
        Some(F.Typ.var("T")),
      ),
    ],
  );
};

/* Pairs that regenerate themselves when unrolled: the comparison must come
   back to a pair it has seen and stop there. */
let meet_out_of_phase_tests = {
  module F = TyVar_Util.Resolved;
  let ctx = Builtins.ctx_init(None);
  let b = F.TPat.var("b");
  /* rec b -> Int -> Int -> b */
  let two_step =
    F.Typ.rec_(
      b,
      F.Typ.arrow(F.Typ.int(), F.Typ.arrow(F.Typ.int(), F.Typ.var("b"))),
    );
  let consistent = (name, ty1, ty2, expected) =>
    test_case(name, `Quick, () =>
      check(bool, name, expected, Option.is_some(Typ.meet(ctx, ty1, ty2)))
    );
  (
    "Typ.meet on out-of-phase recursive types",
    [
      consistent(
        "a recursive type against its other phase is consistent",
        two_step,
        F.Typ.arrow(F.Typ.int(), two_step),
        true,
      ),
      consistent(
        "on either side",
        F.Typ.arrow(F.Typ.int(), two_step),
        two_step,
        true,
      ),
      consistent(
        "a mismatch in the other phase is found",
        two_step,
        F.Typ.arrow(F.Typ.bool(), two_step),
        false,
      ),
    ],
  );
};

/* A type's own binders (rec, poly) are referred to by number where
   statics holds the type. */
let own_binder_tests = {
  module W = IdTagged.FreshGrammar;
  let resolve = Typ.resolve_vars(Ctx.empty);
  /* What each type variable in [ty] is: the number of the binder of [ty]
     it refers to, or None for a name. Each in the order it is written. */
  let indices = (ty: Typ.t): list(option(int)) => {
    let found = ref([]);
    let _ =
      Typ.map_term(
        ~f_typ=
          (continue, ty) =>
            switch (ty.term) {
            | Var(x) =>
              found := [TyVar.index(x), ...found^];
              ty;
            | _ => continue(ty)
            },
        ty,
      );
    List.rev(found^);
  };
  let a = W.TPat.var("a");
  let b = W.TPat.var("b");
  let t = W.TPat.var("T");
  let pair = (x, y) => W.Typ.prod([W.Typ.var(x), W.Typ.var(y)]);
  let int_list =
    W.Typ.rec_(W.TPat.var("L"), W.Typ.prod([W.Typ.int(), W.Typ.var("L")]));
  let body = (ty: Typ.t): Typ.t =>
    switch (ty.term) {
    | Poly(_, body)
    | Rec(_, body) => body
    | _ => fail("expected a type that binds")
    };
  (
    "Typ own binders",
    [
      test_case(
        "Typ.named keeps an outer reference under an unused binder of its name",
        `Quick,
        () => {
          let outer = W.TPat.var("T");
          let use = Typ.fresh(Var(TyVar.bound("T", 1)));
          let ty = W.Typ.poly(outer, W.Typ.poly(W.TPat.var("T"), use));
          check(
            bool,
            "the occurrence still refers to the outer binder",
            true,
            Typ.fast_equal(
              Typ.named(ty),
              W.Typ.poly(
                outer,
                W.Typ.poly(W.TPat.var("U"), W.Typ.var("T")),
              ),
            ),
          );
          let (_, shown) = Typ.show_vars_in([ty], ty);
          let shown = Id.Map.find(shown, Typ.rep_id(use));
          check(
            option(testable_id),
            "display links to the outer binder",
            Some(TPat.rep_id(outer)),
            Option.bind(shown, ~f=(v: Typ.shown_var) => v.site),
          );
          check(
            bool,
            "the shadowed occurrence is tagged",
            true,
            Option.exists(shown, ~f=(v: Typ.shown_var) =>
              Option.is_some(v.tag)
            ),
          );
        },
      ),
      test_case(
        "a reference counts the binders between it and its own", `Quick, () =>
        check(
          list(option(int)),
          "poly a -> poly b -> (a, b, c)",
          [Some(1), Some(0), None],
          indices(
            resolve(
              W.Typ.poly(
                a,
                W.Typ.poly(
                  b,
                  W.Typ.prod([
                    W.Typ.var("a"),
                    W.Typ.var("b"),
                    W.Typ.var("c"),
                  ]),
                ),
              ),
            ),
          ),
        )
      ),
      test_case("the nearest binder of a name is the one it means", `Quick, () =>
        check(
          list(option(int)),
          "rec T -> (T, rec T -> T)",
          [Some(0), Some(0)],
          indices(
            resolve(
              W.Typ.rec_(
                t,
                W.Typ.prod([
                  W.Typ.var("T"),
                  W.Typ.rec_(t, W.Typ.var("T")),
                ]),
              ),
            ),
          ),
        )
      ),
      test_case(
        "a signature member written nearer than a binder is what its name means",
        `Quick,
        () =>
        check(
          list(option(int)),
          "rec T -> {type T = Int; let x : (T, rec T -> T)}",
          [None, Some(0)],
          indices(
            resolve(
              W.Typ.rec_(
                t,
                W.Typ.sig_([
                  W.Sig.sig_type(t, W.Typ.int()),
                  W.Sig.sig_let(
                    W.Pat.asc(
                      W.Pat.var("x"),
                      W.Typ.prod([
                        W.Typ.var("T"),
                        W.Typ.rec_(t, W.Typ.var("T")),
                      ]),
                    ),
                  ),
                ]),
              ),
            ),
          ),
        )
      ),
      test_case(
        "a binder in scope where a type is resolved does not capture a name in it",
        `Quick,
        () => {
          let id = Id.mk();
          let outer = TyVar.at("T", Binder(id));
          let ctx =
            Ctx.extend_tvar(
              Ctx.empty,
              {
                name: outer,
                id,
                kind: Abstract,
              },
            );
          check(
            list(option(int)),
            "(T, rec T -> T)",
            [None, Some(0)],
            indices(
              Typ.resolve_vars(
                ctx,
                W.Typ.prod([
                  W.Typ.var("T"),
                  W.Typ.rec_(t, W.Typ.var("T")),
                ]),
              ),
            ),
          );
        },
      ),
      test_case(
        "open_with puts the argument for the binder under the binders between",
        `Quick,
        () =>
        check(
          typ,
          "poly b -> (rec L -> (Int, L), b)",
          resolve(W.Typ.poly(b, W.Typ.prod([int_list, W.Typ.var("b")]))),
          Typ.open_with(
            resolve(int_list),
            body(resolve(W.Typ.poly(a, W.Typ.poly(b, pair("a", "b"))))),
          ),
        )
      ),
      test_case(
        "an argument naming a variable as a binder under it does is not captured",
        `Quick,
        () => {
          let free_b = Typ.temp(Var(TyVar.at("b", Binder(Id.mk()))));
          check(
            list(option(int)),
            "poly b -> (b, b), the first the argument",
            [None, Some(0)],
            indices(
              Typ.open_with(
                free_b,
                body(
                  resolve(W.Typ.poly(a, W.Typ.poly(b, pair("a", "b")))),
                ),
              ),
            ),
          );
        },
      ),
      test_case(
        "close_over puts a variable's mentions under a binder, and open_with takes them out",
        `Quick,
        () => {
          let x = TyVar.at("x", Binder(Id.mk()));
          let var_x = Typ.temp(Var(x));
          let ty =
            Typ.temp(
              Prod([var_x, resolve(W.Typ.poly(b, W.Typ.var("b")))]),
            );
          let closed = Typ.close_over(x, Typ.temp(Poly(b, ty)));
          check(
            list(option(int)),
            "poly b -> (x, poly b -> b), under x's binder",
            [Some(1), Some(0)],
            indices(closed),
          );
          check(
            typ,
            "back",
            Typ.temp(Poly(b, ty)),
            Typ.open_with(var_x, closed),
          );
        },
      ),
      test_case(
        "types that differ only in what their binders are called meet as one",
        `Quick,
        () =>
        check(
          option(typ),
          "rec L -> (Int, L) and rec M -> (Int, M)",
          Some(resolve(int_list)),
          Typ.meet(
            Ctx.empty,
            resolve(int_list),
            resolve(
              W.Typ.rec_(
                W.TPat.var("M"),
                W.Typ.prod([W.Typ.int(), W.Typ.var("M")]),
              ),
            ),
          ),
        )
      ),
    ],
  );
};

/* A mention of a signature member is named by the site that declares the
   member where the signature enters statics. */
let member_site_tests = {
  module W = IdTagged.FreshGrammar;
  /* The site each type variable in [ty] is named by, in the order they are
     written; None for one named no site. */
  let sites = (ty: Typ.t): list(option(Id.t)) => {
    let found = ref([]);
    let _ =
      Typ.map_term(
        ~f_typ=
          (continue, ty) =>
            switch (ty.term) {
            | Var(x) =>
              let site =
                switch (TyVar.site(x)) {
                | Some(Binder(id)) => Some(id)
                | Some(Builtin | Opened(_))
                | None => None
                };
              found := [site, ...found^];
              ty;
            | _ => continue(ty)
            },
        ty,
      );
    List.rev(found^);
  };
  let member = (id, name, def) =>
    W.Sig.sig_type(
      IdTagged.mk_internal([id], Var(TyVar.of_written(name)): TPat.term),
      def,
    );
  let value = (x, ty) => W.Sig.sig_let(W.Pat.asc(W.Pat.var(x), ty));
  let t = () => W.Typ.var("T");
  let resolve = Typ.resolve_vars(Ctx.empty);
  let site = option(testable_id);
  (
    "Typ.resolve_vars on signature members",
    [
      test_case(
        "a mention after a type member is named by the member's site",
        `Quick,
        () => {
          let m = Id.mk();
          check(
            list(site),
            "{let a : T; type T = Int; let b : T}",
            [None, Some(m)],
            sites(
              resolve(
                W.Typ.sig_([
                  value("a", t()),
                  member(m, "T", W.Typ.int()),
                  value("b", t()),
                ]),
              ),
            ),
          );
        },
      ),
      test_case(
        "a type member is in scope in its own definition",
        `Quick,
        () => {
          let m = Id.mk();
          check(
            list(site),
            "{type T = (Int, T)}",
            [Some(m)],
            sites(
              resolve(
                W.Typ.sig_([
                  member(m, "T", W.Typ.prod([W.Typ.int(), t()])),
                ]),
              ),
            ),
          );
        },
      ),
      test_case(
        "a repeated member declares nothing, so its name goes on meaning the first",
        `Quick,
        () => {
          let (first, second) = (Id.mk(), Id.mk());
          check(
            list(site),
            "{type T = Int; type T = T; let x : T}",
            [Some(first), Some(first)],
            sites(
              resolve(
                W.Typ.sig_([
                  member(first, "T", W.Typ.int()),
                  member(second, "T", t()),
                  value("x", t()),
                ]),
              ),
            ),
          );
        },
      ),
      test_case(
        "a nested signature's member shadows an outer one from where it is declared",
        `Quick,
        () => {
          let (outer, inner) = (Id.mk(), Id.mk());
          check(
            list(site),
            "{type T = Int; let n : {let a : T; type T = Bool; let b : T}; let c : T}",
            [Some(outer), Some(inner), Some(outer)],
            sites(
              resolve(
                W.Typ.sig_([
                  member(outer, "T", W.Typ.int()),
                  value(
                    "n",
                    W.Typ.sig_([
                      value("a", t()),
                      member(inner, "T", W.Typ.bool()),
                      value("b", t()),
                    ]),
                  ),
                  value("c", t()),
                ]),
              ),
            ),
          );
        },
      ),
    ],
  );
};

/* Written types with a small name pool, so nested binders and signature
   members frequently shadow. Shrinking happens before resolution. */
let binder_property_tests = {
  module W = IdTagged.FreshGrammar;
  module Binding = {
    type t =
      | Own(int)
      | Free(TyVar.t)
      | Dangling(int);
    let equal = (a, b) =>
      switch (a, b) {
      | (Own(n), Own(m))
      | (Dangling(n), Dangling(m)) => Int.equal(n, m)
      | (Free(x), Free(y)) => TyVar.equal(x, y)
      | (Own(_) | Free(_) | Dangling(_), _) => false
      };
  };
  let value = (name, ty) => W.Sig.sig_let(W.Pat.asc(W.Pat.var(name), ty));
  let children = (ty: Typ.t): list(Typ.t) =>
    switch (ty.term) {
    | Poly(_, body)
    | Rec(_, body)
    | List(body)
    | ProdProjection(body, _) => [body]
    | Arrow(a, b) => [a, b]
    | Prod(tys) => tys
    | Sig(s) =>
      List.filter_map(Sig.items(s), ~f=item =>
        switch (Sig.member_of_item(item)) {
        | Some(Val(_, ty) | TypeManifest(_, ty)) => Some(ty)
        | Some(TypeAbstract(_))
        | None => None
        }
      )
    | TypeMember(_)
    | Escaped(_)
    | Implicit(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | ExplicitNonlabel
    | Label(_)
    | ProofOf(_)
    | Var(_)
    | Parens(_)
    | Projector(_)
    | Sum(_)
    | TupLabel(_)
    | ProdExtension(_) => []
    };
  let gen =
    QCheck.Gen.(
      sized_size(
        int_range(1, 9),
        fix((self, n) => {
          let name = oneofl(["T", "U", "M"]);
          let leaf =
            frequency([
              (4, map(W.Typ.var, name)),
              (
                1,
                map(
                  name =>
                    W.Typ.prod_projection(
                      W.Typ.var(name),
                      W.Typ.label("T"),
                    ),
                  name,
                ),
              ),
              (1, return(W.Typ.int())),
              (1, return(W.Typ.unknown(Hole(EmptyHole)))),
            ]);
          let pattern =
            frequency([
              (5, map(W.TPat.var, name)),
              (1, return(TPat.fresh(EmptyHole))),
            ]);
          n <= 0
            ? leaf
            : frequency([
                (2, leaf),
                (3, map2(W.Typ.poly, pattern, self(n - 1))),
                (2, map2(W.Typ.rec_, pattern, self(n - 1))),
                (2, map2(W.Typ.arrow, self(n / 2), self(n / 2))),
                (1, map(W.Typ.list, self(n - 1))),
                (
                  2,
                  map3(
                    (name, def, ty) =>
                      Typ.fresh(
                        Sig(
                          Open([
                            value("before", ty),
                            W.Sig.sig_type(W.TPat.var(name), def),
                            Sig.fresh(EmptyHole),
                            value("after", ty),
                            W.Sig.sig_module(
                              W.MPat.asc(
                                W.MPat.var("M"),
                                Typ.fresh(Sig(Open([value("x", ty)]))),
                              ),
                            ),
                          ]),
                        ),
                      ),
                    name,
                    self(n / 2),
                    self(n / 2),
                  ),
                ),
              ]);
        }),
      )
    );
  let rec shrink = (ty: Typ.t): list(Typ.t) => {
    let (_, rewrap) = Typ.unwrap(ty);
    let under =
      switch (ty.term) {
      | Poly(tp, body) =>
        List.map(shrink(body), ~f=body => rewrap(Poly(tp, body)))
      | Rec(tp, body) =>
        List.map(shrink(body), ~f=body => rewrap(Rec(tp, body)))
      | TypeMember(_)
      | Escaped(_)
      | Implicit(_)
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | ExplicitNonlabel
      | Label(_)
      | ProofOf(_)
      | Var(_)
      | Parens(_)
      | Projector(_)
      | Sum(_)
      | TupLabel(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | List(_)
      | Arrow(_)
      | Prod(_)
      | Sig(_) => []
      };
    children(ty) @ under;
  };
  let arbitrary =
    QCheck.make(
      ~print=QCheck_Util.show_core_typ,
      ~shrink=ty => QCheck.Iter.of_list(shrink(ty)),
      gen,
    );
  let ctx =
    List.fold(
      ["T", "U", "M"],
      ~init=Ctx.empty,
      ~f=(ctx, name) => {
        let tp = W.TPat.var(name);
        let (ctx, _, _) =
          Typ.bind_tvar(ctx, ~name=TyVar.of_written(name), tp, Abstract);
        ctx;
      },
    );
  let resolved = Typ.resolve_vars(ctx);
  let closed = ty => Typ.close(ctx, resolved(ty));
  /* Number binders in traversal order, independently of their names and
     node ids. A displayed occurrence must still refer to the same binder
     (or the same context variable) as its numeric original. Closed
     signatures have no sibling references and introduce no binders. */
  let bindings = (ty: Typ.t): list(Binding.t) => {
    let next = ref(0);
    let rec go = (bound, ty: Typ.t) =>
      switch (ty.term) {
      | Poly(tp, body)
      | Rec(tp, body) =>
        let n = next^;
        next := n + 1;
        go([(TPat.tyvar_of_utpat(tp), n), ...bound], body);
      | Var(x) => [
          switch (TyVar.index(x)) {
          | Some(n) =>
            switch (List.nth(bound, n)) {
            | Some((_, binder)) => Binding.Own(binder)
            | None => Dangling(n)
            }
          | None =>
            switch (
              List.find(bound, ~f=((name, _)) =>
                Option.equal(TyVar.equal, name, Some(x))
              )
            ) {
            | Some((_, binder)) => Own(binder)
            | None => Free(x)
            }
          },
        ]
      | TypeMember(_)
      | Escaped(_)
      | Implicit(_)
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | ExplicitNonlabel
      | Label(_)
      | ProofOf(_)
      | Parens(_)
      | Projector(_)
      | Sum(_)
      | TupLabel(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | List(_)
      | Arrow(_)
      | Prod(_)
      | Sig(_) => List.concat_map(children(ty), ~f=go(bound))
      };
    go([], ty);
  };
  let property = (name, holds) =>
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(~name, ~count=2000, arbitrary, holds),
    );
  (
    "Typ binding properties",
    [
      property(
        "resolve_vars is idempotent, including signature member sites", ty => {
        let ty = resolved(ty);
        Equality.syntactic.typ(ty, resolved(ty));
      }),
      property(
        "opening a closed-over context variable returns the original type", ty => {
        let x =
          switch (Typ.var_of(resolved(W.Typ.var("T")))) {
          | Some(x) => x
          | None => fail("expected a context variable")
          };
        let ty = Typ.temp(Prod([Typ.temp(Var(x)), closed(ty)]));
        Typ.fast_equal(
          ty,
          Typ.open_with(Typ.temp(Var(x)), Typ.close_over(x, ty)),
        );
      }),
      property(
        "open_binder enter and leave round-trip nested binder bodies", ty => {
        let ty = closed(W.Typ.poly(W.TPat.var("T"), ty));
        switch (ty.term) {
        | Poly(tp, body) =>
          let o = Typ.open_binder(ctx, tp);
          Typ.fast_equal(body, o.leave(o.enter(body)));
        | _ => false
        };
      }),
      property(
        "show_vars_in preserves every binding, including repeated type instances",
        ty => {
        let ty = closed(ty);
        let ty = Typ.temp(Prod([ty, ty]));
        let (shown, _) = Typ.show_vars_in(~ctx, [ty], ty);
        let describe = ty =>
          List.map(
            bindings(ty),
            ~f=
              fun
              | Binding.Own(n) => "own " ++ Int.to_string(n)
              | Free(x) => "free " ++ TyVar.show(x)
              | Dangling(n) => "dangling " ++ Int.to_string(n),
          )
          |> String.concat(~sep=", ");
        if (!List.equal(Binding.equal, bindings(ty), bindings(shown))) {
          QCheck.Test.fail_report(
            "before: " ++ describe(ty) ++ "\nafter: " ++ describe(shown),
          );
        };
        true;
      }),
    ],
  );
};

let tests = [
  binder_property_tests,
  own_binder_tests,
  member_site_tests,
  meet_tests,
  fun_in_tests,
  normalize_binder_tests,
  up_to_aliases_tests,
  meet_rec_binder_tests,
  meet_rec_tests,
  meet_out_of_phase_tests,
  fast_equal_tests,
  diff_tests,
  sig_tests,
  cyclic_path_tests,
  subst_tests,
  alias_cycle_tests,
  unshadow_tests,
  coercion_tests,
  sig_paths_tests,
  avoid_tests,
  escaped_tests,
  cyclic_alias_tests,
  written_apart_tests,
  show_vars_in_tests,
  recursive_def_tests,
  unroll_tests,
];
