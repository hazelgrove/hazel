open Alcotest;
open Language;

/* Types up to the names of their own binders. */
let typ = testable(Fmt.using(Typ.show, Fmt.string), Typ.fast_equal);

/* [Typ.free_vars] by written name, for types with no renamed variable. */
let free_vars = ty => List.map(~f=TyVar.written, Typ.free_vars(ty));

/* A meet can be one of the two as it is written, an extension too. */
let same_type =
  testable(
    Fmt.of_to_string(Typ.show),
    Typ.equal_up_to_aliases(Builtins.ctx_init(None)),
  );

let meet_tests = (
  "Typ.meet",
  IdTagged.FreshGrammar.Typ.[
    test_case(
      "Parenthesized holes are unlabeled product entries",
      `Quick,
      () => {
        let known = prod_entries([labeled("a", int()), Unlabeled(int())]);
        let plain = prod([unknown(Internal), int()]);
        let wrapped = prod([parens(unknown(Internal)), int()]);
        /* A bare hole may stand for a labeled entry. Parentheses constrain
           the hole to the type of an unlabeled entry instead. */
        check(
          option(typ),
          "bare hole meets labeled entry",
          Some(known),
          Typ.meet(Ctx.empty, plain, known),
        );
        check(
          option(typ),
          "labeled entry meets bare hole",
          Some(known),
          Typ.meet(Ctx.empty, known, plain),
        );
        check(
          option(typ),
          "parenthesized hole cannot acquire a label",
          None,
          Typ.meet(Ctx.empty, wrapped, known),
        );
        check(
          option(typ),
          "label cannot meet parenthesized hole",
          None,
          Typ.meet(Ctx.empty, known, wrapped),
        );
      },
    ),
    test_case(
      "A hole under a projector may stand for a labeled entry",
      `Quick,
      () => {
        let fold = t =>
          projector(
            {
              kind: Fold,
              model: "",
            },
            t,
          );
        let known = prod_entries([labeled("a", int()), Unlabeled(int())]);
        let folded = prod([fold(unknown(Internal)), int()]);
        check(
          option(typ),
          "folded hole meets labeled entry",
          Some(known),
          Typ.meet(Ctx.empty, folded, known),
        );
        check(
          option(typ),
          "labeled entry meets folded hole",
          Some(known),
          Typ.meet(Ctx.empty, known, folded),
        );
        let may_be_labeled = t =>
          Option.is_some(Typ.match_tup_optional_label(Unlabeled(t)));
        check(
          Alcotest.bool,
          "a folded hole may be labeled",
          true,
          may_be_labeled(fold(unknown(Internal))),
        );
        check(
          Alcotest.bool,
          "a parenthesized hole may not",
          false,
          may_be_labeled(parens(unknown(Internal))),
        );
        check(
          typ,
          "a folded synswitch entry takes the label it is matched with",
          prod_entries([labeled("a", int())]),
          Typ.match_synswitch(
            prod([fold(unknown(SynSwitch))]),
            prod_entries([labeled("a", int())]),
          ),
        );
      },
    ),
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
        let labeled_int = l => prod_entries([labeled(l, int())]);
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
              prod_entries([labeled("a", int()), labeled("b", bool())]),
              IdTagged.FreshGrammar.Label.label("a"),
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
            prod_projection(
              unknown(Internal),
              IdTagged.FreshGrammar.Label.label("a"),
            ),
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
              prod_entries([labeled("a", int()), labeled("b", bool())]),
              IdTagged.FreshGrammar.Label.empty_hole(),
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
              prod_entries([
                labeled("a", int()),
                Unlabeled(bool()),
                labeled("b", float()),
              ]),
              prod_entries([
                labeled("c", string()),
                labeled("b", bool()),
                Unlabeled(nat()),
              ]),
            ),
            prod_entries([
              labeled'(IdTagged.FreshGrammar.Label.empty_hole(), int()),
              Unlabeled(unknown(Internal)),
              labeled("b", unknown(Internal)),
              Unlabeled(unknown(Internal)),
              Unlabeled(nat()),
            ]),
          );
        check(
          option(same_type),
          "Meet product extensions",
          Some(
            prod_entries([
              labeled("a", int()),
              Unlabeled(bool()),
              labeled("b", bool()),
              labeled("c", string()),
              Unlabeled(nat()),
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
              prod_entries([labeled("a", int()), labeled("b", bool())]),
              prod_entries([Unlabeled(string()), labeled("b", float())]),
            ),
            prod_extension(
              prod_entries([labeled("a", int())]),
              prod_entries([labeled("b", float()), Unlabeled(string())]),
            ),
          );
        check(
          option(same_type),
          "Meet product extensions",
          Some(
            prod_entries([
              labeled("a", int()),
              labeled("b", float()),
              Unlabeled(string()),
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
                switch (Option.map(~f=Typ.written_term, met)) {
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
   and the aliases cycle. Statics never binds so (each binding is
   named by its site), but a cycle must still not hang normalization. */
let alias_cycle_tests = {
  /* A type that is only itself is `?`. */
  let check_stuck = (msg, ty) =>
    check(string, msg, "?", Typ.pretty_print(ty));
  (
    "Typ alias cycles",
    [
      test_case(
        "the same spelling at two binding sites is not a cycle",
        `Quick,
        () => {
          let bind = (ctx, ty) => {
            let id = Id.mk();
            let x = TyVar.at("A", Binder(id));
            (Ctx.extend_alias(ctx, x, id, ty), Typ.temp(Var(x)));
          };
          let (ctx, a) = bind(Ctx.empty, Typ.temp(Unknown(Internal)));
          let (ctx, b) = bind(ctx, a);
          check(
            bool,
            "a guard sees the hole through both aliases",
            true,
            StaticsBase.holds_of_definitions(ctx, ~holds=Typ.has_unknown, b),
          );
        },
      ),
      test_case(
        "a raw alias cycle is no type, and ends",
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
          check(
            bool,
            "a cycle with no hole reaches no hole",
            false,
            StaticsBase.holds_of_definitions(
              ctx,
              ~holds=Typ.has_unknown,
              var_a,
            ),
          );
          check_stuck("normalize", Typ.normalize(ctx, var_a));
          check_stuck("head", Typ.head(ctx, var_a));
        },
      ),
      test_case(
        "TypeDecl.bind keeps an earlier alias's forward reference unbound",
        `Quick,
        () => {
          module F = IdTagged.FreshGrammar;
          let alias = (ctx, name, rhs) =>
            TypeDecl.resolve(ctx, F.TPat.var(name), F.Typ.var(rhs))
            |> Option.value_exn
            |> TypeDecl.bind(ctx);
          let ctx = alias(Ctx.empty, "A", "B") |> alias(_, "B", "A");
          let a = Typ.resolve_vars(ctx, F.Typ.var("A"));
          switch (Typ.written_term(Typ.normalize(ctx, a))) {
          | Unknown(Hole(Invalid("B"))) => ()
          | _ => fail("A should still refer to the unbound B")
          };
        },
      ),
    ],
  );
};

/* As statics binds an alias: named by its site, its definition read
   where the earlier aliases are in scope. */
let bind_alias = (ctx, name, id, ty) =>
  Typ.bind_named(
    ctx,
    ~name=TyVar.at(name, Binder(id)),
    IdTagged.fast_copy(id, IdTagged.FreshGrammar.TPat.var(name)),
    Singleton(Typ.resolve_vars(ctx, ty)),
  );

/* Typ.normalize of a type whose binder is named as something in ctx. */
let normalize_binder_tests = {
  module F = IdTagged.FreshGrammar;
  let alias = bind_alias;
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
/* The invariant of TupleEntry.type_claim, on all pairs of types of two
   entries: what is closed stays so, and types that count as equal have the
   same values. */
let closed_entry_tests = {
  module F = IdTagged.FreshGrammar;
  let ctx =
    Ctx.extend_alias(
      Ctx.empty,
      TyVar.of_written("A"),
      Id.mk(),
      F.Typ.unknown(Internal),
    );
  let entries =
    List.concat_map(
      F.Typ.[
        unknown(Internal),
        unknown(SynSwitch),
        parens(unknown(Internal)),
        var("A"),
        int(),
      ],
      ~f=ty =>
      [
        Grammar.Unlabeled(ty),
        F.Typ.labeled'(F.Label.explicit_non_label(), ty),
        F.Typ.labeled("a", ty),
      ]
    );
  let last = Grammar.Unlabeled(F.Typ.int());
  let types = List.map(entries, ~f=e => F.Typ.prod_entries([e, last]));
  let pairs = List.cartesian_product(types, types);
  let first = (ty: Typ.t) =>
    switch (Typ.written_term(ty)) {
    | Prod([e, _]) => e
    | _ => fail("expected a type of two entries")
    };
  let is_open = ty => Typ.is_open_entry(first(ty));
  let show = tys =>
    String.concat(~sep=" and ", List.map(tys, ~f=Typ.pretty_print));
  let holds = (name, law) =>
    test_case(name, `Quick, () =>
      check(
        list(string),
        name,
        [],
        List.filter_map(pairs, ~f=((t1, t2)) =>
          law(t1, t2) ? None : Some(show([t1, t2]))
        ),
      )
    );
  /* Whether the entry has no label, whatever is still to be known of it */
  let is_closed = ty =>
    switch (Typ.label_claim(first(ty))) {
    | Closed
    | Written(_, { term: ExplicitNonlabel, _ }) => true
    | Open
    | Written(
        _,
        { term: Label(_) | EmptyHole | Invalid(_) | MultiHole(_), _ },
      ) =>
      false
    };
  let values =
    List.map(
      F.Exp.[
        Grammar.Unlabeled(int(1)),
        labeled'(F.Label.explicit_non_label(), int(1)),
        labeled("a", int(1)),
        labeled("b", int(1)),
        labeled("a", bool(true)),
      ],
      ~f=e =>
      F.Exp.tuple_entries([e, Unlabeled(F.Exp.int(2))])
    );
  /* What a cast to the type makes of each value, or that it stops it */
  let casts = ty =>
    List.map(values, ~f=v =>
      Ascriptions.transition_multiple(F.Exp.asc(v, Typ.normalize(ctx, ty)))
    )
    |> List.map(~f=(d: Exp.t) =>
         switch (d.term) {
         | Asc(_) => None
         /* anything else is the value, cast */
         | _ => Some(d)
         }
       );
  (
    "Typ.closed_entries",
    [
      holds("the meet's entry is closed if either type's is", (t1, t2) =>
        switch (Typ.meet(ctx, t1, t2)) {
        | None => true
        | Some(met) =>
          Bool.equal(is_closed(met), is_closed(t1) || is_closed(t2))
          && Bool.equal(is_open(met), is_open(t1) && is_open(t2))
        }
      ),
      holds("filling in what is not known opens no entry", (t1, t2) =>
        !(
          (is_closed(t1) || is_closed(t2))
          && is_open(Typ.match_synswitch(t1, t2))
        )
      ),
      holds("types that count as equal cast every value alike", (t1, t2) =>
        !(Typ.fast_equal(t1, t2) || Typ.equal_up_to_aliases(ctx, t1, t2))
        || List.equal(
             Option.equal(Equality.semantic.exp),
             casts(t1),
             casts(t2),
           )
      ),
    ],
  );
};

let up_to_aliases_tests = {
  module F = IdTagged.FreshGrammar;
  let alias = (ctx, name, ty) =>
    Ctx.extend_alias(ctx, TyVar.of_written(name), Id.mk(), ty);
  let int_to_int = F.Typ.arrow(F.Typ.int(), F.Typ.int());
  /* A product of one entry, labeled l */
  let entry = (l, ty) => F.Typ.prod_entries([F.Typ.labeled'(l, ty)]);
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
      test_case(
        "type abstractions inspect their body under the binder",
        `Quick,
        () => {
          let binder = F.TPat.var("F");
          let identity = F.Typ.typ_abs(binder, F.Typ.var("F"));
          let constant = F.Typ.typ_abs(binder, int_to_int);
          check(bool, "bound variable", false, Typ.has_fun(identity));
          check(
            bool,
            "shadowed alias",
            false,
            Typ.has_fun_up_to_aliases(ctx, identity),
          );
          check(bool, "arrow body", true, Typ.has_fun(constant));
          check(
            bool,
            "alias in body",
            true,
            Typ.has_fun_up_to_aliases(
              ctx,
              F.Typ.typ_abs(binder, F.Typ.var("G")),
            ),
          );
          check(
            bool,
            "runtime polymorphism",
            true,
            Typ.has_fun(F.Typ.poly(binder, F.Typ.int())),
          );
        },
      ),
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
        "equal: what a binder is called does not matter above an alias",
        F.Typ.poly(
          F.TPat.var("a"),
          F.Typ.arrow(F.Typ.var("a"), F.Typ.var("G")),
        ),
        F.Typ.poly(
          F.TPat.var("b"),
          F.Typ.arrow(F.Typ.var("b"), int_to_int),
        ),
        true,
      ),
      equal(
        "equal: a variable of one binder is not an alias under another",
        F.Typ.poly(F.TPat.var("a"), F.Typ.var("a")),
        F.Typ.poly(F.TPat.var("b"), F.Typ.var("I")),
        false,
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
      equal(
        "equal: aliases in entries with unknown labels",
        entry(F.Label.empty_hole(), F.Typ.var("I")),
        entry(F.Label.empty_hole(), F.Typ.int()),
        true,
      ),
      equal(
        "equal: unknown labels written differently",
        entry(F.Label.empty_hole(), F.Typ.var("I")),
        entry(F.Label.invalid("1x"), F.Typ.int()),
        true,
      ),
      equal(
        "equal: an explicit _ entry and an unlabeled one",
        entry(F.Label.explicit_non_label(), F.Typ.var("I")),
        F.Typ.prod([F.Typ.int()]),
        true,
      ),
      equal(
        "equal: an unknown label and a name",
        entry(F.Label.empty_hole(), F.Typ.var("I")),
        entry(F.Label.label("a"), F.Typ.int()),
        false,
      ),
      /* equal_up_to_aliases extends fast_equal */
      test_case(
        "equal: what fast_equal equates, with an unknown label",
        `Quick,
        () => {
          let a = entry(F.Label.empty_hole(), F.Typ.int());
          let b = entry(F.Label.invalid("1x"), F.Typ.int());
          check(bool, "fast_equal", true, Typ.fast_equal(a, b));
          check(
            bool,
            "equal_up_to_aliases",
            true,
            Typ.equal_up_to_aliases(ctx, a, b),
          );
        },
      ),
    ],
  );
};

let testable_id = testable(Fmt.using(Id.show, Fmt.string), Id.equal);

let bind_tvar_tests = {
  let written = TyVar.of_written;
  /* [in_term]: the binder's name in the term, by default as written. */
  let abstract =
      (~id=Id.mk(), ~in_term: option(TyVar.t)=?, name): Ctx.tvar_entry => {
    name,
    in_term:
      Option.value(in_term, ~default=TyVar.of_written(TyVar.written(name))),
    id,
    written_at: IdTagged.place_of_id(id),
    kind: Abstract,
    typ_kind: TypKind.Type,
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
  let var_at = (id, x) =>
    Grammar.typ(IdTagged.mk_internal([id], Var(x): Typ.term));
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
      |> Option.map(~f=({ written, tag, _ }: Typ.shown_var) =>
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
        "Typ.subst keeps the id of a binder it renames apart",
        `Quick,
        () => {
          let binder = Id.mk();
          let renamed =
            Typ.subst(
              var(written("B")),
              Var(written("A")) |> TPat.temp,
              poly_at(binder, written("B"), var(written("A"))),
            );
          switch (Typ.written_term(renamed)) {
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
          | _ => fail("expected a poly type")
          };
        },
      ),
      /* 2254/F205 */
      test_case(
        "Typ.subst renames a binder apart from those beside it",
        `Quick,
        () => {
          let two = (b1, b2, body) =>
            Poly(
              (
                Tuple([Var(b1) |> TPat.temp, Var(b2) |> TPat.temp]): TPat.term
              )
              |> TPat.temp,
              body,
            )
            |> Typ.temp;
          let (u, v, w) = (written("U"), written("V"), written("W"));
          let (t1, t2) = (renamed("T", 1), renamed("T", 2));
          check(
            typ,
            "the other binder is not in the body",
            two(u, v, arrow(var(t), var(v))),
            Typ.subst(
              var(t),
              Var(w) |> TPat.temp,
              two(t1, t, arrow(var(w), var(t))),
            ),
          );
          check(
            typ,
            "both are renamed, and the first is not in the body",
            two(u, v, arrow(arrow(var(t), var(t1)), var(v))),
            Typ.subst(
              arrow(var(t), var(t1)),
              Var(w) |> TPat.temp,
              two(t, t1, arrow(var(w), var(t1))),
            ),
          );
          check(
            typ,
            "the one still to come is not in the body",
            two(u, v, arrow(var(t), var(u))),
            Typ.subst(
              var(t),
              Var(w) |> TPat.temp,
              two(t, t2, arrow(var(w), var(t))),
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
              Typ.written_term(
                Typ.forget_tokens(arrow(token, Typ.temp(List(token)))),
              )
            ) {
            | Arrow(a, b) =>
              switch (Typ.written_term(a), Typ.written_term(b)) {
              | (Unknown(Internal), List(c)) =>
                switch (Typ.written_term(c)) {
                | Unknown(Internal) => true
                | _ => false
                }
              | _ => false
              }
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
        "Typ.resolve_vars finds a name by what its binder is called in the term",
        `Quick,
        () => {
          let (t1, t2) = (renamed("T", 1), renamed("T", 2));
          let ctx = entries =>
            List.fold(entries, ~init=Ctx.empty, ~f=(ctx, (in_term, name)) =>
              Ctx.extend_tvar(ctx, abstract(~in_term, name))
            );
          let both = arrow(var(t), var(t1));
          check(
            typ,
            "under T, then T/1, as in an elaborated term: T is the outer one",
            both,
            Typ.resolve_vars(ctx([(t, t), (t1, t1)]), both),
          );
          check(
            typ,
            "under T, then T/1 twice: T/1 is the innermost",
            arrow(var(t), var(t2)),
            Typ.resolve_vars(ctx([(t, t), (t1, t1), (t1, t2)]), both),
          );
        },
      ),
      /* A type that elaboration put in a term, read again where a step has
         moved it. */
      test_case(
        "Typ.resolve_vars keeps each use of a renamed binder with it",
        `Quick,
        () => {
          let (t1, t2, t3) = (
            renamed("T", 1),
            renamed("T", 2),
            renamed("T", 3),
          );
          check(
            typ,
            "under T and T/1: poly T/2 -> T/2",
            poly(t2, u => u),
            Typ.resolve_vars(in_scope([t, t1]), poly(t1, u => u)),
          );
          check(
            typ,
            "under T: poly T/1 -> poly T/2 -> T/1 -> T/2",
            poly(t1, u => poly(t2, v => arrow(u, v))),
            Typ.resolve_vars(
              in_scope([t]),
              poly(t, u => poly(t1, v => arrow(u, v))),
            ),
          );
          check(
            typ,
            "under T and T/1: poly T/2 -> poly T/3 -> T/2 -> T/3",
            poly(t2, u => poly(t3, v => arrow(u, v))),
            Typ.resolve_vars(
              in_scope([t, t1]),
              poly(t1, u => poly(t2, v => arrow(u, v))),
            ),
          );
        },
      ),
      test_case(
        "Typ.resolve_vars goes through an expression in a type once in a scope",
        `Quick,
        () => {
          module E = IdTagged.FreshGrammar.Exp;
          /* Typ.fast_equal takes all holes for equal. */
          let typ =
            testable(
              Fmt.using(Typ.show, Fmt.string),
              Equality.syntactic.typ,
            );
          let around = ty =>
            Typ.fresh(
              Unknown(Hole(MultiHole([Exp(E.asc(E.int(1), ty))]))),
            );
          let hole = x => around(var(x));
          let same_exp = (t1: Typ.t, t2: Typ.t) =>
            switch (Typ.written_term(t1), Typ.written_term(t2)) {
            | (
                Unknown(Hole(MultiHole([Exp(e1)]))),
                Unknown(Hole(MultiHole([Exp(e2)]))),
              ) =>
              phys_equal(e1, e2)
            | _ => false
            };
          let (t1, t2) = (renamed("T", 1), renamed("T", 2));
          let (ctx1, ctx2) = (in_scope([t1]), in_scope([t2]));
          let written = hole(t);
          let resolved = Typ.resolve_vars(ctx1, written);
          check(typ, "under T/1", hole(t1), resolved);
          check(
            bool,
            "T/1 inside the hole is distinguishable from T/2",
            false,
            Alcotest.equal(typ, resolved, hole(t2)),
          );
          let with_variable =
            Ctx.extend(
              ctx1,
              VarEntry({
                name: TyVar.of_written("x"),
                id: Id.mk(),
                /* The expression in this hole uses only type names. */
                typ: Typ.fresh(Atom(Int)),
                custom_statics: None,
                known: Known.nothing,
              }),
            );
          let reused = (ctx, resolved) =>
            List.iter([written, resolved], ~f=ty =>
              check(
                bool,
                "again in the same scope: the same object",
                true,
                same_exp(resolved, Typ.resolve_vars(ctx, ty)),
              )
            );
          reused(ctx1, resolved);
          let below = Typ.resolve_vars(with_variable, written);
          check(
            typ,
            "an unrelated value leaves T/1 in scope",
            hole(t1),
            below,
          );
          check(
            bool,
            "shared below a value",
            true,
            same_exp(resolved, below),
          );
          reused(with_variable, below);
          let nested = around(written);
          let resolved = Typ.resolve_vars(ctx1, nested);
          check(
            bool,
            "shared through nested holes without paths",
            true,
            same_exp(resolved, Typ.resolve_vars(with_variable, nested)),
          );
          /* The same two holes with m.T depend on the particular m. */
          let path =
            around(
              around(Typ.project(var(TyVar.of_written("m")), ["T"])),
            );
          let bind = ctx =>
            Typ.bind_var(
              ctx,
              ~name="m",
              ~id=Id.mk(),
              ~typ=Typ.temp(Atom(Int)),
              (),
            );
          let (first, m1) = bind(ctx1);
          let (second, m2) = bind(first);
          let inside = (ty: Typ.t) =>
            switch (Typ.written_term(ty)) {
            | Unknown(Hole(MultiHole([Exp({ term: Asc(_, t), _ })]))) => t
            | _ => fail("lost the annotation inside the hole")
            };
          let root = ctx =>
            Typ.resolve_vars(ctx, path)
            |> inside
            |> inside
            |> Typ.long_path_root;
          check(option(tyvar), "first m", Some(m1), root(first));
          check(option(tyvar), "second m", Some(m2), root(second));
          check(
            typ,
            "under T/2",
            hole(t2),
            Typ.resolve_vars(ctx2, written),
          );
        },
      ),
      test_case(
        "Typ.resolve_vars leaves an expression in a type hole its own names",
        `Quick,
        () => {
          module E = IdTagged.FreshGrammar.Exp;
          let hole = (x, inner) =>
            Typ.fresh(
              Unknown(
                Hole(
                  MultiHole([
                    Exp(
                      E.tuple([
                        E.asc(E.int(1), var(x)),
                        E.ty_alias(
                          TPat.fresh(Var(t)),
                          Typ.fresh(Atom(Bool)),
                          E.asc(E.int(1), var(inner)),
                        ),
                      ]),
                    ),
                  ]),
                ),
              ),
            );
          /* Typ.fast_equal takes all holes for equal. */
          let names = (ty: Typ.t) => {
            let found = ref([]);
            ignore(
              Typ.map_term(
                ~f_typ=
                  (continue, ty) => {
                    switch (Typ.written_term(ty)) {
                    | Var(x) => found := [x, ...found^]
                    | _ => ()
                    };
                    continue(ty);
                  },
                ty,
              ): Typ.t,
            );
            List.rev(found^);
          };
          let t1 = renamed("T", 1);
          check(
            list(tyvar),
            "T outside of `type T`, and in it",
            names(hole(t1, t)),
            names(Typ.resolve_vars(in_scope([t1]), hole(t, t))),
          );
        },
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
        "a name a binder inside the type shadows has a prime, the binder has not",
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
            [Some("T"), Some("T"), Some("T'")],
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
              Unlabeled(var_at(beside, t)),
              Unlabeled(
                poly_at(Id.mk(), renamed("T", 1), var_at(under, t)),
              ),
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
            Prod([
              Unlabeled(var_at(use_renamed, renamed("T", 1))),
              Unlabeled(var_at(use_t, t)),
            ])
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
        "a type variable is linked to its binder in ctx, and not to one in the type",
        `Quick,
        () => {
          let (outer, inner) = (Id.mk(), Id.mk());
          let ctx =
            Ctx.extend_tvar(Ctx.empty, abstract(~id=outer, t))
            |> Ctx.extend_tvar(_, abstract(~id=Id.invalid, written("B")));
          let (use_t, use_b, use_u) = (Id.mk(), Id.mk(), Id.mk());
          let ty =
            Prod([
              Unlabeled(var_at(use_t, t)),
              Unlabeled(var_at(use_b, written("B"))),
              Unlabeled(
                poly_at(inner, written("U"), var_at(use_u, written("U"))),
              ),
            ])
            |> Typ.temp;
          check(
            list(option(testable_id)),
            "T, B, U, U's binder",
            [Some(outer), None, None, None],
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
            Prod([
              Unlabeled(var_at(use_t, t)),
              Unlabeled(var_at(use_renamed, renamed("T", 1))),
            ])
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
        "sibling binders of one name each show as written, and link nowhere",
        `Quick,
        () => {
          let outer = Id.mk();
          let ctx = Ctx.extend_tvar(Ctx.empty, abstract(~id=outer, t));
          let (first, second) = (Id.mk(), Id.mk());
          let (use_first, use_second) = (Id.mk(), Id.mk());
          let ty =
            Prod([
              Unlabeled(sibling(first, use_first)),
              Unlabeled(sibling(second, use_second)),
            ])
            |> Typ.temp;
          check(
            list(option(testable_id)),
            "each use",
            [None, None],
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
                known: Known.nothing,
              }),
            );
          let root = Id.mk();
          let ty =
            Path(
              Select(
                var_at(root, written("m")),
                TypeStep,
                Label.temp(Label("T")),
              ),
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
                Unlabeled(var_at(use_first, t)),
                Unlabeled(var_at(use_second, renamed("T", 1))),
              ])
              |> Typ.temp,
            ),
          );
        },
      ),
      test_case(
        "a binder whose id is lost takes no primes from its own variable",
        `Quick,
        () => {
          let a = TyVar.of_written("a");
          let binder = x => (Var(x): TPat.term) |> TPat.temp;
          let ctx = Typ.bind_apart(Ctx.empty, binder(a));
          let use = Id.mk();
          let ty =
            Typ.temp(
              Poly(
                binder(a),
                Typ.temp(Poly(binder(renamed("a", 1)), var_at(use, a))),
              ),
            );
          let (_, shown) = Typ.show_vars_in(~ctx, [ty], ty);
          check(
            option(string),
            "the outer a under the inner",
            Some("'"),
            Option.bind(Id.Map.find(shown, use), ~f=(var: Typ.shown_var) =>
              var.tag
            ),
          );
        },
      ),
      test_case(
        "variables that nothing binds are read in their own type",
        `Quick,
        () => {
          let pair = (x, y) =>
            Typ.temp(Arrow(var_at(Id.mk(), x), var_at(Id.mk(), y)));
          let implicit = () => TyVar.at("a", Binder(Id.mk_implicit()));
          let tags = (tys, ty) => {
            let (_, shown) = Typ.show_vars_in(~ctx=Ctx.empty, tys, ty);
            Id.Map.data(shown)
            |> List.map(~f=(var: Typ.shown_var) =>
                 Option.value(var.tag, ~default="")
               )
            |> List.sort(~compare=String.compare);
          };
          let (two, a) = (pair(implicit(), implicit()), implicit());
          let one = pair(a, a);
          check(
            list(list(string)),
            "two in a type, and one beside them",
            [["'", "''"], ["", ""]],
            [tags([two], two), tags([two, one], one)],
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
        "show_vars_in tags the shadowed variables of a signature's items",
        `Quick,
        () => {
          let ctx = twice_shadowed;
          let (use_let, use_other) = (Id.mk(), Id.mk());
          let sig_ty =
            Typ.fresh(
              Sig(
                Open([
                  Sig.fresh(
                    SigLet(
                      Pat.fresh(
                        Asc(Pat.fresh(Var("x")), var_at(use_let, t)),
                      ),
                    ),
                  ),
                  Sig.fresh(
                    SigModule(
                      MPat.fresh(
                        Asc(
                          MPat.fresh(Var("M")),
                          var_at(use_other, renamed("T", 1)),
                        ),
                      ),
                    ),
                  ),
                ]),
              ),
            );
          check(
            list(option(string)),
            "shadowed uses",
            [Some("T~5b7a"), Some("T~5b7c")],
            shown_at(~ctx, [use_let, use_other], sig_ty),
          );
        },
      ),
      test_case(
        "subst keeps the id of a binder it renames",
        `Quick,
        () => {
          let binder = Id.mk();
          let (a, b) = (written("A"), written("B"));
          /* poly B -> B -> A, with the B in scope outside it put for A */
          let renamed =
            Typ.subst(
              var(b),
              Var(a) |> TPat.temp,
              Typ.resolve_vars(
                in_scope([a]),
                poly_at(binder, b, arrow(var(b), var(a))),
              ),
            );
          switch (Typ.written_term(renamed)) {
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
          | Label(_)
          | Deferral
          | Var(_)
          | Rec(_)
          | Parens(_)
          | Projector(_)
          | List(_)
          | Path(_)
          | ProdProjection(_)
          | ProdExtension(_)
          | Arrow(_)
          | Sum(_)
          | Prod(_)
          | TypAbs(_)
          | TypParamAp(_)
          | TypTuple(_)
          | Sig(_)
          | TypeMember(_) => fail("expected a poly type")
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
          let ty =
            Prod([Unlabeled(lost(first)), Unlabeled(lost(second))])
            |> Typ.temp;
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
          check(
            list(option(string)),
            "none that makes a name there",
            [Some("T''")],
            shown_at(
              [first],
              Prod([
                Unlabeled(lost(first)),
                Unlabeled(var(written("T'"))),
              ])
              |> Typ.temp,
            ),
          );
        },
      ),
      test_case(
        "variables of two inserted binders for one name have one site, and a tag each",
        `Quick,
        () => {
          let place = Id.mk();
          let inserted = (salt, x) =>
            IdTagged.mk_internal(
              [Id.derive_implicit(~salt, place), place],
              Var(x): TPat.term,
            );
          let ctx =
            Typ.bind_binders(
              Ctx.empty,
              [inserted("outer", t), inserted("inner", renamed("T", 1))],
            )
            |> Ctx.extend_tvar(_, abstract(renamed("T", 2)));
          let (first, second, again) = (Id.mk(), Id.mk(), Id.mk());
          let uses = [first, second, again];
          let ty =
            Prod([
              Unlabeled(var_at(first, t)),
              Unlabeled(var_at(second, renamed("T", 1))),
              Unlabeled(var_at(again, t)),
            ])
            |> Typ.temp;
          check(
            list(option(testable_id)),
            "one site",
            List.map(uses, ~f=_ => Some(place)),
            sites_at(~ctx, uses, ty),
          );
          let tag = "T~" ++ Id.str3(place);
          check(
            list(option(string)),
            "a tag for each variable",
            [Some(tag), Some(tag ++ "/2"), Some(tag)],
            shown_at(~ctx, uses, ty),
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

/* Types over [pool]: arrows and binders, any of which may shadow. */
let gen_shadowing_of = (pool: list(TyVar.t)): QCheck.Gen.t(Typ.t) =>
  QCheck.Gen.(
    sized_size(
      int_range(0, 7),
      fix((self, n) => {
        let var = map(x => Var(x) |> Typ.temp, oneof_list(pool));
        let binder = (mk, n) =>
          map2(
            (x, body) => mk(Var(x) |> TPat.temp, body) |> Typ.temp,
            oneof_list(pool),
            self(n - 1),
          );
        n <= 0
          ? var
          : oneof_weighted([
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

let gen_shadowing = gen_shadowing_of(shadowing_pool);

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
    switch (IdTagged.term_of(Grammar.written(ty))) {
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
        Hole(Invalid(_) | EmptyHole | MultiHole(_)) | Dynamic | SynSwitch |
        Erased(_) |
        Internal,
      )
    | Atom(_)
    | DrvQuoteTy(_)
    | Deferral
    | Label(_)
    | Parens(_)
    | Projector(_)
    | List(_)
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sum(_)
    | Prod(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Sig(_)
    | TypeMember(_) => fail("not generated: " ++ Typ.show(ty))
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
    List.map(references(ty), ~f=({ var, binder, _ }) =>
      switch (binder) {
      | Some(n) => "#" ++ Int.to_string(n)
      | None => TyVar.written(var)
      }
    );
  /* [ty] beside so much else that what is written is kept. */
  let in_a_long_type = (ty: Typ.t): Typ.t =>
    List.fold(List.init(60, ~f=Int.to_string), ~init=ty, ~f=(ty, n) =>
      Arrow(Var(TyVar.of_written("Other" ++ n)) |> Typ.temp, ty) |> Typ.temp
    );
  let under = (binder: TyVar.t, ty): Typ.t =>
    Poly(Var(binder) |> TPat.temp, ty) |> Typ.temp;
  let arrow = (a, b): Typ.t => Arrow(a, b) |> Typ.temp;
  /* Whichever side is gone through first, [part] is before [ty]. */
  let between = (part, ty) => arrow(part(), arrow(ty, part()));
  let sig_ = (items): Typ.t =>
    Sig(
      Closed(
        ClosedSig.of_items(
          List.map(items, ~f=((x, ty)) =>
            Sig.temp(
              Token.is_ctr(x)
                ? SigType(TPat.temp(Var(TyVar.of_written(x))), Some(ty))
                : SigLet(Pat.fresh(Asc(Pat.fresh(Var(x)), ty))),
            )
          ),
        ),
      ),
    )
    |> Typ.temp;
  let member = (~up, ()): Typ.t =>
    TypeMember({
      up,
      root: TypeRoot("T"),
    })
    |> Typ.temp;
  let int_ = Typ.temp(Atom(Int));
  let bool_ = Typ.temp(Atom(Bool));
  /* Types that hold [part] in two scopes that write it otherwise. */
  let in_two_scopes = [
    (
      "a member, and under a binder of its name",
      member(~up=0),
      part =>
        sig_([
          ("T", int_),
          ("y", between(part, under(TyVar_Util.renamed("T", 1), part()))),
        ]),
    ),
    (
      "a member of the outer signature, and one of the inner",
      member(~up=1),
      part =>
        sig_([
          ("T", int_),
          (
            "z",
            sig_([
              ("T", bool_),
              ("w", part()),
              ("v", sig_([("u", part())])),
            ]),
          ),
        ]),
    ),
  ];
  (
    "Typ.written_apart",
    [
      QCheck_alcotest.to_alcotest(
        QCheck.Test.make(
          ~name="so does one object in three scopes",
          ~count=5000,
          QCheck.make(
            ~print=Typ.show,
            QCheck.Gen.(
              map3(
                (ty, x, y) =>
                  arrow(ty, under(x, arrow(ty, under(y, ty)))),
                gen_shadowing,
                oneof_list(shadowing_pool),
                oneof_list(shadowing_pool),
              )
            ),
          ),
          ty => {
            let ty = in_a_long_type(ty);
            List.equal(
              String.equal,
              refers_to(ty),
              refers_to(Typ.written_apart(ty)),
            );
          },
        ),
      ),
      ...List.map(in_two_scopes, ~f=((name, make, around)) =>
           test_case(
             "one object is written as two would be: " ++ name,
             `Quick,
             () => {
               let written = part =>
                 Typ.pretty_print(
                   Typ.written_apart(in_a_long_type(around(part))),
                 );
               let one = make();
               check(string, name, written(make), written(() => one));
             },
           )
         ),
    ]
    @ [
      test_case(
        "one object has its quantifier kept if any of its scopes needs it",
        `Quick,
        () => {
          let a = TyVar.of_written("a");
          let one = under(a, Var(a) |> Typ.temp);
          let kept = ref(false);
          let keep = (~exposed as _, _) => kept := true;
          let written = ty =>
            ignore(
              WrittenNames.apart(~keep, Typ(in_a_long_type(ty))): Any.t,
            );
          written(arrow(one, one));
          check(bool, "nothing has its name", false, kept^);
          written(
            between(() => one, under(TyVar_Util.renamed("a", 1), one)),
          );
          check(bool, "a binder around one has its name", true, kept^);
        },
      ),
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
  let binding =
    List.fold(~init=Ctx.empty, ~f=(ctx, name) =>
      Ctx.extend_tvar(
        ctx,
        {
          name,
          in_term: TyVar.of_written(TyVar.written(name)),
          id: Id.mk(),
          written_at: Some(Id.mk()),
          kind: Abstract,
          typ_kind: TypKind.Type,
        },
      )
    );
  /* Every name of the pool bound, in its order: a written name means the
     last of the pool written so. */
  let ctx = binding(shadowing_pool);
  let means_in_ctx = (x: TyVar.t): bool =>
    Option.equal(
      TyVar.equal,
      List.find(List.rev(shadowing_pool), ~f=same_written(x)),
      Some(x),
    );
  /* Whether a variable's written name, read where it is, refers to what
     the variable does. */
  let reads_as_itself = ({ var, binder, read, _ }) =>
    switch (binder, read) {
    | (Some(n), Some(m)) => n == m
    | (None, None) => means_in_ctx(var)
    | (Some(_), None)
    | (None, Some(_)) => false
    };
  let same_binding = (a, b) =>
    Option.equal(Int.equal, a.binder, b.binder)
    && (Option.is_some(a.binder) || TyVar.equal(a.var, b.var));
  /* Each variable of [ty], shown where ctx is in scope among these types, with its
     tag. None if one is not shown. */
  let tags =
      (~ctx=ctx, ~among=?, ty: Typ.t)
      : option(list((reference, option(string)))) => {
    let (ty, shown) =
      Typ.show_vars_in(~ctx, Option.value(among, ~default=[ty]), ty);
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
      {
        /* Nothing binds a T: those that have been renamed, those of written binders,
           and those that nobody wrote. ctx binds the others. */
        let (unbound, bound) =
          TyVar_Util.(
            [renamed("T", 1), renamed("T", 2)],
            [TyVar.of_written("U"), renamed("U", 1)],
          );
        let ctx = binding(bound);
        let at = id => TyVar.at("T", Binder(id));
        let written = [at(Id.mk()), at(Id.mk())];
        let implicit = [at(Id.mk_implicit()), at(Id.mk_implicit())];
        let pool = bound @ unbound @ written @ implicit;
        let is_in = List.mem(~equal=TyVar.equal);
        QCheck_alcotest.to_alcotest(
          ~speed_level=`Quick,
          QCheck.Test.make(
            ~name=
              "of two types, one variable that nothing binds looks the same in a type, and two look alike only if each is read in its own",
            ~count=500,
            QCheck.make(
              ~print=
                ((t1, t2)) =>
                  Typ.pretty_print(t1) ++ "\n" ++ Typ.pretty_print(t2),
              QCheck.Gen.pair(
                gen_shadowing_of(pool),
                gen_shadowing_of(pool),
              ),
            ),
            ((t1, t2)) => {
              let looks = (nth, ty) =>
                Option.value_exn(tags(~ctx, ~among=[t1, t2], ty))
                |> List.filter_map(~f=(({ var, binder, _ }, tag)) =>
                     Option.some_if(
                       Option.is_none(binder),
                       (
                         nth,
                         var,
                         TyVar.written(var) ++ Option.value(tag, ~default=""),
                       ),
                     )
                   );
              /* A name that reads as another binder's there has a tag. */
              let told_apart = ty =>
                List.for_all(
                  Option.value_exn(tags(~ctx, ~among=[t1, t2], ty)),
                  ~f=(({ binder, read, _ }, tag)) =>
                  Option.equal(Int.equal, binder, read)
                  || Option.is_some(tag)
                );
              let all = looks(1, t1) @ looks(2, t2);
              let read_alone = x => !is_in(bound @ written, x);
              told_apart(t1)
              && told_apart(t2)
              && List.for_all(all, ~f=((m, x, look_x)) =>
                   List.for_all(all, ~f=((n, y, look_y)) =>
                     String.equal(look_x, look_y)
                       ? TyVar.equal(x, y)
                         || m != n
                         && read_alone(x)
                         && read_alone(y)
                       : !TyVar.equal(x, y) || m != n || is_in(bound, x)
                   )
                 );
            },
          ),
        );
      },
    ],
  );
};

/* A type compared to itself has no differences. */
let diff_identity = typ => List.is_empty(Typ.diff(typ, typ));

let diff_tests = (
  "Typ.diff",
  QuickAndSlow.law(
    ~quick=40,
    ~count=1000,
    ~slow_cases=QCheck_Util.arb_typ_full(),
    "diff identity",
    QCheck_Util.arb_typ_full(~fuel=2, ~size=5, ()),
    diff_identity,
  )
  @ [
    test_case(
      "diff pairs repeated signature names in order within each namespace",
      `Quick,
      () => {
        module F = IdTagged.FreshGrammar;
        let type_x = ty => Sig.type_item(~id=Id.mk(), "x", ty);
        let hidden = () => Sig.fresh(SigType(F.TPat.var("x"), None));
        let before =
          F.Typ.sig_([
            hidden(),
            type_x(F.Typ.unknown(Internal)),
            Sig.val_item("x", F.Typ.float()),
            type_x(F.Typ.int()),
            Sig.module_item("x", F.Typ.bool()),
          ]);
        let after = ty =>
          F.Typ.sig_([
            Sig.val_item("x", F.Typ.float()),
            Sig.module_item("x", F.Typ.bool()),
            hidden(),
            type_x(F.Typ.unknown(Internal)),
            type_x(ty),
          ]);
        check(
          list(testable_id),
          "same declarations",
          [],
          Typ.diff(before, after(F.Typ.int())),
        );
        let changed = F.Typ.bool();
        check(
          list(testable_id),
          "only the last type changed",
          [Typ.rep_id(changed)],
          Typ.diff(before, after(changed)),
        );
      },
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
      "diff product entries whose labels differ",
      `Quick,
      () => {
        let int_typ = () => Typ.fresh(Atom(Atom.Int));
        let labeled = (name, t) => TupleEntry.labeled(name, t);
        let prod = entries => Typ.fresh(Prod(entries));
        let dropped = int_typ();
        check(
          list(testable_id),
          "a dropped label marks the printed entry",
          [Typ.rep_id(dropped)],
          Typ.diff(
            prod([labeled("a", int_typ()), Unlabeled(int_typ())]),
            prod([Unlabeled(dropped), Unlabeled(int_typ())]),
          ),
        );
        let b = IdTagged.fresh(Grammar.Label("b"): TermBase.label_term);
        check(
          list(testable_id),
          "an added label marks the label",
          Label.ids(b),
          Typ.diff(
            prod([Unlabeled(int_typ()), Unlabeled(int_typ())]),
            prod([
              Labeled(IdTagged.IdTag.fresh(), b, int_typ()),
              Unlabeled(int_typ()),
            ]),
          ),
        );
        check(
          list(testable_id),
          "a printed unknown entry is not marked",
          [],
          Typ.diff(
            prod([labeled("a", int_typ()), Unlabeled(int_typ())]),
            prod([
              Unlabeled(Typ.fresh(Unknown(Internal))),
              Unlabeled(int_typ()),
            ]),
          ),
        );
        let hole = IdTagged.fresh(Grammar.EmptyHole: TermBase.label_term);
        check(
          list(testable_id),
          "a printed label hole is not marked",
          [],
          Typ.diff(
            prod([labeled("a", int_typ())]),
            prod([Labeled(IdTagged.IdTag.fresh(), hole, int_typ())]),
          ),
        );
        check(
          list(testable_id),
          "a printed unknown entry under a projector is not marked",
          [],
          Typ.diff(
            prod([labeled("a", int_typ())]),
            prod([
              Unlabeled(
                Typ.fresh(
                  Projector(
                    {
                      kind: Fold,
                      model: "",
                    },
                    Typ.fresh(Unknown(Internal)),
                  ),
                ),
              ),
            ]),
          ),
        );
      },
    ),
    test_case(
      "diff projections whose labels differ",
      `Quick,
      () => {
        module F = IdTagged.FreshGrammar;
        let project = l => F.Typ.prod_projection(F.Typ.var("T"), l);
        let named = F.Label.label("a");
        let hole = F.Label.empty_hole();
        let explicit = F.Label.explicit_non_label();
        check(
          list(testable_id),
          "a printed unknown label is not marked",
          [],
          Typ.diff(project(F.Label.label("a")), project(hole)),
        );
        check(
          list(testable_id),
          "a printed name statics did not know is marked",
          Label.ids(named),
          Typ.diff(project(F.Label.empty_hole()), project(named)),
        );
        check(
          list(testable_id),
          "a printed _ statics did not know is marked",
          Label.ids(explicit),
          Typ.diff(project(F.Label.empty_hole()), project(explicit)),
        );
        check(
          list(testable_id),
          "the same name is not marked",
          [],
          Typ.diff(project(F.Label.label("a")), project(named)),
        );
      },
    ),
    test_case(
      "diff names each id of a replaced labeled product once",
      `Quick,
      () => {
        module F = IdTagged.FreshGrammar;
        let ids =
          Typ.diff(
            F.Typ.int(),
            F.Typ.prod_projection(
              F.Typ.prod_entries([F.Typ.labeled("a", F.Typ.int())]),
              F.Label.label("a"),
            ),
          );
        check(
          list(testable_id),
          "no id named twice",
          [],
          List.filter(ids, ~f=id => List.count(ids, ~f=Id.equal(id)) > 1),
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
            Typ.fresh(Prod([Unlabeled(int_typ), Unlabeled(var_a)])),
            Typ.fresh(Prod([Unlabeled(int_typ), Unlabeled(string_typ)])),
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
              in_term: TyVar.of_written("MyList"),
              id: Id.mk(),
              written_at: None,
              kind: Singleton(Typ.fresh(List(Typ.fresh(Atom(Atom.Int))))),
              typ_kind: TypKind.Type,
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
              in_term: TyVar.of_written("Pair"),
              id: Id.mk(),
              written_at: None,
              typ_kind: TypKind.Type,
              kind:
                Singleton(
                  Typ.fresh(
                    Prod([
                      Unlabeled(Typ.fresh(Atom(Atom.Int))),
                      Unlabeled(Typ.fresh(Atom(Atom.Bool))),
                    ]),
                  ),
                ),
            },
          );
        let string_typ = Typ.fresh(Atom(Atom.String));
        let static_typ =
          Typ.fresh(
            Prod([
              Unlabeled(Typ.fresh(Atom(Atom.Int))),
              Unlabeled(string_typ),
            ]),
          );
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
              in_term: TyVar.of_written(name),
              id: Id.mk(),
              written_at: None,
              typ_kind: TypKind.Type,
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
              in_term: TyVar.of_written(name),
              id: Id.mk(),
              written_at: None,
              typ_kind: TypKind.Type,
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
        /* A constructor missing on the right makes the whole Sum different. */
        check(
          slist(testable_id, Id.compare),
          "missing constructor marks all dynamic IDs",
          [Typ.rep_id(dynamic_typ), Typ.rep_id(some_int)],
          Typ.diff(static_typ, dynamic_typ),
        );
      },
    ),
    test_case(
      "diff Sum extra constructor in dynamic",
      `Quick,
      () => {
        let ann = ConstructorMap.empty_variant_ann;
        let b_id = Id.mk();
        let ann_with_id = ConstructorMap.mk_variant_ann(~ids=[b_id], ());
        let static_typ =
          Typ.fresh(Sum([ConstructorMap.Variant("A", ann, None)]));
        let dynamic_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant("A", ann, None),
              ConstructorMap.Variant("B", ann_with_id, None),
            ]),
          );
        /* B is extra on the right, so its variant_ann id is in the diff. */
        check(
          list(testable_id),
          "extra constructor produces diff",
          [b_id],
          Typ.diff(static_typ, dynamic_typ),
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

module F = IdTagged.FreshGrammar;
let sv = (x, ty) => F.Sig.sig_let(F.Pat.asc(F.Pat.var(x), ty));
let st = (t, ty) => F.Sig.sig_type(F.TPat.var(t), ty);
let sg = items => F.Typ.sig_(items);
/* A signature already closed, as TypeDecl.close leaves one. */
let cs = items => Typ.temp(Sig(Closed(ClosedSig.of_items(items))));

/* A written type closed as statics closes it: resolved first, so each
   mention of a signature member names the member it means. */
let close = (ctx, ty) => TypeDecl.close(ctx, Typ.resolve_vars(ctx, ty));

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
      test_case(
        "A projection from a sibling's application waits for the signature",
        `Quick,
        () => {
          let fn = Typ.project(F.Typ.type_member(ValueRoot("M")), ["F"]);
          let result = Typ.temp(TypParamAp(fn, ti));
          let ty = Typ.temp(ProdProjection(result, F.Label.label("t")));
          check(typ, "keep this.M.F(Int)..t", ty, Typ.normalize(ctx, ty));
        },
      ),
      test_case(
        "the names shown in a signature are its members",
        `Quick,
        () => {
          let s = close(ctx, sg([st("T", ti), sv("x", F.Typ.var("T"))]));
          let (shown, _) = Typ.show_vars_in(~ctx, [s], s);
          check(
            list(string),
            "free in it",
            [],
            List.map(Typ.free_vars(shown), ~f=TyVar.show),
          );
        },
      ),
      test_case(
        "shared names put dependencies first regardless of branch or list order",
        `Quick,
        () => {
          let z = st("Z", ti);
          let a = st("A", F.Typ.type_member(TypeRoot("Z")));
          let x = sv("x", F.Typ.type_member(TypeRoot("A")));
          let y = sv("y", tb);
          let compare = (items, others) => {
            let left = cs(items);
            let right = cs(others);
            let branch = (lhs, rhs) =>
              Typ.shared_names(
                ctx,
                ~met=Option.value_exn(Typ.meet(ctx, lhs, rhs)),
                lhs,
                rhs,
              )
              |> Typ.pretty_print;
            let list = ts =>
              Option.value_exn(Typ.meet_all(~empty=tu, ctx, ts))
              |> Typ.pretty_print;
            let expected = Typ.pretty_print(left);
            check(string, "branch", expected, branch(left, right));
            check(string, "other branch", expected, branch(right, left));
            check(string, "list", expected, list([left, right]));
            check(string, "other list", expected, list([right, left]));
          };
          compare([sv("x", ti), y], [y, sv("x", ti)]);
          compare([z, a, x, y], [y, z, a, x]);
          let m = Sig.item_of_member(Val("M", cs([st("T", ti)])));
          let t = st("M", tb);
          compare([m, t, y], [y, t, m]);
        },
      ),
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
            switch (Option.map(~f=Typ.written_term, Typ.meet(ctx, s, s))) {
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
          let prod = F.Typ.prod_entries([F.Typ.labeled("x", ti)]);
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
             statics names it. `f`'s own binder is also written `a`, and the
             outer `a` put under it by resolving `T` stays free. */
          let a = Typ.temp(Var(TyVar.at("a", Binder(Id.mk()))));
          let f_ty =
            Sig.find_value(
              Typ.sig_members(
                Grammar.Closed(
                  ClosedSig.of_items([
                    st("T", a),
                    sv(
                      "f",
                      F.Typ.poly(
                        F.TPat.var("a"),
                        F.Typ.type_member(TypeRoot("T")),
                      ),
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
            cs([st("T", ti), sv("x", F.Typ.type_member(TypeRoot("T")))]),
            closed,
          );
          check(
            option(typ),
            "read independently, x is Int",
            Some(ti),
            switch (Typ.written_term(closed)) {
            | Sig(s) => Sig.find_value(Typ.sig_members(s), "x")
            | _ => None
            },
          );
        },
      ),
      test_case(
        "close: a member before the type member keeps the name of the outer alias",
        `Quick,
        () => {
          let ctx =
            Ctx.extend_alias(ctx, TyVar.of_written("T"), Id.invalid, tb);
          check(
            typ,
            "closed",
            cs([sv("x", F.Typ.var("T")), st("T", ti)]),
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
            cs([
              st("T", rec_t),
              sv("x", F.Typ.type_member(TypeRoot("T"))),
            ]),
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
          let p_u = Typ.project(F.Typ.var("P"), ["U"]);
          check(
            typ,
            "closed",
            cs([
              sm("P", cs([st("U", ti)])),
              sv(
                "y",
                Typ.temp(
                  Path(
                    Select(
                      F.Typ.type_member(ValueRoot("P")),
                      TypeStep,
                      F.Label.label("U"),
                    ),
                  ),
                ),
              ),
            ]),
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
              st(
                "T",
                cs([
                  st("T", ti),
                  sv("x", F.Typ.type_member(TypeRoot("T"))),
                ]),
              ),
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
            Typ.has_unknown(cs([sv("x", ti), F.Sig.empty_hole()])),
          );
          check(
            bool,
            "without",
            false,
            Typ.has_unknown(cs([sv("x", ti)])),
          );
          let with_hole = cs([sv("x", ti), F.Sig.empty_hole()]);
          let without_hole = cs([sv("x", ti)]);
          check(
            bool,
            "a signature with a hole item is not equal_up_to_aliases to one without",
            false,
            Typ.equal_up_to_aliases(ctx, with_hole, without_hole)
            || Typ.equal_up_to_aliases(ctx, without_hole, with_hole),
          );
          check(
            bool,
            "two signatures with a hole item are equal_up_to_aliases",
            true,
            Typ.equal_up_to_aliases(ctx, with_hole, with_hole),
          );
        },
      ),
      test_case(
        "free_vars scopes an open signature's items sequentially",
        `Quick,
        () => {
          let p_t = Typ.project(F.Typ.var("P"), ["T"]);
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
      test_case(
        "nesting does not hide a function",
        `Quick,
        () => {
          let rec layers = (n, ty) =>
            n == 0 ? ty : layers(n - 1, F.Typ.list(ty));
          List.iter(
            [255, 256, 257, 512],
            ~f=n => {
              let at = t =>
                members(Typ.fun_in(ctx, cs([sv("x", layers(n, t))])));
              check(
                option(list(string)),
                "function",
                Some(["x"]),
                at(to_int),
              );
              check(option(list(string)), "data", None, at(ti));
            },
          );
        },
      ),
      test_case(
        "a loop in the raw context cannot mask a function beside it",
        `Quick,
        () => {
          let alias = (ctx, name, def) =>
            Ctx.extend_alias(ctx, TyVar.of_written(name), Id.mk(), def);
          let at = tail => {
            let ctx =
              alias(ctx, "L", F.Typ.var("R"))
              |> alias(_, "R", F.Typ.prod([F.Typ.var("L"), tail]));
            members(Typ.fun_in(ctx, F.Typ.var("L")));
          };
          check(option(list(string)), "function", Some([]), at(to_int));
          check(option(list(string)), "data", None, at(ti));
        },
      ),
      test_case(
        "an extension waiting for a sibling type",
        `Quick,
        () => {
          let left = F.Typ.type_member(TypeRoot("T"));
          let extension =
            F.Typ.prod_extension(left, F.Typ.prod([ti, to_int]));
          check(
            option(list(string)),
            "its entries are not known, which is an error where it is written",
            None,
            members(Typ.fun_in(ctx, extension)),
          );
        },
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

let meet_rec_binder_tests = {
  module F = IdTagged.FreshGrammar;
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
      let binder = F.TPat.var(name);
      Typ.bind_named(
        ctx,
        ~name=TyVar.at(name, Binder(TPat.rep_id(binder))),
        binder,
        Singleton(Typ.resolve_vars(ctx, ty)),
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
  module F = IdTagged.FreshGrammar;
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
        F.Typ.prod_entries([
          F.Typ.labeled(
            "T",
            F.Typ.prod_projection(F.Typ.var("M"), F.Label.label("T")),
          ),
        ]),
        Typ.Recursive(
          F.Typ.rec_(
            F.TPat.var("M"),
            F.Typ.prod_entries([
              F.Typ.labeled(
                "T",
                F.Typ.prod_projection(F.Typ.var("M"), F.Label.label("T")),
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
            | Recursive(t) =>
              switch (Typ.written_term(t)) {
              | Rec(binder, _) => Some(binder)
              | _ => None
              }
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
  module F = IdTagged.FreshGrammar;
  let x = F.TPat.var("x");
  let y = F.TPat.var("y");
  let int_list = F.Typ.rec_(x, F.Typ.prod([F.Typ.int(), F.Typ.var("x")]));
  let case = (name, expected, ty) =>
    test_case(name, `Quick, () =>
      check(typ, name, expected, Typ.head(Ctx.empty, ty))
    );
  (
    "Typ.head of a recursive type",
    [
      case(
        "a productive type unrolls one level",
        F.Typ.prod([F.Typ.int(), int_list]),
        int_list,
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
          F.Typ.prod([
            whole,
            F.Typ.rec_(y, F.Typ.prod([whole, F.Typ.var("y")])),
          ]),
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
          F.Typ.prod([F.Typ.int(), whole]),
          whole,
        );
      },
      case("a non-recursive type is unchanged", F.Typ.int(), F.Typ.int()),
    ],
  );
};

let meet_rec_tests = {
  module F = IdTagged.FreshGrammar;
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
  module F = IdTagged.FreshGrammar;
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

/* PROPERTY. A scope keeps no normal form for good of a type that only came by. The
   scope without names and that of the builtins last as long as the page. */
let keeps_none_of = (types: list(Typ.t), ctx: Ctx.t): bool => {
  let before = Typ.forms_held(ctx);
  List.iter(types, ~f=ty => ignore(Typ.normalize(ctx, ty): Typ.t));
  Typ.forms_held(ctx) == before;
};
let forgotten_tests = {
  open IdTagged.FreshGrammar.Typ;
  /* No two are alike, as what is written alike is found again: each reading of a
     program has other variables. */
  let many = make => List.init(30, ~f=i => make(Int.to_string(i)));
  let bound = i => {
    let a = TyVar.of_written("a" ++ i);
    poly(TPat.temp(Var(a)), Typ.temp(Var(a)));
  };
  let entry = i =>
    prod_projection(
      prod_entries([labeled("l" ++ i, int()), labeled("m", bool())]),
      IdTagged.FreshGrammar.Label.label("l" ++ i),
    );
  let recursive = i =>
    rec_(IdTagged.FreshGrammar.TPat.var("L"), prod([entry(i), var("L")]));
  let argument = i =>
    typ_param_ap(
      typ_abs(IdTagged.FreshGrammar.TPat.var("a"), var("a")),
      entry(i),
    );
  (
    "Typ.normalize forgets",
    [
      test_case(
        "editing a number under a recursive alias",
        `Quick,
        () => {
          let read = i => {
            open Test_Statics_Prelude;
            let src =
              Printf.sprintf(
                "type L(a) = +Ni +Co(a, L(a)) in let x : L(Int) = Co(%d, Ni) in x",
                i,
              );
            check(
              Alcotest.int,
              src,
              0,
              List.length(errors(statics(parse_exp(src)))),
            );
          };
          read(1);
          let before = Typ.forms_held(Ctx.empty);
          read(2);
          check(
            Alcotest.int,
            "empty scope",
            before,
            Typ.forms_held(Ctx.empty),
          );
        },
      ),
      test_case(
        "a value outside the normal scope",
        `Quick,
        () => {
          let (ctx, x) =
            Typ.bind_var(Ctx.empty, ~name="x", ~id=Id.mk(), ~typ=int(), ());
          check(
            Alcotest.bool,
            "keeps none",
            true,
            keeps_none_of([Typ.temp(Var(x))], ctx),
          );
        },
      ),
    ]
    @ List.concat_map(
        [
          ("without names", Ctx.empty),
          ("of the builtins", Builtins.ctx_init(None)),
        ],
        ~f=((scope, ctx)) =>
        List.map(
          [
            ("names that the type binds", bound),
            ("entries", entry),
            ("entries in recursive types", recursive),
            ("entries in arguments", argument),
          ],
          ~f=((what, make)) =>
          test_case(what ++ ", in the scope " ++ scope, `Quick, () =>
            check(
              Alcotest.bool,
              "keeps none",
              true,
              keeps_none_of(many(make), ctx),
            )
          )
        )
      ),
  );
};

let bind_alias = (ctx, name, id, ty) =>
  Typ.bind_named(
    ctx,
    ~name=TyVar.at(name, Binder(id)),
    IdTagged.fast_copy(id, IdTagged.FreshGrammar.TPat.var(name)),
    Singleton(Typ.resolve_vars(ctx, ty)),
  );

let normalize_tests = (
  "Typ.normalize",
  IdTagged.FreshGrammar.Typ.[
    test_case(
      "A lookup follows a rebound alias through the same path",
      `Quick,
      () => {
        let site = Id.mk();
        let b = Id.mk();
        let member_id = Id.mk();
        let binder = Id.mk();
        let path = Typ.project(var("M"), ["T"]);
        let a = var("A");
        let scope = (base, ty) => {
          let ctx = bind_alias(Ctx.empty, "B", b, base);
          let (ctx, _) =
            Typ.bind_var(
              ctx,
              ~name="M",
              ~id=site,
              ~typ=
                cs([
                  Sig.type_item(
                    ~id=member_id,
                    "T",
                    Typ.resolve_vars(ctx, ty),
                  ),
                ]),
              (),
            );
          bind_alias(ctx, "A", binder, path);
        };
        let check_head = (what, ctx, expected) =>
          check(
            typ,
            what,
            expected,
            Typ.head(ctx, Typ.resolve_vars(ctx, a)),
          );
        let named = var("B");
        let ctx = scope(int(), named);
        check_head("first", ctx, int());
        check_head("shadow B", bind_alias(ctx, "B", Id.mk(), bool()), int());
        check_head("edit B", scope(bool(), named), bool());
        check_head("edit M.T", scope(int(), bool()), bool());
        check_head("return to the first scope", ctx, int());
        /* A type of the same name cannot provide a path's value. */
        let both = bind_alias(ctx, "M", Id.mk(), bool());
        check(
          typ,
          "M as a type",
          bool(),
          Typ.head(both, Typ.resolve_vars(both, var("M"))),
        );
        check_head("M as a path root", both, int());
      },
    ),
    test_case(
      "An unresolved link can become a type in the next scope",
      `Quick,
      () => {
        let a = Id.mk();
        let rhs = var("B");
        let read = before => {
          let ctx = bind_alias(before, "A", a, rhs);
          Typ.head(ctx, Typ.resolve_vars(ctx, var("A")));
        };
        check(
          Alcotest.bool,
          "missing B",
          true,
          Typ.is_unknown(Ctx.empty, read(Ctx.empty)),
        );
        let before = bind_alias(Ctx.empty, "B", Id.mk(), int());
        check(typ, "insert B before A", int(), read(before));
        check(
          Alcotest.bool,
          "removed B",
          true,
          Typ.is_unknown(Ctx.empty, read(Ctx.empty)),
        );
      },
    ),
    test_case(
      "The names of a module member follow siblings and external aliases once",
      `Quick,
      () => {
        let member = (x, ty) => Sig.type_item(~id=Id.mk(), x, ty);
        let bind = (ctx, name, items) => {
          let (ctx, root) =
            Typ.bind_var(ctx, ~name, ~id=Id.mk(), ~typ=cs(items), ());
          (ctx, x => Typ.project(Typ.temp(Var(root)), [x]));
        };
        let (ctx, a) = bind(Ctx.empty, "A", [member("T", int())]);
        let (ctx, b) =
          bind(
            ctx,
            "B",
            [
              member("U", a("T")),
              member("V", type_member(TypeRoot("U"))),
            ],
          );
        let (ctx, c) = bind(ctx, "C", [member("W", b("V"))]);
        let names = ty =>
          Typ.names_of(Typ.normalize(ctx, ty))
          |> List.map(~f=(n: IdTagged.IdTag.called) => n.name);
        check(
          Alcotest.list(typ),
          "outside",
          [b("U"), a("T")],
          names(b("U")),
        );
        check(
          Alcotest.list(typ),
          "through a sibling",
          [c("W"), b("V"), b("U"), a("T")],
          names(c("W")),
        );
      },
    ),
    test_case(
      "Type-level beta reduction",
      `Quick,
      () => {
        let ctx = Builtins.ctx_init(None);
        let ty =
          typ_param_ap(
            typ_abs(
              Var(TyVar.of_written("a")) |> TPat.temp,
              list(var("a")),
            ),
            int(),
          );
        check(
          typ,
          "beta-normalized type application",
          list(int()),
          Typ.normalize(ctx, ty),
        );
      },
    ),
    test_case(
      "Parameterized alias application normalizes",
      `Quick,
      () => {
        let option_ty =
          typ_abs(
            Var(TyVar.of_written("a")) |> TPat.temp,
            sum([
              ConstructorMap.Variant(
                "None",
                ConstructorMap.empty_variant_ann,
                None,
              ),
              Variant(
                "Some",
                ConstructorMap.empty_variant_ann,
                Some(var("a")),
              ),
            ]),
          );
        let ctx =
          Ctx.extend_alias(
            Builtins.ctx_init(None),
            TyVar.of_written("Option"),
            Id.invalid,
            ~typ_kind=TypKind.of_param_count(1),
            option_ty,
          );
        let normalized =
          Typ.normalize(ctx, typ_param_ap(var("Option"), int()));
        check(
          typ,
          "instantiated option",
          sum([
            ConstructorMap.Variant(
              "None",
              ConstructorMap.empty_variant_ann,
              None,
            ),
            Variant("Some", ConstructorMap.empty_variant_ann, Some(int())),
          ]),
          normalized,
        );
      },
    ),
    test_case(
      "Recursive parameterized alias exposes sum constructors",
      `Quick,
      () => {
        let list_name = "List";
        let param = Var(TyVar.of_written("a")) |> TPat.temp;
        let recursive_list_a = typ_param_ap(var(list_name), var("a"));
        let list_body =
          typ_abs(
            param,
            sum([
              ConstructorMap.Variant(
                "Nil",
                ConstructorMap.empty_variant_ann,
                None,
              ),
              Variant(
                "Cons",
                ConstructorMap.empty_variant_ann,
                Some(prod([var("a"), recursive_list_a])),
              ),
            ]),
          );
        let list_ty =
          Rec(Var(TyVar.of_written(list_name)) |> TPat.temp, list_body)
          |> Typ.temp;
        let ctx =
          Ctx.extend_alias(
            Builtins.ctx_init(None),
            TyVar.of_written(list_name),
            Id.invalid,
            ~typ_kind=TypKind.of_param_count(1),
            list_ty,
          );
        let constructors =
          Typ.get_sum_constructors(
            ctx,
            typ_param_ap(var(list_name), int()),
          );
        check(
          Alcotest.bool,
          "recursive list constructors found",
          true,
          Option.is_some(constructors),
        );
      },
    ),
  ],
);

/* Type functions, recursive families and multi-binder quantifiers. */
let type_function_tests = {
  let ctx = Builtins.ctx_init(Some(Int));
  /* Resolved, as the types statics compares are. */
  let parse = (src: string): Typ.t =>
    switch (
      Haz3lcore.Parser.to_segment(src, ~root=Typ)
      |> Option.map(~f=Haz3lcore.MakeTerm.for_projection)
    ) {
    | Some(Some(Typ(t))) => Typ.resolve_vars(ctx, t)
    /* Only a parsed type is usable; any other result means the test's source is
       wrong. */
    | _ => Alcotest.failf("could not parse the type `%s`", src)
    };
  let consistent = (a, b) => Typ.is_consistent(ctx, parse(a), parse(b));
  /* `type NU(a) = + Nil + Cons(a, NU((Int, a)))`, as statics stores it */
  let nu = {
    let body = parse("+ Nil + Cons(a, NU((Int, a)))");
    Typ.fresh(
      Rec(
        TPat.fresh(Var(TyVar.of_written("NU"))),
        Typ.fresh(TypAbs(TPat.fresh(Var(TyVar.of_written("a"))), body)),
      ),
    );
  };
  let nu_at = arg => Typ.fresh(TypParamAp(nu, parse(arg)));
  (
    "Typ.type_functions",
    [
      test_case("multi-binder poly meets up to renaming", `Quick, () =>
        check(
          bool,
          "consistent",
          true,
          consistent("poly a, b -> (a, b)", "poly c, d -> (c, d)"),
        )
      ),
      test_case("multi-binder poly binder order matters", `Quick, () =>
        check(
          bool,
          "inconsistent",
          false,
          consistent("poly a, b -> (a, b)", "poly c, d -> (d, c)"),
        )
      ),
      test_case("poly binder counts must agree", `Quick, () =>
        check(
          bool,
          "inconsistent",
          false,
          consistent("poly a, b -> a", "poly a -> a"),
        )
      ),
      test_case("multi-binder abs meets up to renaming", `Quick, () =>
        check(
          bool,
          "consistent",
          true,
          consistent("abs a, b -> (a, b)", "abs x, y -> (x, y)"),
        )
      ),
      test_case("beta takes a TypTuple for a multi-binder abs", `Quick, () =>
        check(
          typ,
          "reduced",
          parse("(Int, Bool)"),
          Typ.normalize(ctx, parse("(abs a, b -> (a, b))(Int, Bool)")),
        )
      ),
      test_case("a single tuple argument is not two arguments", `Quick, () =>
        check(
          bool,
          "an error, which is `?`",
          true,
          Typ.written_unknown(
            Typ.head(ctx, parse("(abs a, b -> (a, b))((Int, Bool))")),
          ),
        )
      ),
      test_case("multi-binder substitution is simultaneous", `Quick, () =>
        check(
          typ,
          "(b, Int), not (Int, Int)",
          parse("(b, Int)"),
          Typ.subst_many(
            [parse("b"), parse("Int")],
            [
              TPat.fresh(Var(TyVar.of_written("a"))),
              TPat.fresh(Var(TyVar.of_written("b"))),
            ],
            parse("(a, b)"),
          ),
        )
      ),
      /* `parse` keeps the parentheses as nodes, which `pretty_print` drops:
         it prints the ones the type needs. */
      test_case("a parenthesized name in a signature", `Quick, () =>
        check(
          string,
          "name",
          "{ let x : Int }",
          Typ.pretty_print(parse("{ let (x) : Int }")),
        )
      ),
      test_case("a missing signature name keeps its annotation", `Quick, () =>
        check(
          string,
          "field",
          "{ let ? : Int }",
          Typ.pretty_print(parse("{ let _ : Int }")),
        )
      ),
      test_case("a printed type reads back as itself", `Quick, () =>
        List.iter(
          ~f=src => check(string, src, src, Typ.pretty_print(parse(src))),
          [
            "(abs a -> a)(Int)",
            "(abs a -> abs b -> a)(Int)(Bool)",
            "(poly a -> a)(Int)",
            "(rec t -> t)(Int)",
            "(Int -> Int)(Int)",
            "(abs a -> a)..l",
            "F(Int)",
            "F(Int)(Bool)",
            "F(Int, Bool)",
            "F((Int, Bool))",
            "M.T(Int)",
            "M.N.T",
            "F(Int)..l",
            "(l=Int, m=Bool)..l",
            "((?), ?, _=?, l=?)",
            "{ module M }",
            "{ type T = Int; module M : { let x : T } }",
            "{ module T : { type U = Bool }; type T = Int; module M : { let x : T } }",
            "{ module M : (+A) : Int }",
            "{ let x : Bool : Int }",
            "{ let x : (+A) : Int }",
          ],
        )
      ),
      test_case(
        "a normalized type application to a tuple keeps one pair of tuple parens",
        `Quick,
        () => {
          let ctx =
            Ctx.extend_tvar(
              Ctx.empty,
              {
                name: TyVar.of_written("F"),
                in_term: TyVar.of_written("F"),
                id: Id.invalid,
                written_at: None,
                kind: Abstract,
                typ_kind: Arrow([Type], Type),
              },
            );
          List.iter(
            ~f=
              src =>
                check(
                  string,
                  src,
                  src,
                  Typ.pretty_print(Typ.normalize(ctx, parse(src))),
                ),
            [
              "F((Int, Bool))",
              "F((a=Int, b=Bool))",
              "F((a=Int))",
              "F((_=Int))",
            ],
          );
        },
      ),
      test_case("a written type function is applied for display", `Quick, () =>
        List.iter(
          ~f=
            ((src, shown)) =>
              check(
                string,
                src,
                shown,
                Typ.pretty_print(Typ.as_displayed(parse(src))),
              ),
          [
            ("(abs a -> a)(Int)", "Int"),
            ("(abs a -> abs b -> (a, b))(Int)(Bool)", "(Int, Bool)"),
            ("(abs a, b -> (a, b))(Int, Bool)", "(Int, Bool)"),
            ("[(abs a -> a)((abs b -> [b])(Int))]", "[[Int]]"),
            ("(abs a, b -> (a, b))(Int, _)", "abs d -> (Int, d)"),
            ("(abs a, b -> (a, b))(Int, _)(Bool)", "(Int, Bool)"),
            ("(abs a -> M.T(a))(Int)", "M.T(Int)"),
            (
              "(abs a -> (l=a, a))((m=Int, Bool))",
              "(l=(m=Int, Bool), (m=Int, Bool))",
            ),
            /* An entry that is a parameter takes no label, whatever it is. */
            ("(abs a -> (a, ?, _=a, l=a))(?)", "((?), ?, _=?, l=?)"),
            ("(abs a -> F)(Int)(_)", "abs d -> F(d)"),
            /* No name is expanded, and no other application changes. */
            ("F(Int)", "F(Int)"),
            ("F(Int, _)", "F(Int, _)"),
            ("M.T", "M.T"),
            ("?(Int)", "?(Int)"),
            (
              "(rec t -> abs a -> [t(a)])(Int)",
              "(rec t -> abs a -> [t(a)])(Int)",
            ),
            /* Ill-kinded: not applied, or applied without end. */
            ("(abs a, b -> a)(Int)", "(abs a, b -> a)(Int)"),
            (
              "(abs x -> x(x))(abs x -> x(x))",
              "(abs x -> x(x))(abs x -> x(x))",
            ),
          ],
        )
      ),
      test_case(
        "applying a written type function for display captures nothing",
        `Quick,
        () =>
        check(
          typ,
          "the argument b is not the poly's",
          parse("poly c -> (b, c)"),
          Typ.as_displayed(parse("(abs a -> poly b -> (a, b))(b)")),
        )
      ),
      test_case("normalize expands an applied alias", `Quick, () =>
        check(
          bool,
          "a sum",
          true,
          switch (
            Typ.written_term(
              Typ.normalize(
                ctx,
                Typ.resolve_vars(ctx, parse("Option(Int)")),
              ),
            )
          ) {
          | Sum(_) => true
          /* The alias must expand to a sum, so any other form is a failure. */
          | _ => false
          },
        )
      ),
      test_case("a recursive family at an argument unfolds once", `Quick, () =>
        check(
          bool,
          "Cons payload refers to the family at (Int, Bool)",
          true,
          switch (Typ.get_sum_constructors(ctx, nu_at("Bool"))) {
          | Some(sm) =>
            switch (ConstructorMap.get_entry("Cons", sm)) {
            | Some(Some(ty)) =>
              switch (Typ.written_term(ty)) {
              | Prod([_, Unlabeled(tail)]) =>
                Typ.fast_equal(tail, nu_at("(Int, Bool)"))
              | _ => false
              }
            /* `Cons` must carry a pair ending in the family, so any other
               payload is a failure. */
            | _ => false
            }
          | None => false
          },
        )
      ),
      test_case("a non-uniform family meets itself", `Quick, () =>
        check(
          bool,
          "consistent",
          true,
          Typ.is_consistent(ctx, nu_at("Bool"), nu_at("Bool")),
        )
      ),
      test_case(
        "a non-uniform family at different arguments: no meet, terminates",
        `Quick,
        () =>
        check(
          bool,
          "inconsistent",
          false,
          Typ.is_consistent(ctx, nu_at("Bool"), nu_at("Int")),
        )
      ),
      test_case(
        "a family meets its own unfolding",
        `Quick,
        () => {
          /* The projection cannot reduce until q is known. */
          let ctx =
            Typ.bind_apart(ctx, TPat.fresh(Var(TyVar.of_written("q"))));
          List.iter(
            ["Bool", "q.x"],
            ~f=arg => {
              let family = nu_at(arg);
              let unfolded = Typ.head(ctx, family);
              check(
                bool,
                arg,
                true,
                Typ.is_consistent(ctx, family, unfolded),
              );
            },
          );
        },
      ),
    ],
  );
};

/* Every id of a type, as often as it occurs */
let ids_of_typ = (t: Typ.t): list(Id.t) => {
  let found = ref([]);
  let _ =
    Grammar.map_typ_annotation(
      (a: IdTagged.IdTag.t) => {
        found := a.ids @ found^;
        a;
      },
      t,
    );
  found^;
};

let embed = e => Typ.fresh(Unknown(Hole(MultiHole([Exp(e)]))));
let id_refresh_tests = {
  module F = IdTagged.FreshGrammar;
  let id_list = list(testable_id);
  let invalid_ids = ty =>
    List.filter(ids_of_typ(ty), ~f=Id.equal(Id.invalid));
  let repeated_ids = ty => {
    let ids = ids_of_typ(ty);
    List.filter(ids, ~f=id => List.count(ids, ~f=Id.equal(id)) > 1);
  };
  /* (a=Int, b=Int)..a, its labels and their `=` tiles having ids */
  let labeled = () =>
    F.Typ.prod_projection(
      F.Typ.prod_entries([
        F.Typ.labeled("a", F.Typ.int()),
        F.Typ.labeled("b", F.Typ.int()),
      ]),
      F.Label.label("a"),
    );
  (
    "Typ id refreshes",
    [
      test_case(
        "all_ids_temp makes a label's and an = tile's ids temporary",
        `Quick,
        () =>
        check(
          id_list,
          "only temporary ids",
          ids_of_typ(Typ.all_ids_temp(labeled())),
          invalid_ids(Typ.all_ids_temp(labeled())),
        )
      ),
      test_case(
        "replace_temp gives a label and an = tile fresh ids",
        `Quick,
        () => {
          let ty = Typ.replace_temp(Typ.all_ids_temp(labeled()));
          check(id_list, "no temporary ids", [], invalid_ids(ty));
          check(id_list, "no repeated ids", [], repeated_ids(ty));
        },
      ),
      test_case(
        "uniquify_ids makes repeated = tile ids distinct",
        `Quick,
        () => {
          let eq = IdTagged.IdTag.fresh();
          let ty =
            F.Typ.prod_entries([
              F.Typ.labeled(~ann=eq, "a", F.Typ.int()),
              F.Typ.labeled(~ann=eq, "b", F.Typ.int()),
            ]);
          check(
            id_list,
            "no repeated ids",
            [],
            repeated_ids(fst(Typ.uniquify_ids(ty))),
          );
        },
      ),
      test_case(
        "show_vars_in gives each occurrence of an embedded expression its own ids",
        `Quick,
        () => {
          let p = embed(F.Exp.tuple([F.Exp.var("a"), F.Exp.var("b")]));
          let ty = F.Typ.arrow(p, p);
          let (shown, _) = Typ.show_vars_in([ty], ty);
          let ids = ids_of_typ(shown);
          check(int, "all nine nodes", 9, List.length(ids));
          check(
            int,
            "distinct ids",
            9,
            List.length(List.dedup_and_sort(ids, ~compare=Id.compare)),
          );
          let original = [Typ.rep_id(ty), ...ids_of_typ(p)];
          check(
            list(int),
            "every original id appears once",
            List.map(original, ~f=_ => 1),
            List.map(original, ~f=id => List.count(ids, ~f=Id.equal(id))),
          );
        },
      ),
      test_case(
        "a singleton tuple inside a type hole owns its own =, also in a pattern",
        `Quick,
        () => {
          let ann = IdTagged.IdTag.fresh();
          let pat =
            F.Pat.(tuple_entries(~ann, [labeled(~ann, "a", var("x"))]));
          let exp =
            F.Exp.(tuple_entries(~ann, [labeled(~ann, "a", var("y"))]));
          let proof = embed(F.Exp.let_(pat, exp, F.Exp.var("x")));
          let (shown, repeats) = Typ.uniquify_ids(proof);
          let owns = (node, entries) =>
            check(
              id_list,
              "the tuple and its =",
              IdTagged.ids(node),
              TupleEntry.eq_ids(entries),
            );
          switch (Typ.written_term(shown)) {
          | Unknown(
              Hole(
                MultiHole([
                  Exp({
                    term:
                      Let(
                        { term: Tuple(ps), _ } as p,
                        { term: Tuple(es), _ } as e,
                        _,
                      ),
                    _,
                  }),
                ]),
              ),
            ) =>
            owns(p, ps);
            owns(e, es);
            check(
              bool,
              "the two tuples apart",
              false,
              Id.equal(IdTagged.rep_id(p), IdTagged.rep_id(e)),
            );
            check(int, "only one id replaced", 1, Id.Map.length(repeats));
          /* Fixture embeds a let with two tuples in a hole; renaming preserves its constructors. */
          | _ => fail("expected an expression with two tuples")
          };
        },
      ),
      /* (a=(b=Int, c=Int)) twice, its outer = holding the
         product's ids as a printed singleton's does */
      test_case(
        "uniquify_ids keeps a singleton product's = on its product's ids",
        `Quick,
        () => {
          let tag = IdTagged.IdTag.fresh();
          let single = () => {
            let inner =
              F.Typ.(
                prod_entries([labeled("b", int()), labeled("c", int())])
              );
            F.Typ.prod_entries(
              ~ann=tag,
              [F.Typ.labeled(~ann=tag, "a", inner)],
            );
          };
          let (ty, _) = Typ.uniquify_ids(F.Typ.arrow(single(), single()));
          check(
            int,
            "only the two outer pairs repeat",
            4,
            List.length(repeated_ids(ty)),
          );
          let eq_owned =
            switch (Typ.written_term(ty)) {
            | Arrow(t1, t2) =>
              List.map([t1, t2], ~f=(t: Typ.t) =>
                switch (Typ.written_term(t)) {
                | Prod(entries) =>
                  List.equal(
                    Id.equal,
                    TupleEntry.eq_ids(entries),
                    Typ.ids(t),
                  )
                | _ => fail("expected a product")
                }
              )
            | _ => fail("expected an arrow")
            };
          check(
            list(bool),
            "each = on its own product's ids",
            [true, true],
            eq_owned,
          );
          check(
            Alcotest.bool,
            "the two products apart",
            false,
            switch (Typ.written_term(ty)) {
            | Arrow(t1, t2) =>
              List.exists(Typ.ids(t1), ~f=id =>
                List.mem(Typ.ids(t2), id, ~equal=Id.equal)
              )
            | _ => fail("expected an arrow")
            },
          );
        },
      ),
      test_case(
        "show_vars_in gives a label and an = tile ids",
        `Quick,
        () => {
          let ty = Typ.all_ids_temp(labeled());
          let (shown, _) = Typ.show_vars_in([ty], ty);
          check(id_list, "no temporary ids", [], invalid_ids(shown));
          check(id_list, "no repeated ids", [], repeated_ids(shown));
        },
      ),
    ],
  );
};

let explicit_unlabel_tests = {
  module F = IdTagged.FreshGrammar;
  /* labels compared as written: fast_equal equates `_ = t` and `t` */
  let written = testable(Fmt.using(Typ.show, Fmt.string), Typ.equal);
  let entry = (l, ty) => F.Typ.prod_entries([F.Typ.labeled'(l, ty)]);
  (
    "Typ explicit _ entries",
    [
      test_case(
        "match_synswitch lines an explicit _ up with an unlabeled entry",
        `Quick,
        () =>
        check(
          written,
          "the _ is kept and its type flows on",
          entry(F.Label.explicit_non_label(), F.Typ.int()),
          Typ.match_synswitch(
            entry(F.Label.explicit_non_label(), F.Typ.unknown(SynSwitch)),
            F.Typ.prod([F.Typ.int()]),
          ),
        )
      ),
      test_case(
        "match_synswitch gives an unknown label the label it meets", `Quick, () =>
        check(
          written,
          "the unknown label takes a",
          entry(F.Label.label("a"), F.Typ.int()),
          Typ.match_synswitch(
            entry(F.Label.empty_hole(), F.Typ.unknown(SynSwitch)),
            entry(F.Label.label("a"), F.Typ.int()),
          ),
        )
      ),
      test_case(
        "meet keeps an explicit _ against an unlabeled entry", `Quick, () =>
        check(
          option(written),
          "the _ is kept",
          Some(entry(F.Label.explicit_non_label(), F.Typ.int())),
          Typ.meet(
            Ctx.empty,
            entry(F.Label.explicit_non_label(), F.Typ.int()),
            F.Typ.prod([F.Typ.unknown(Internal)]),
          ),
        )
      ),
      test_case("meet gives an explicit _ no label", `Quick, () =>
        check(
          option(written),
          "no meet",
          None,
          Typ.meet(
            Ctx.empty,
            entry(F.Label.explicit_non_label(), F.Typ.unknown(Internal)),
            entry(F.Label.label("a"), F.Typ.int()),
          ),
        )
      ),
    ],
  );
};

/* What the mentions in a type refer to: a binder of the type itself, which is
   found by name, or a name of the context. */
let own_binder_tests = {
  module W = IdTagged.FreshGrammar;
  let resolve = Typ.resolve_vars(Ctx.empty);
  /* For each type variable in [ty], in the order it is written, how many
     binders of [ty] are between it and its own, or None for a name that none
     of them binds. */
  let indices = (ty: Typ.t): list(option(int)) => {
    let found = ref([]);
    let rec go = (bound, ty: Typ.t): Typ.t =>
      Typ.map_term(
        ~f_typ=
          (continue, ty) =>
            switch (Typ.written_term(ty)) {
            | Var(x) =>
              let index =
                List.findi(bound, ~f=(_, y) =>
                  Option.equal(TyVar.equal, Some(x), y)
                )
                |> Option.map(~f=fst);
              found := [index, ...found^];
              ty;
            | Poly(tp, body)
            | Rec(tp, body) =>
              ignore(go([TPat.tyvar_of_utpat(tp), ...bound], body));
              ty;
            /* No other form in these tests binds. */
            | _ => continue(ty)
            },
        ty,
      );
    ignore(go([], ty));
    List.rev(found^);
  };
  let a = W.TPat.var("a");
  let b = W.TPat.var("b");
  let t = W.TPat.var("T");
  let int_list =
    W.Typ.rec_(W.TPat.var("L"), W.Typ.prod([W.Typ.int(), W.Typ.var("L")]));
  (
    "Typ own binders",
    [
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
                written_at: Some(id),
                in_term: TyVar.of_written("T"),
                id,
                kind: Abstract,
                typ_kind: TypKind.Type,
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
            switch (Typ.written_term(ty)) {
            | Var(x) =>
              let site =
                switch (TyVar.site(x)) {
                | Some(Binder(id)) => Some(id)
                | Some(Builtin | PathRoot(_))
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
    switch (Typ.written_term(ty)) {
    | Poly(_, body)
    | Rec(_, body)
    | List(body)
    | Path(Select(body, _, _))
    | ProdProjection(body, _) => [body]
    | Path(Call(p, t) | Instantiate(p, t) | Narrow(p, t)) => [p, t]
    | Path(Literal(_) | Hidden(_) | This) => []
    | Arrow(a, b) => [a, b]
    | Prod(entries) => List.map(~f=TupleEntry.value, entries)
    | Sig(s) =>
      List.filter_map(Sig.items(s), ~f=item =>
        switch (Sig.member_of_item(item)) {
        | Some(Val(_, ty) | TypeManifest(_, ty)) => Some(ty)
        | Some(TypeAbstract(_))
        | None => None
        }
      )
    | TypeMember(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Deferral
    | Label(_)
    | Var(_)
    | Parens(_)
    | Projector(_)
    | Sum(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | ProdExtension(_) => []
    };
  let gen =
    QCheck.Gen.(
      sized_size(
        int_range(1, 9),
        fix((self, n) => {
          let name = oneof_list(["T", "U", "M"]);
          let leaf =
            oneof_weighted([
              (4, map(W.Typ.var, name)),
              (
                1,
                map(
                  name =>
                    W.Typ.prod_projection(
                      W.Typ.var(name),
                      W.Label.label("T"),
                    ),
                  name,
                ),
              ),
              (1, return(W.Typ.int())),
              (1, return(W.Typ.unknown(Hole(EmptyHole)))),
            ]);
          let pattern =
            oneof_weighted([
              (5, map(W.TPat.var, name)),
              (1, return(TPat.fresh(EmptyHole))),
            ]);
          n <= 0
            ? leaf
            : oneof_weighted([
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
    let (_, rewrap) = Typ.unwrap_written(ty);
    let under =
      switch (Typ.written_term(ty)) {
      | Poly(tp, body) =>
        List.map(shrink(body), ~f=body => rewrap(Poly(tp, body)))
      | Rec(tp, body) =>
        List.map(shrink(body), ~f=body => rewrap(Rec(tp, body)))
      | TypeMember(_)
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | Deferral
      | Label(_)
      | Var(_)
      | Parens(_)
      | Projector(_)
      | Sum(_)
      | Path(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | List(_)
      | Arrow(_)
      | Prod(_)
      | TypAbs(_)
      | TypParamAp(_)
      | TypTuple(_)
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
  let closed = ty => TypeDecl.close(ctx, resolved(ty));
  /* Number binders, and the type members of signatures, in traversal order,
     independently of their names and node ids. A displayed occurrence must
     still refer to the same one, or to the same variable of the context, as
     the original, where a member is referred to by where it is. */
  let bindings = (ty: Typ.t): list(Binding.t) => {
    let next = ref(0);
    let number = () => {
      let n = next^;
      next := n + 1;
      n;
    };
    /* [bound]: the names in scope, the innermost first. [members]: the type
       members of each signature around, the innermost first. */
    let rec go = (bound, members, ty: Typ.t) =>
      switch (Typ.written_term(ty)) {
      | Poly(tp, body)
      | Rec(tp, body) =>
        go([(TPat.tyvar_of_utpat(tp), number()), ...bound], members, body)
      | Var(x) => [
          switch (
            List.find(bound, ~f=((name, _)) =>
              Option.equal(TyVar.equal, name, Some(x))
            )
          ) {
          | Some((_, binder)) => Binding.Own(binder)
          | None => Free(x)
          },
        ]
      | Sig(s) =>
        let (_, _, found) =
          List.fold_left(
            Sig.items(s),
            ~init=(bound, [], []),
            ~f=((bound, own, found), item: Sig.t) => {
              let within =
                switch (Sig.typ_of_item(item)) {
                | Some(ty) => go(bound, [own, ...members], ty)
                | None => []
                };
              let (bound, own) =
                switch (item.term, Sig.member_of_item(item)) {
                | (
                    SigType(tp, _),
                    Some(TypeManifest(label, _) | TypeAbstract(label, _)),
                  ) =>
                  let n = number();
                  (
                    [(TPat.tyvar_of_utpat(tp), n), ...bound],
                    [(label, n), ...own],
                  );
                | (_, _) => (bound, own)
                };
              (bound, own, [within, ...found]);
            },
          );
        List.concat(List.rev(found));
      | TypeMember({ up, root: TypeRoot(label), _ }) => [
          switch (
            List.nth(members, up)
            |> Option.bind(~f=List.Assoc.find(~equal=String.equal, _, label))
          ) {
          | Some(n) => Own(n)
          | None => Dangling(up)
          },
        ]
      /* A path is its root. A module shows as it was written. */
      | TypeMember({ root: ValueRoot(root), _ }) => [
          Free(TyVar.of_written(root)),
        ]
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | Deferral
      | Label(_)
      | Parens(_)
      | Projector(_)
      | Sum(_)
      | Path(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | TypAbs(_)
      | TypParamAp(_)
      | TypTuple(_)
      | List(_)
      | Arrow(_)
      | Prod(_) => List.concat_map(children(ty), ~f=go(bound, members))
      };
    go([], [], ty);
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
        "show_vars_in preserves every binding, including repeated type instances",
        ty => {
        let ty = closed(ty);
        let ty = Typ.temp(Prod([Unlabeled(ty), Unlabeled(ty)]));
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

/* Typ.is_syn_switch is true only for a bare Unknown(SynSwitch); unlike
   Typ.is_syn it does not look through Parens or Projector. */
let is_syn_switch_tests = {
  let syn = Typ.temp(Unknown(SynSwitch): Typ.term);
  let case = (name, ty: Typ.term, expected) =>
    test_case(name, `Quick, () =>
      check(bool, name, expected, Typ.is_syn_switch(Typ.temp(ty)))
    );
  (
    "Typ.is_syn_switch",
    [
      case("bare SynSwitch", Unknown(SynSwitch), true),
      case("hole", Unknown(Hole(EmptyHole)), false),
      case("internal", Unknown(Internal), false),
      case("int", Atom(Atom.Int), false),
      case("parenthesized SynSwitch", Parens(syn), false),
      case(
        "SynSwitch under a projector",
        Projector(
          {
            kind: ProjectorKind.Fold,
            model: "",
          },
          syn,
        ),
        false,
      ),
    ],
  );
};

/* A rec whose binder its body never uses is its body. */
module UnusedRecBinder = {
  /* A `rec` whose binder its body never uses is its body, so a step that
     sees through it (`_ : (rec x -> ?)` to `_`, type `?`) preserves the
     type. */
  let preservation_rec_unused_binder =
    test_case(
      "`?` is as precise as `rec x -> ?`",
      `Quick,
      () => {
        let unknown = () => Typ.fresh(Unknown(Internal));
        let vacuous = (binder: TPat.term, body) =>
          Typ.fresh(Rec(TPat.fresh(binder), body));
        List.iter(
          [
            ("rec x -> ?", vacuous(Var(TyVar.of_written("x")), unknown())),
            ("rec ? -> ?", vacuous(EmptyHole, unknown())),
          ],
          ~f=((name, ty)) => {
            check(
              bool,
              "? is as precise as " ++ name,
              true,
              Typ.is_more_precise(Ctx.empty, unknown(), ty),
            );
            check(
              bool,
              name ++ " is as precise as ?",
              true,
              Typ.is_more_precise(Ctx.empty, ty, unknown()),
            );
          },
        );
        let rec_int = vacuous(Var(TyVar.of_written("x")), F.Typ.int());
        check(
          bool,
          "Int is as precise as rec x -> Int",
          true,
          Typ.is_more_precise(Ctx.empty, F.Typ.int(), rec_int),
        );
        check(
          bool,
          "rec x -> Int is as precise as Int",
          true,
          Typ.is_more_precise(Ctx.empty, rec_int, F.Typ.int()),
        );
        /* A binder the body uses stays: Int is not one unrolling of it. */
        let real_rec =
          Typ.fresh(
            Rec(
              TPat.fresh(Var(TyVar.of_written("x"))),
              Typ.fresh(
                Prod([
                  Unlabeled(Typ.fresh(Atom(Int))),
                  Unlabeled(Typ.fresh(Var(TyVar.of_written("x")))),
                ]),
              ),
            ),
          );
        check(
          bool,
          "Int is as precise as rec x -> (Int, x)",
          false,
          Typ.is_more_precise(Ctx.empty, Typ.fresh(Atom(Int)), real_rec),
        );
        check(
          bool,
          "rec x -> (Int, x) is as precise as Int",
          false,
          Typ.is_more_precise(Ctx.empty, real_rec, Typ.fresh(Atom(Int))),
        );
      },
    );

  let tests = [preservation_rec_unused_binder];
};

/* `is_more_precise` asks whether the meet of two types is the first of them.
   `meet` may answer with the second type's spelling, or with an alias,
   module path, or projection resolved, so precision is decided on the types
   themselves rather than raw syntax. */
let is_more_precise_tests = {
  let check_equiv = (ctx, label, a, b) => {
    check(
      Alcotest.bool,
      label ++ " (left <= right)",
      true,
      Typ.is_more_precise(ctx, a, b),
    );
    check(
      Alcotest.bool,
      label ++ " (right <= left)",
      true,
      Typ.is_more_precise(ctx, b, a),
    );
  };
  let check_strict = (ctx, label, narrower, wider) => {
    check(
      Alcotest.bool,
      label ++ " (narrower <= wider)",
      true,
      Typ.is_more_precise(ctx, narrower, wider),
    );
    check(
      Alcotest.bool,
      label ++ " (not wider <= narrower)",
      false,
      Typ.is_more_precise(ctx, wider, narrower),
    );
  };
  (
    "Typ.is_more_precise",
    F.Typ.[
      test_case(
        "a type is more precise than itself",
        `Quick,
        () => {
          let ctx = Builtins.ctx_init(None);
          check(
            Alcotest.bool,
            "int",
            true,
            Typ.is_more_precise(ctx, int(), int()),
          );
          let labeled = () => prod_entries([labeled("a", int())]);
          check(
            Alcotest.bool,
            "labeled tuple",
            true,
            Typ.is_more_precise(ctx, labeled(), labeled()),
          );
        },
      ),
      test_case(
        "an alias is as precise as what it expands to",
        `Quick,
        () => {
          let ctx =
            Ctx.extend_alias(
              Builtins.ctx_init(None),
              TyVar.of_written("T"),
              Id.mk(),
              int(),
            );
          check_equiv(ctx, "alias vs its expansion", var("T"), int());
        },
      ),
      test_case(
        "an alias of a parenthesized type is as precise as the type",
        `Quick,
        () => {
          let ctx =
            Ctx.extend_alias(
              Builtins.ctx_init(None),
              TyVar.of_written("T"),
              Id.mk(),
              parens(int()),
            );
          check_equiv(ctx, "alias of (Int) vs Int", var("T"), int());
        },
      ),
      test_case(
        "a projection is as precise as the field it projects",
        `Quick,
        () => {
          let ctx = Builtins.ctx_init(None);
          let projection =
            prod_projection(
              prod_entries([labeled("a", int())]),
              F.Label.label("a"),
            );
          check_equiv(ctx, "(a=Int)..a vs Int", projection, int());
        },
      ),
      test_case(
        "a narrower type is more precise",
        `Quick,
        () => {
          let ctx = Builtins.ctx_init(None);
          check_strict(ctx, "Int vs ?", int(), unknown(Internal));
        },
      ),
      test_case(
        "a module type alias is as precise as its definition",
        `Quick,
        () => {
          let member = (x, ty) => Sig.type_item(~id=Id.mk(), x, ty);
          let ctx = Builtins.ctx_init(None);
          let (ctx, m_root) =
            Typ.bind_var(
              ctx,
              ~name="M",
              ~id=Id.mk(),
              ~typ=
                cs([
                  member("T", int()),
                  member("P", parens(int())),
                  member("U", unknown(Internal)),
                  member(
                    "V",
                    Typ.fresh(
                      Rec(
                        TPat.fresh(Var(TyVar.of_written("x"))),
                        unknown(Internal),
                      ),
                    ),
                  ),
                ]),
              (),
            );
          let m_proj = x => Typ.project(Typ.temp(Var(m_root)), [x]);
          check_equiv(ctx, "M.T vs Int", m_proj("T"), int());
          check_equiv(ctx, "M.P vs Int", m_proj("P"), int());
          check_equiv(ctx, "M.U vs ?", m_proj("U"), unknown(Internal));
          check_equiv(ctx, "M.V vs ?", m_proj("V"), unknown(Internal));
          check_strict(ctx, "M.T vs ?", m_proj("T"), unknown(Internal));
        },
      ),
      test_case(
        "signatures, signature aliases, and parameterized builtins follow precision",
        `Quick,
        () => {
          let ctx = Builtins.ctx_init(None);
          let sig_x_int = cs([sv("x", int())]);
          let sig_x_unk = cs([sv("x", unknown(Internal))]);
          let sig_xy = cs([sv("x", int()), sv("y", bool())]);
          let sig_yx = cs([sv("y", bool()), sv("x", int())]);
          let sig_x_hole = cs([sv("x", int()), Sig.fresh(EmptyHole)]);
          let ctx_s =
            Ctx.extend_alias(ctx, TyVar.of_written("S"), Id.mk(), sig_x_int);
          check_equiv(ctx_s, "S vs { let x : Int }", var("S"), sig_x_int);
          check_strict(
            ctx,
            "{ let x : Int } vs { let x : ? }",
            sig_x_int,
            sig_x_unk,
          );
          check_strict(
            ctx,
            "{ let x : Int; let y : Bool } vs { let x : Int; ? }",
            sig_xy,
            sig_x_hole,
          );
          check_equiv(ctx, "reordered signature members", sig_xy, sig_yx);
          let sibling_named =
            close(ctx, sg([st("T", int()), sv("x", var("T"))]));
          let sibling_spelled = cs([st("T", int()), sv("x", int())]);
          check_equiv(
            ctx,
            "signature sibling type alias vs spelled",
            sibling_named,
            sibling_spelled,
          );
          let opt_int =
            Typ.resolve_vars(ctx, typ_param_ap(var("Option"), int()));
          let opt_unk =
            Typ.resolve_vars(
              ctx,
              typ_param_ap(var("Option"), unknown(Internal)),
            );
          let opt_sum =
            Typ.fresh(
              Sum([
                ConstructorMap.Variant(
                  "None",
                  ConstructorMap.empty_variant_ann,
                  None,
                ),
                ConstructorMap.Variant(
                  "Some",
                  ConstructorMap.empty_variant_ann,
                  Some(int()),
                ),
              ]),
            );
          check_equiv(
            ctx,
            "Option(Int) vs + None + Some(Int)",
            opt_int,
            opt_sum,
          );
          check_strict(ctx, "Option(Int) vs Option(?)", opt_int, opt_unk);
        },
      ),
      /* What the entry `a` of an unknown type is cannot be known: an error where
         it is written, and from there on a `?` as any other error is. So two of
         them are one type, and none is of a precision of its own. */
      test_case(
        "an entry of an unknown type is an error, and `?`",
        `Quick,
        () => {
          let ctx = Builtins.ctx_init(None);
          let (ctx, a_var, _) =
            Typ.bind_tvar(
              ctx,
              ~name=TyVar.of_written("A"),
              F.TPat.var("A"),
              Abstract,
            );
          let proj = l =>
            prod_projection(Typ.temp(Var(a_var)), F.Label.label(l));
          let pa = proj("a");
          let pb = proj("b");
          check(
            Alcotest.bool,
            "A..a <= A..a",
            true,
            Typ.is_more_precise(ctx, pa, pa),
          );
          check_equiv(ctx, "A..a vs ?", pa, unknown(Internal));
          check_equiv(ctx, "A..a vs A..b", pa, pb);
          check_strict(ctx, "Int vs A..a", int(), pa);
          let abs_a = body => typ_abs(F.TPat.var("a"), body);
          let abs_ax =
            Typ.resolve_vars(
              ctx,
              abs_a(prod_projection(var("a"), F.Label.label("x"))),
            );
          let abs_ay =
            Typ.resolve_vars(
              ctx,
              abs_a(prod_projection(var("a"), F.Label.label("y"))),
            );
          let abs_int = Typ.resolve_vars(ctx, abs_a(int()));
          check(
            Alcotest.bool,
            "abs a -> a..x <= abs a -> a..x",
            true,
            Typ.is_more_precise(ctx, abs_ax, abs_ax),
          );
          check_equiv(ctx, "abs a -> a..x vs abs a -> a..y", abs_ax, abs_ay);
          check_strict(ctx, "abs a -> Int vs abs a -> a..x", abs_int, abs_ax);
          let ctx_alias =
            Ctx.extend_alias(ctx, TyVar.of_written("PA"), Id.mk(), pa);
          check_equiv(ctx_alias, "PA (= A..a) vs A..a", var("PA"), pa);
          let rec_pa =
            Typ.fresh(
              Rec(TPat.fresh(Var(TyVar.of_written("unused"))), pa),
            );
          check_equiv(ctx, "rec unused -> A..a vs A..a", rec_pa, pa);
          let ctx_rec_alias =
            Ctx.extend_alias(ctx, TyVar.of_written("RPA"), Id.mk(), rec_pa);
          check_equiv(
            ctx_rec_alias,
            "RPA (= rec unused -> A..a) vs A..a",
            var("RPA"),
            pa,
          );
          let marked = program => {
            let info = Test_Statics_Prelude.(statics(parse_exp(program)));
            List.length(Haz3lcore.ErrorPrint.all(info));
          };
          List.iter(
            [
              "typfun A -> fun (x : A..a) -> (x : A..b)",
              "type F(t) = t..a in type G(t) = t..b in fun (x : F((a=Int, b=Bool))) -> (x : G((a=Int, b=Bool)))",
              "type S = {type A; let x : A..a} in fun (m : S) -> (m.x : m.A..b)",
            ],
            ~f=program =>
            check(Alcotest.int, "errors in " ++ program, 2, marked(program))
          );
        },
      ),
    ]
    @ UnusedRecBinder.tests,
  );
};

/* Full-syntax property laws for Typ.is_more_precise (#2914).
   Each property is defined as a short named predicate; the law composes them
   over types drawn from the full type syntax and resolved/closed as statics
   does. */
module PrecisionLaw = {
  let unknown = () => Typ.fresh(Unknown(Internal));
  let equiv = (ctx, a, b) =>
    Typ.is_more_precise(ctx, a, b) && Typ.is_more_precise(ctx, b, a);

  /* Every type is as precise as itself. */
  let reflexive = (ctx, ty) => Typ.is_more_precise(ctx, ty, ty);

  /* Every type is at least as precise as `?`. */
  let unknown_is_least_precise = (ctx, ty) =>
    Typ.is_more_precise(ctx, ty, unknown());

  /* Naming a type with a type alias produces a type equally precise to it. */
  let alias_is_as_precise_as_definition = (ctx, ty) => {
    let name = TyVar.at("AliasName", Binder(Id.mk()));
    let ctx' =
      Typ.bind_named(
        ctx,
        ~name,
        IdTagged.fast_copy(Id.mk(), F.TPat.var("AliasName")),
        Singleton(ty),
      );
    equiv(ctx', Typ.temp(Var(name)), ty);
  };

  /* Parenthesizing a type preserves its precision in both directions. */
  let parens_preserve_precision = (ctx, ty) =>
    equiv(ctx, F.Typ.parens(ty), ty);

  /* A `rec` whose binder does not occur in its body preserves precision. */
  let unused_rec_preserves_precision = (ctx, ty) => {
    let unused_named =
      Typ.fresh(Rec(F.TPat.var("__unused_rec_binder"), ty));
    let unused_hole = Typ.fresh(Rec(TPat.fresh(EmptyHole), ty));
    equiv(ctx, unused_named, ty) && equiv(ctx, unused_hole, ty);
  };

  /* Projecting a labeled field `(a=ty)..a` is as precise as `ty`. */
  let projection_is_as_precise_as_field = (ctx, ty) => {
    let proj =
      F.Typ.prod_projection(
        F.Typ.prod_entries([F.Typ.labeled("a", ty)]),
        F.Label.label("a"),
      );
    equiv(ctx, proj, ty);
  };

  /* Exposing a type as a manifest member of a module makes `M.T` as precise as it. */
  let module_alias_is_as_precise_as_definition = (ctx, ty) => {
    let (ctx', m_root) =
      Typ.bind_var(
        ctx,
        ~name="M",
        ~id=Id.mk(),
        ~typ=cs([Sig.type_item(~id=Id.mk(), "T", ty)]),
        (),
      );
    let m_t = Typ.project(Typ.temp(Var(m_root)), ["T"]);
    equiv(ctx', m_t, ty);
  };

  /* A label that is written twice is an error, and its entries count as unlabeled.
     Typ.fast_equal does not know that, so for it `(x=(?), x=?)` is `(x=?, x=?)`, as
     it is with two labels, and for the comparison it is not. */
  let repeats_a_label =
    Typ.somewhere(t =>
      switch (Typ.written_term(t)) {
      | Prod(entries) =>
        List.exists(entries, ~f=TupleEntry.has_repeated_label(entries))
      /* No other form has entries. */
      | _ => false
      }
    );

  /* On repeated labels ask the equality judgment directly, bypassing
     the syntactic shortcut that the regression above exercises. */
  let same_type = (ctx, a, b) =>
    if (repeats_a_label(a) || repeats_a_label(b)) {
      switch (Compare.types(Equal, ctx, a, b)) {
      | Yes(_) => true
      | No => false
      | Stopped => QCheck.Test.fail_report("[same_type] comparison stopped")
      };
    } else {
      Typ.equal_up_to_aliases(ctx, a, b);
    };

  /* Two types are mutually as precise as each other iff they are equal up to
     aliases. */
  let antisymmetry_agrees_with_equality = (ctx, ty1, ty2) =>
    Bool.equal(equiv(ctx, ty1, ty2), same_type(ctx, ty1, ty2));

  /* A meet retains everything known on either side, even if neither
     operand is as precise as the other. */
  let meet_refines_both = (ctx, a, b, met) =>
    Typ.is_more_precise(ctx, met, a) && Typ.is_more_precise(ctx, met, b);

  /* A type is as precise as another just if it is their meet. */
  let precision_agrees_with_meet = (ctx, ty1, ty2) => {
    let is_meet = same_type(ctx);
    let met = Typ.meet(ctx, ty1, ty2);
    Option.iter(met, ~f=m =>
      if (!meet_refines_both(ctx, ty1, ty2, m)) {
        QCheck.Test.fail_reportf(
          "[meet_refines_both] meet of %s and %s was %s",
          Typ.pretty_print(ty1),
          Typ.pretty_print(ty2),
          Typ.pretty_print(m),
        );
      }
    );
    Bool.equal(
      Typ.is_more_precise(ctx, ty1, ty2),
      Option.exists(met, ~f=is_meet(ty1)),
    )
    && Bool.equal(
         Typ.is_more_precise(ctx, ty2, ty1),
         Option.exists(met, ~f=is_meet(ty2)),
       );
  };

  let base_ctx = {
    let ctx = Builtins.ctx_init(None);
    let ctx =
      Ctx.extend_alias(ctx, TyVar.of_written("T"), Id.mk(), F.Typ.int());
    let (ctx, _, _) =
      Typ.bind_tvar(
        ctx,
        ~name=TyVar.of_written("A"),
        F.TPat.var("A"),
        Abstract,
      );
    let (ctx, _, _) =
      Typ.bind_tvar(
        ctx,
        ~name=TyVar.of_written("a"),
        F.TPat.var("a"),
        Abstract,
      );
    let (ctx, _) =
      Typ.bind_var(
        ctx,
        ~name="M",
        ~id=Id.mk(),
        ~typ=
          cs([
            Sig.type_item(~id=Id.mk(), "T", F.Typ.int()),
            sv("x", F.Typ.int()),
          ]),
        (),
      );
    ctx;
  };

  let prepare = ty =>
    TypeDecl.read(~any_kind=true, base_ctx, Typ.resolve_vars(base_ctx, ty));

  /* Well-kinded projections blocked on an abstract type variable or type
     function parameter (as arise inside type-function definitions and under
     binders). Prepared directly with `resolve_vars` because `Kinding` erases
     top-level projections on outer abstract variables. */
  let gen_blocked_proj =
    QCheck.Gen.(
      let var_proj =
        map2(
          (v, l) =>
            Typ.resolve_vars(
              base_ctx,
              F.Typ.prod_projection(F.Typ.var(v), F.Label.label(l)),
            ),
          oneof_list(["A", "a"]),
          oneof_list(["a", "b", "x", "y"]),
        );
      let abs_proj =
        map(
          l =>
            Typ.resolve_vars(
              base_ctx,
              F.Typ.typ_abs(
                F.TPat.var("p"),
                F.Typ.prod_projection(F.Typ.var("p"), F.Label.label(l)),
              ),
            ),
          oneof_list(["x", "y"]),
        );
      let pair_proj =
        map2(
          (p, rhs) => F.Typ.prod([p, rhs]),
          var_proj,
          oneof_list([F.Typ.int(), F.Typ.unknown(Internal)]),
        );
      oneof_weighted([(5, var_proj), (3, abs_proj), (2, pair_proj)])
    );

  let arb_prepared_typ =
    QCheck.make(
      ~print=QCheck_Util.show_core_typ,
      QCheck.Gen.(
        oneof_weighted([
          (5, map(prepare, QCheck_Util.arb_typ_full().gen)),
          (
            3,
            map(prepare, QCheck_Util.arb_typ(~minimal_idents=true, 8).gen),
          ),
          (
            1,
            map(
              steps => prepare(QCheck_Util.shared_typ(steps)),
              QCheck_Util.arb_shared_typ(~steps=10).gen,
            ),
          ),
          (1, gen_blocked_proj),
        ])
      ),
    );

  let has_form = (pred, ty) =>
    Typ.somewhere(t => pred(Typ.written_term(t)), ty);

  let aim_sig = QuickAndSlow.aim(~minimum=10, "contains a signature");
  let aim_rec = QuickAndSlow.aim(~minimum=10, "contains a rec type");
  let aim_proj_or_path =
    QuickAndSlow.aim(~minimum=10, "contains a path or projection");
  let aim_poly_or_abs =
    QuickAndSlow.aim(~minimum=10, "contains poly, typ_abs, or application");
  let aim_unknown = QuickAndSlow.aim(~minimum=10, "contains unknown");

  let check_prop = (name, ok, ty) =>
    if (!ok) {
      QCheck.Test.fail_reportf(
        "Property `%s` failed on:\n%s\n(raw: %s)",
        name,
        Typ.pretty_print(ty),
        Typ.show(ty),
      );
    };

  let single_type_law =
    QuickAndSlow.law(
      ~quick=40,
      ~count=500,
      ~aims=[
        aim_sig,
        aim_rec,
        aim_proj_or_path,
        aim_poly_or_abs,
        aim_unknown,
      ],
      "a type's name, parens, unused rec, and projection are as precise as it",
      arb_prepared_typ,
      ty => {
        if (has_form(
              fun
              | Sig(_) => true
              /* Only signatures count toward aim_sig. */
              | _ => false,
              ty,
            )) {
          QuickAndSlow.reach(aim_sig);
        };
        if (has_form(
              fun
              | Rec(_) => true
              /* Only recursive types count toward aim_rec. */
              | _ => false,
              ty,
            )) {
          QuickAndSlow.reach(aim_rec);
        };
        if (has_form(
              fun
              | Path(_)
              | ProdProjection(_)
              | ProdExtension(_) => true
              /* Other type forms do not count toward aim_proj_or_path. */
              | _ => false,
              ty,
            )) {
          QuickAndSlow.reach(aim_proj_or_path);
        };
        if (has_form(
              fun
              | Poly(_)
              | TypAbs(_)
              | TypParamAp(_) => true
              /* Other type forms do not count toward aim_poly_or_abs. */
              | _ => false,
              ty,
            )) {
          QuickAndSlow.reach(aim_poly_or_abs);
        };
        if (has_form(
              fun
              | Unknown(_) => true
              /* Only unknowns count toward aim_unknown. */
              | _ => false,
              ty,
            )) {
          QuickAndSlow.reach(aim_unknown);
        };
        check_prop("reflexive", reflexive(base_ctx, ty), ty);
        check_prop(
          "unknown_is_least_precise",
          unknown_is_least_precise(base_ctx, ty),
          ty,
        );
        check_prop(
          "alias_is_as_precise_as_definition",
          alias_is_as_precise_as_definition(base_ctx, ty),
          ty,
        );
        check_prop(
          "parens_preserve_precision",
          parens_preserve_precision(base_ctx, ty),
          ty,
        );
        check_prop(
          "unused_rec_preserves_precision",
          unused_rec_preserves_precision(base_ctx, ty),
          ty,
        );
        check_prop(
          "projection_is_as_precise_as_field",
          projection_is_as_precise_as_field(base_ctx, ty),
          ty,
        );
        check_prop(
          "module_alias_is_as_precise_as_definition",
          module_alias_is_as_precise_as_definition(base_ctx, ty),
          ty,
        );
        true;
      },
    );

  let aim_met = QuickAndSlow.aim(~minimum=10, "pairs with a meet");
  let aim_blocked_pair =
    QuickAndSlow.aim(~minimum=10, "pairs with a blocked projection");
  let has_blocked_proj = ty =>
    has_form(
      fun
      | ProdProjection(ty, _) =>
        switch (Typ.written_term(ty)) {
        | Var(_) => true
        | _ => false
        }
      /* Only projections from a variable count as blocked here. */
      | _ => false,
      ty,
    );
  let pair_law =
    QuickAndSlow.law(
      ~quick=12,
      ~parts=3,
      ~count=500,
      ~aims=[aim_met, aim_blocked_pair],
      "precision antisymmetry agrees with equality and meet",
      QCheck.pair(arb_prepared_typ, arb_prepared_typ),
      ((ty1, ty2)) => {
        if (Option.is_some(Typ.meet(base_ctx, ty1, ty2))) {
          QuickAndSlow.reach(aim_met);
        };
        if (has_blocked_proj(ty1) || has_blocked_proj(ty2)) {
          QuickAndSlow.reach(aim_blocked_pair);
        };
        if (!antisymmetry_agrees_with_equality(base_ctx, ty1, ty2)) {
          QCheck.Test.fail_reportf(
            "Property `antisymmetry_agrees_with_equality` failed on:\n  ty1 = %s\n  ty2 = %s\n  p12=%b p21=%b eq=%b",
            Typ.pretty_print(ty1),
            Typ.pretty_print(ty2),
            Typ.is_more_precise(base_ctx, ty1, ty2),
            Typ.is_more_precise(base_ctx, ty2, ty1),
            same_type(base_ctx, ty1, ty2),
          );
        };
        /* Also ask about compatible types with information on opposite sides. */
        let left = F.Typ.prod([ty1, unknown()]);
        let right = F.Typ.prod([unknown(), ty2]);
        if (!precision_agrees_with_meet(base_ctx, ty1, ty2)
            || !precision_agrees_with_meet(base_ctx, left, right)) {
          QCheck.Test.fail_reportf(
            "Property `precision_agrees_with_meet` failed on:\n  ty1 = %s\n  ty2 = %s",
            Typ.pretty_print(ty1),
            Typ.pretty_print(ty2),
          );
        };
        true;
      },
    );

  /* Families, one of them recursive, and a module, a call of a module function
     and a signature with an abstract type. */
  let named_ctx =
    fst(
      Test_Statics_TypeLoops.annotation(
        {|typfun A -> typfun a -> type T = Int in
type F(a) = (a, [a]) in type L(a) = + N + C(a, L(a)) in
type S = {type U; type V = Bool; let x : U} in
module M : S = {type U = Int; type V = Bool; let x = 1} in
module G : S -> S = fun m -> m in let x : ? = ? in x|},
      ),
    );

  /* What a type can be a part of, at `Q`. In parentheses where it is an entry of a
     tuple: a bare `?` there does not say either that the entry has no label. */
  let forms =
    List.map(
      ~f=Test_Statics_Prelude.parse_typ,
      [
        "F(Q)",
        "L(Q)",
        "(M.U, (Q))",
        "(G(M).U, M.V, (Q))",
        "{type W; let y : W; let z : Q}",
        "{type W = Q; let y : W}",
        "(a=Q, b=Int)..a",
        "+ B(Q) + D",
        "rec R -> ((Q), R)",
        "poly b -> (b, (Q))",
        "A -> Q",
      ],
    );
  let fill = (ctx, form, ty) =>
    Typ.map_term(
      ~f_typ=
        (continue, t: Typ.t) =>
          switch (Typ.written_term(t)) {
          | Var(x) when String.equal(TyVar.written(x), "Q") => ty
          /* Every other part of the form stays. */
          | _ => continue(t)
          },
      form,
    )
    |> Typ.resolve_vars(ctx)
    |> TypeDecl.read(~any_kind=true, ctx);

  /* The part of [ty] with this number, from 0 and from the start again after the
     last, is `?`. The name of a constructor is no part: of two that are the same
     the first counts, so without it the type would say what the second does. */
  let forget_part = (number, ty) => {
    let parts = ref(0);
    let forget = nth => {
      parts := 0;
      Typ.map_term(
        ~f_typ=
          (continue, t) =>
            switch (Typ.written_term(t)) {
            /* Of the names in a type that was read only these have no place. */
            | Var(x) when Option.is_none(TyVar.site(x)) => t
            /* Any other form is a part. */
            | _ =>
              let here = parts^;
              incr(parts);
              Option.equal(Int.equal, nth, Some(here))
                ? unknown() : continue(t);
            },
        ty,
      );
    };
    ignore(forget(None));
    forget(Some(number mod parts^));
  };

  let ordered = (ctx, types) =>
    List.map(types, ~f=x => List.map(types, ~f=Typ.is_more_precise(ctx, x)));
  /* If the first is as precise as the second, and that as the third, the first is
     as precise as the third. [order]: for each type, whether it is as precise as
     each. */
  let transitive = order =>
    List.for_all(order, ~f=above =>
      List.for_all2_exn(above, order, ~f=(is_above, above_that) =>
        !is_above
        || List.for_all2_exn(above_that, above, ~f=(from_that, from_first) =>
             !from_that || from_first
           )
      )
    );

  let strict = QuickAndSlow.aim(~minimum=250, "with a part forgotten");
  let unordered =
    QuickAndSlow.aim(~minimum=25, "with two that meet and neither is first");
  let repeated = QuickAndSlow.aim("includes a repeated label");
  let order_law =
    QuickAndSlow.law(
      ~quick=5,
      ~parts=5,
      ~count=500,
      ~aims=[strict, unordered, repeated],
      "precision is an order, a name in any form has the place of its definition",
      QCheck.(
        pair(
          pair(arb_prepared_typ, arb_prepared_typ),
          pair(make(Gen.oneof_list(forms)), pair(nat_small, nat_small)),
        )
      ),
      (((ty, other), (form, (first, second)))) => {
        let name = TyVar.at("AliasName", Binder(Id.mk()));
        let ctx =
          Typ.bind_named(
            named_ctx,
            ~name,
            ~typ_kind=Kinding.kind_of_typ(named_ctx, ty),
            F.TPat.var("AliasName"),
            Singleton(ty),
          );
        let written = fill(ctx, form, ty);
        let named = fill(ctx, form, Typ.temp(Var(name)));
        let less = forget_part(first, written);
        let types = [
          written,
          named,
          less,
          forget_part(second, less),
          forget_part(second, named),
          fill(ctx, form, other),
        ];
        let order = ordered(ctx, types);
        let is = (x, y) => List.nth_exn(List.nth_exn(order, x), y);
        let alike = i =>
          Bool.equal(is(0, i), is(1, i))
          && Bool.equal(is(i, 0), is(i, 1));
        let all = List.mapi(types, ~f=(i, _) => i);
        let every_pair = property =>
          List.for_all(types, ~f=x =>
            List.for_all(types, ~f=property(ctx, x))
          );
        if (List.exists(types, ~f=repeats_a_label)) {
          QuickAndSlow.reach(repeated);
        };
        let laws = [
          ("reflexive", List.for_all(all, ~f=i => is(i, i))),
          ("transitive", transitive(order)),
          (
            "less precise with a part forgotten",
            is(0, 2) && is(2, 3) && is(1, 4),
          ),
          ("a name compares as its definition", List.for_all(all, ~f=alike)),
          ("antisymmetry", every_pair(antisymmetry_agrees_with_equality)),
          ("agrees with the meet", every_pair(precision_agrees_with_meet)),
        ];
        switch (List.filter(laws, ~f=((_, holds)) => !holds)) {
        | [] => ()
        | [_, ..._] as broken =>
          QCheck.Test.fail_reportf(
            "Not so: %s. For each type, whether it is as precise as each:\n%s",
            String.concat(~sep="; ", List.map(broken, ~f=fst)),
            String.concat(
              ~sep="\n",
              List.map2_exn(types, order, ~f=(ty, row) =>
                String.concat(~sep=" ", List.map(row, ~f=Bool.to_string))
                ++ "  "
                ++ Typ.pretty_print(ty)
              ),
            ),
          )
        };
        if (!is(2, 0)) {
          QuickAndSlow.reach(strict);
        };
        if (List.existsi(types, ~f=(i, x) =>
              List.existsi(types, ~f=(j, y) =>
                !is(i, j) && !is(j, i) && Typ.is_consistent(ctx, x, y)
              )
            )) {
          QuickAndSlow.reach(unordered);
        };
        true;
      },
    );

  /* A bare hole in an unlabeled entry can still acquire a label. */
  let repeated_label =
    test_case(
      "Precision with a repeated label",
      `Quick,
      () => {
        let pair = t =>
          F.Typ.(
            prod_entries([
              labeled("x", t),
              labeled("x", unknown(Internal)),
            ])
          );
        let a = pair(unknown());
        let b = pair(F.Typ.parens(unknown()));
        check(
          bool,
          "only the parenthesized hole rules out a label",
          false,
          Typ.is_more_precise(Ctx.empty, a, b),
        );
        check(
          bool,
          "antisymmetry",
          true,
          antisymmetry_agrees_with_equality(Ctx.empty, a, b),
        );
        check(
          bool,
          "meet",
          true,
          precision_agrees_with_meet(Ctx.empty, a, b),
        );
      },
    );

  let tests = (
    "Typ.is_more_precise laws",
    single_type_law @ pair_law @ order_law @ [repeated_label],
  );
};

/* A type that holds a node of each module sort: a hole holding
   `module M : { let x } = { let x = 1 } in true`. */
let temp_ids_tests = {
  let x = Pat.fresh(Var("x"));
  let ty: Typ.t =
    embed(
      ModuleExp(
        Asc(
          MPat.fresh(Var("M")),
          Typ.fresh(Sig(Open([Sig.fresh(SigLet(x))]))),
        )
        |> MPat.fresh,
        Module([Mod.fresh(ModLet(x, Exp.fresh(Atom(Int(Bigint.one)))))])
        |> Exp.fresh,
        Exp.fresh(Atom(Bool(true))),
      )
      |> Exp.fresh,
    );
  /* Whether each node's id is the temporary one. */
  let temporary = (ty: Typ.t): list(bool) => {
    let found = ref([]);
    let see = ({ ids, _ }: IdTagged.IdTag.t) =>
      found := List.map(ids, ~f=Id.equal(Id.invalid)) @ found^;
    ignore(Grammar.map_typ_annotation(see, ty));
    List.dedup_and_sort(found^, ~compare=Bool.compare);
  };
  (
    "Typ.all_ids_temp",
    [
      test_case(
        "A module name is still a module name after its id changes",
        `Quick,
        () => {
          let p = MPat.to_pat(MPat.fresh(Var("m")));
          let ty = Typ.fresh(Unknown(Hole(MultiHole([Pat(p)]))));
          let marked = (t: Typ.t) =>
            switch (Typ.written_term(t)) {
            | Unknown(Hole(MultiHole([Pat(p)]))) => MPat.names_module(p)
            /* Fixture wraps one pattern in a type hole; renaming preserves that shape. */
            | _ => fail("lost pattern")
            };
          let temp = Typ.all_ids_temp(ty);
          check(bool, "copy", true, marked(Exp.replace_all_ids_typ(ty)));
          check(bool, "temporary", true, marked(temp));
          check(bool, "restored", true, marked(Typ.replace_temp(temp)));
          switch (
            Typ.written_term(
              fst(Typ.uniquify_ids(Typ.fresh(Arrow(ty, ty)))),
            )
          ) {
          | Arrow(a, b) =>
            check(bool, "both occurrences", true, marked(a) && marked(b))
          /* Input is an Arrow directly; uniquify_ids must preserve the outer constructor. */
          | _ => fail("lost arrow")
          };
        },
      ),
      test_case(
        "A label or signature hole keeps its filling site when its id changes",
        `Quick,
        () => {
          let item = Sig.fresh(EmptyHole);
          let sig_ = Typ.fresh(Sig(Open([item])));
          let hole_label = IdTagged.FreshGrammar.Label.invalid("!");
          let prod =
            IdTagged.FreshGrammar.Typ.(
              prod_entries([labeled'(hole_label, int())])
            );
          List.iter(
            [(sig_, Sig.rep_id(item)), (prod, Label.rep_id(hole_label))],
            ~f=((original, written)) => {
              let check_site = (name, ~temp=false, ty: Typ.t) => {
                let inspect = hole => {
                  check(
                    bool,
                    name ++ " has temporary id",
                    temp,
                    IdTagged.is_temp(hole),
                  );
                  check(
                    bool,
                    name ++ " site",
                    true,
                    Option.equal(
                      Id.equal,
                      Some(written),
                      IdTagged.place(hole),
                    ),
                  );
                  check(
                    bool,
                    name ++ " occurrence",
                    false,
                    List.mem(
                      IdTagged.own_ids(IdTagged.ids(hole)),
                      written,
                      ~equal=Id.equal,
                    ),
                  );
                  IdTagged.rep_id(hole);
                };
                switch (Typ.written_term(ty)) {
                | Sig(Open([hole])) => inspect(hole)
                | Prod([Labeled(_, hole, _)]) => inspect(hole)
                | _ => fail("lost signature or label hole")
                };
              };
              let temp = Typ.all_ids_temp(original);
              ignore(check_site("temporary", ~temp=true, temp): Id.t);
              let restored = Typ.replace_temp(temp);
              let first = check_site("restored", restored);
              let pair = Typ.fresh(Arrow(restored, restored));
              switch (Typ.written_term(fst(Typ.uniquify_ids(pair)))) {
              | Arrow(left, right) =>
                let a = check_site("left", left);
                let b = check_site("right", right);
                check(bool, "distinct", false, Id.equal(a, b));
                check(
                  bool,
                  "kept one",
                  true,
                  Id.equal(first, a) || Id.equal(first, b),
                );
              /* pair is an Arrow directly; uniquify_ids must preserve the outer constructor. */
              | _ => fail("lost arrow")
              };
            },
          );
        },
      ),
      test_case(
        "reaches modules, signatures and module patterns, as replace_temp does",
        `Quick,
        () => {
          check(list(bool), "none at first", [false], temporary(ty));
          let temp = Typ.all_ids_temp(ty);
          check(list(bool), "then all", [true], temporary(temp));
          check(
            list(bool),
            "and none again",
            [false],
            temporary(Typ.replace_temp(temp)),
          );
        },
      ),
    ],
  );
};

let tests = [
  temp_ids_tests,
  explicit_unlabel_tests,
  id_refresh_tests,
  binder_property_tests,
  own_binder_tests,
  member_site_tests,
  meet_tests,
  type_function_tests,
  normalize_tests,
  forgotten_tests,
  fun_in_tests,
  normalize_binder_tests,
  closed_entry_tests,
  up_to_aliases_tests,
  meet_rec_binder_tests,
  meet_rec_tests,
  meet_out_of_phase_tests,
  is_more_precise_tests,
  PrecisionLaw.tests,
  fast_equal_tests,
  diff_tests,
  sig_tests,
  subst_tests,
  alias_cycle_tests,
  bind_tvar_tests,
  written_apart_tests,
  show_vars_in_tests,
  recursive_def_tests,
  unroll_tests,
  is_syn_switch_tests,
];
