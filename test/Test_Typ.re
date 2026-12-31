open Alcotest;
open Language;

let typ = testable(Fmt.using(Typ.show, Fmt.string), Typ.fast_equal);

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
        let t =
          Typ.meet(
            Builtins.ctx_init(Some(Int)),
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
          );
        check(
          option(testable(Fmt.using(Typ.show, Fmt.string), Typ.fast_equal)),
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
          option(typ),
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
          option(typ),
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
/* `type A = B in type B = A`: bound raw, B captures A's forward reference
   and the aliases cycle; bound with Typ.extend_alias, A's B stays the
   unbound name it was where A was defined. */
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
  /* fast_equal ignores unknowns' provenance, which is what is under test */
  let invalid =
    testable(Fmt.using(Typ.show, Fmt.string), (expected, actual) =>
      switch (Typ.term_of(expected), Typ.term_of(actual)) {
      | (Unknown(Hole(Invalid(n))), Unknown(Hole(Invalid(m)))) =>
        String.equal(n, m)
      | _ => false
      }
    );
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
          check_stuck(
            "weak_head_normalize",
            Typ.weak_head_normalize(ctx, var_a),
          );
        },
      ),
      test_case(
        "Typ.extend_alias keeps an earlier alias's forward reference unbound",
        `Quick,
        () => {
          let ctx =
            Typ.extend_alias(
              Ctx.empty,
              TyVar.of_written("A"),
              Id.mk(),
              Var(TyVar.of_written("B")) |> Typ.temp,
            )
            |> Typ.extend_alias(
                 _,
                 TyVar.of_written("B"),
                 Id.mk(),
                 Var(TyVar.of_written("A")) |> Typ.temp,
               );
          check(
            invalid,
            "A means an invalid type",
            Unknown(Hole(Invalid("B"))) |> Typ.temp,
            Typ.normalize(ctx, Var(TyVar.of_written("A")) |> Typ.temp),
          );
        },
      ),
    ],
  );
};

/* Typ.normalize of a type whose binder is named as something in ctx. */
let normalize_binder_tests = {
  module F = IdTagged.FreshGrammar;
  let alias = (ctx, name, id, ty) =>
    Ctx.extend_alias(ctx, TyVar.of_written(name), id, ty);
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
              Typ.normalize(ctx, over(wrap, F.Typ.var("is_b"))),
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
            Typ.normalize(
              alias(Ctx.empty, "L", TPat.rep_id(tpat), list),
              F.Typ.var("L"),
            ),
          );
        },
      ),
    ],
  );
};

/* Typ.has_fun_up_to_aliases and Typ.equal_up_to_aliases, which expand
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
    switch (ty.term) {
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
      check(bool, name, expected, Typ.has_fun_up_to_aliases(ctx, ty))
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
        "Typ.subst renames a clashing binder apart from the substituted name",
        `Quick,
        () =>
        check(
          typ,
          "poly U -> U",
          poly(written("U"), u => u),
          Typ.subst(
            var(t),
            Var(renamed("T", 1)) |> TPat.temp,
            poly(t, t => t),
          ),
        )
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
              Typ.term_of(
                Typ.forget_tokens(arrow(token, Typ.temp(List(token)))),
              )
            ) {
            | Arrow(
                { term: Unknown(Internal), _ },
                { term: List({ term: Unknown(Internal), _ }), _ },
              ) =>
              true
            | _ => false
            },
          );
        },
      ),
      test_case(
        "Typ.resolve_vars names the latest binding and renames a shadowing binder",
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
          let hole = x =>
            Typ.fresh(
              Unknown(Hole(MultiHole([Exp(E.asc(E.int(1), var(x)))]))),
            );
          let same_exp = (t1: Typ.t, t2: Typ.t) =>
            switch (t1.term, t2.term) {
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
          let with_variable =
            Ctx.extend(
              ctx1,
              VarEntry({
                name: "x",
                id: Id.mk(),
                typ: var(t1),
                custom_statics: None,
              }),
            );
          List.iter([written, resolved], ~f=ty =>
            check(
              bool,
              "again, below a variable: the same object",
              true,
              same_exp(resolved, Typ.resolve_vars(with_variable, ty)),
            )
          );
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
                    switch (ty.term) {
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
              Sig([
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
          | Label(_)
          | Deferral
          | Var(_)
          | Rec(_)
          | Parens(_)
          | Projector(_)
          | List(_)
          | ProdProjection(_)
          | ProdExtension(_)
          | Arrow(_)
          | Sum(_)
          | Prod(_)
          | TypAbs(_)
          | TypParamAp(_)
          | TypTuple(_)
          | Sig(_) => fail("expected a poly type")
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
    | Deferral
    | Label(_)
    | Parens(_)
    | Projector(_)
    | List(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sum(_)
    | Prod(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Sig(_) => fail("not generated: " ++ Typ.show(ty))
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
    let ctx =
      List.fold_left(["x", "b"], ~init=ctx, ~f=(ctx, name) =>
        Ctx.extend_alias(
          ctx,
          TyVar.of_written(name),
          Id.invalid,
          F.Typ.int(),
        )
      )
      |> Ctx.extend_alias(
           _,
           TyVar.of_written("is_b"),
           Id.invalid,
           F.Typ.var("b"),
         );
    let consistent = (name, ty1, ty2, expected) =>
      test_case(name, `Quick, () =>
        List.iter([(ty1, ty2), (ty2, ty1)], ~f=((ty1, ty2)) =>
          check(
            bool,
            name,
            expected,
            Option.is_some(Typ.meet(ctx, ty1, ty2)),
          )
        )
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
            | Recursive(ty) => Typ.non_contractive(Ctx.empty, ty)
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
      check(
        option(typ),
        name,
        expected,
        Typ.unfold_recursive(Ctx.empty, ty),
      )
    );
  (
    "Typ.unfold_recursive",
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
      {
        let inner =
          F.Typ.rec_(y, F.Typ.prod([F.Typ.var("x"), F.Typ.var("y")]));
        let outer = F.Typ.rec_(x, inner);
        case(
          "nested binders unroll to the first non-Rec head",
          Some(
            F.Typ.prod([
              outer,
              F.Typ.rec_(y, F.Typ.prod([outer, F.Typ.var("y")])),
            ]),
          ),
          outer,
        );
      },
      {
        let ty =
          F.Typ.rec_(
            x,
            F.Typ.rec_(
              F.TPat.empty_hole(),
              F.Typ.prod([F.Typ.int(), F.Typ.var("x")]),
            ),
          );
        case(
          "a binder with a hole unrolls to its body",
          Some(F.Typ.prod([F.Typ.int(), ty])),
          ty,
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

let normalize_tests = (
  "Typ.normalize",
  IdTagged.FreshGrammar.Typ.[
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
      test_case(
        "an application that is kept reduces within its callee and arguments",
        `Quick,
        () =>
        check(
          typ,
          "only the outermost is left",
          parse("[(abs a, b -> a)(Int, Bool)]"),
          Typ.normalize(
            ~apply=false,
            ctx,
            parse(
              "[(abs a, b -> (abs c -> c)(a))((abs c -> c)(Int), (abs c, d -> d)(Int, Bool))]",
            ),
          ),
        )
      ),
      test_case("a single tuple argument is not two arguments", `Quick, () =>
        check(
          bool,
          "stuck",
          true,
          switch (
            Typ.weak_head_normalize(
              ctx,
              parse("(abs a, b -> (a, b))((Int, Bool))"),
            ).
              term
          ) {
          | TypParamAp(_) => true
          /* Stuck means still an application, so any other form means it
             reduced. */
          | _ => false
          },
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
            "(abs a -> a).l",
            "F(Int)",
            "F(Int)(Bool)",
            "F(Int, Bool)",
            "F((Int, Bool))",
            "M.T(Int)",
            "M.N.T",
            "F(Int).l",
            "(l=Int, m=Bool).l",
            "((?), ?, _=?, l=?)",
            "{ module M }",
            "{ type T = Int; module M : { let x : T } }",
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
                typ_kind: TypKind.Type,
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
              "F(Int, Bool)",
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
          switch (Typ.normalize(ctx, parse("Option(Int)")).term) {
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
            | Some(Some({ term: Prod([_, Unlabeled(tail)]), _ })) =>
              Typ.fast_equal(tail, nu_at("(Int, Bool)"))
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
              let unfolded = Option.value_exn(Typ.unfold_once(ctx, family));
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
      test_case("a non-contractive family does not unfold", `Quick, () =>
        check(
          bool,
          "no unfolding",
          true,
          Option.is_none(
            Typ.unfold_once(
              ctx,
              Typ.fresh(
                TypParamAp(
                  Typ.fresh(
                    Rec(
                      TPat.fresh(Var(TyVar.of_written("L"))),
                      Typ.fresh(
                        TypAbs(
                          TPat.fresh(Var(TyVar.of_written("a"))),
                          parse("L((a, a))"),
                        ),
                      ),
                    ),
                  ),
                  parse("Int"),
                ),
              ),
            ),
          ),
        )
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

let id_refresh_tests = {
  module F = IdTagged.FreshGrammar;
  let id_list = list(testable_id);
  let invalid_ids = ty =>
    List.filter(ids_of_typ(ty), ~f=Id.equal(Id.invalid));
  let repeated_ids = ty => {
    let ids = ids_of_typ(ty);
    List.filter(ids, ~f=id => List.count(ids, ~f=Id.equal(id)) > 1);
  };
  /* (a=Int, b=Int).a, its labels and their `=` tiles having ids */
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
      /* (a=Int) -> (a=Int), one singleton product twice, its = holding the
         product's ids as a printed singleton's does */
      test_case(
        "uniquify_ids keeps a singleton product's = on its product's ids",
        `Quick,
        () => {
          let tag = IdTagged.IdTag.fresh();
          let single = () =>
            F.Typ.prod_entries(
              ~ann=tag,
              [F.Typ.labeled(~ann=tag, "a", F.Typ.int())],
            );
          let (ty, _) = Typ.uniquify_ids(F.Typ.arrow(single(), single()));
          let eq_owned =
            switch (ty.term) {
            | Arrow(t1, t2) =>
              List.map([t1, t2], ~f=(t: Typ.t) =>
                switch (t.term) {
                | Prod(entries) =>
                  List.equal(
                    Id.equal,
                    TupleEntry.eq_ids(entries),
                    IdTagged.ids(t),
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
            switch (ty.term) {
            | Arrow(t1, t2) =>
              List.exists(IdTagged.ids(t1), ~f=id =>
                List.mem(IdTagged.ids(t2), id, ~equal=Id.equal)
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
        "a parenthesized type is as precise as its body",
        `Quick,
        () => {
          let ctx = Builtins.ctx_init(None);
          check_equiv(ctx, "(Int) vs Int", parens(int()), int());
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
      /* On dev, too. See PrecisionLaw.repeats_a_label. */
      test_case(
        "a label written twice: two that count as equal differ in precision",
        `Quick,
        () => {
          let pair = (l, ty) =>
            prod_entries([
              labeled(l, ty),
              labeled("x", unknown(Internal)),
            ]);
          let answers = l => {
            let bare = pair(l, unknown(Internal));
            let closed = pair(l, parens(unknown(Internal)));
            (
              Typ.equal_up_to_aliases(Ctx.empty, bare, closed),
              Typ.is_more_precise(Ctx.empty, bare, closed),
            );
          };
          check(
            Alcotest.(pair(bool, bool)),
            "(y=?, x=?) and (y=(?), x=?)",
            (true, true),
            answers("y"),
          );
          check(
            Alcotest.(pair(bool, bool)),
            "(x=?, x=?) and (x=(?), x=?): to be alike",
            (true, false),
            answers("x"),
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

  /* Two types are mutually as precise as each other iff they are equal up to
     aliases. */
  let antisymmetry_agrees_with_equality = (ctx, ty1, ty2) =>
    Bool.equal(
      equiv(ctx, ty1, ty2),
      Typ.equal_up_to_aliases(ctx, ty1, ty2),
    );

  /* A label that is written twice is an error, and its entries count as unlabeled.
     Typ.fast_equal does not know that, so for it `(x=(?), x=?)` is `(x=?, x=?)`, as
     it is with two labels, and for the comparison it is not. The row "a label
     written twice" fails once they agree. */
  let repeats_a_label =
    Typ.somewhere(t =>
      switch (t.term) {
      | Prod(entries) =>
        List.exists(entries, ~f=TupleEntry.has_repeated_label(entries))
      /* No other form has entries. */
      | _ => false
      }
    );

  /* A type is as precise as another just if it is their meet. */
  let precision_agrees_with_meet = (ctx, ty1, ty2) => {
    let is_meet = (ty, met) => Typ.equal_up_to_aliases(ctx, ty, met);
    let met = Typ.meet(ctx, ty1, ty2);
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
    Typ.somewhere(t => pred(Typ.term_of(t)), ty);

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
      | ProdProjection({ term: Var(_), _ }, _) => true
      /* Only projections from a variable count as blocked here. */
      | _ => false,
      ty,
    );
  let pair_law =
    QuickAndSlow.law(
      ~quick=40,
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
        /* Precision and equality differ on `(x=?, x=?)` against `(x=(?), x=?)`. */
        let repeats = repeats_a_label(ty1) || repeats_a_label(ty2);
        if (!repeats && !antisymmetry_agrees_with_equality(base_ctx, ty1, ty2)) {
          QCheck.Test.fail_reportf(
            "Property `antisymmetry_agrees_with_equality` failed on:\n  ty1 = %s\n  ty2 = %s\n  p12=%b p21=%b eq=%b",
            Typ.pretty_print(ty1),
            Typ.pretty_print(ty2),
            Typ.is_more_precise(base_ctx, ty1, ty2),
            Typ.is_more_precise(base_ctx, ty2, ty1),
            Typ.equal_up_to_aliases(base_ctx, ty1, ty2),
          );
        };
        if (!repeats && !precision_agrees_with_meet(base_ctx, ty1, ty2)) {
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
          switch (t.term) {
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
            switch (t.term) {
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
  let repeated =
    QuickAndSlow.aim(~maximum=60, "not asked for a meet: a label twice");
  let order_law =
    QuickAndSlow.law(
      ~quick=20,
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
        let asks_the_meet = !List.exists(types, ~f=repeats_a_label);
        if (!asks_the_meet) {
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
          (
            "agrees with the meet",
            !asks_the_meet
            || List.for_all(types, ~f=x =>
                 List.for_all(types, ~f=precision_agrees_with_meet(ctx, x))
               ),
          ),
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

  let tests = (
    "Typ.is_more_precise laws",
    single_type_law @ pair_law @ order_law,
  );
};

let tests = [
  explicit_unlabel_tests,
  id_refresh_tests,
  meet_tests,
  type_function_tests,
  normalize_tests,
  normalize_binder_tests,
  closed_entry_tests,
  up_to_aliases_tests,
  meet_rec_binder_tests,
  meet_rec_tests,
  meet_out_of_phase_tests,
  is_more_precise_tests,
  PrecisionLaw.tests,
  fast_equal_tests,
  alias_cycle_tests,
  bind_tvar_tests,
  written_apart_tests,
  show_vars_in_tests,
  diff_tests,
  recursive_def_tests,
  unroll_tests,
  is_syn_switch_tests,
];
