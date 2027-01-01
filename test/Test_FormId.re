/* Property tests for the FormId v2 classification layer
 * (Form.classify_label / label_of / mold_of / remold_candidates and
 * the family table), stated oracle-free against the form registry
 * (Form.forms / Form.defs_of / Form.compound_defs). */
open Alcotest;
open Haz3lcore;
open Poly;

let mold_testable: testable(Mold.t) =
  testable(Fmt.using(Mold.show, Fmt.string), Mold.equal);
let label_testable: testable(FormLabel.t) =
  testable(Fmt.using(FormLabel.show, Fmt.string), FormLabel.equal);
let form_id_testable: testable(Form.t) =
  testable(Fmt.using(Form.show, Fmt.string), Form.equal);
let sort_testable: testable(Sort.t) =
  testable(Fmt.using(Sort.show, Fmt.string), Sort.equal);
let family_testable: testable(Form.family) =
  testable(Fmt.using(Form.show_family, Fmt.string), Form.equal_family);

let all_labels: list(FormLabel.t) =
  Form.forms |> List.map(~f=snd) |> List.map(~f=(f: Form.def) => f.label);

let token_corpus: list(Token.t) = [
  "x",
  "foo",
  "A",
  "Cons",
  "5",
  "0.5",
  "true",
  "\"str\"",
  "_",
  "le",
  "l",
  "i",
  "th",
  "els",
  "+",
  "->",
  "==>",
  "~~~",
  "$%^",
  "()",
  "[]",
  "in",
  "then",
];

let corpus_labels: list(FormLabel.t) = List.map(~f=t => [t], token_corpus);

let case_name = (sort: Sort.t, label: FormLabel.t): string =>
  Sort.to_string(sort) ++ " / " ++ FormLabel.show(label);

let is_compound_label = (label: FormLabel.t): bool =>
  !List.is_empty(Form.compound_defs(label));

/* family construction: the family key is exactly the quotient of the
   definition rows by (label, outer-nib shape-role), checked both ways: no
   family spans two keys and no key spans two families. */
let check_family_grouping = (): unit => {
  /* A nib's shape-role is its shape with the precedence erased */
  let shape_role = (n: Nib.t): Grout.shape =>
    switch (n.shape) {
    | Convex => Convex
    | Concave(_) => Concave
    };
  let shape_role_testable: testable(Grout.shape) =
    testable(Grout.pp_shape, Grout.equal_shape);
  let key_testable =
    pair(label_testable, pair(shape_role_testable, shape_role_testable));
  let key =
      ((_, d): (Form.family, Form.def))
      : (FormLabel.t, (Grout.shape, Grout.shape)) => (
    d.label,
    Tuple2.map(d.mold.nibs, ~f=shape_role),
  );
  /* Fails listing each value of [by] whose rows disagree on [other] */
  let check_determines =
      (
        type k,
        type v,
        msg: string,
        by_t: testable(k),
        by: ((Form.family, Form.def)) => k,
        other_t: testable(v),
        other: ((Form.family, Form.def)) => v,
      )
      : unit =>
    check(
      list(pair(by_t, list(other_t))),
      msg,
      [],
      Form.forms
      |> Util.ListUtil.group_by(by)
      |> List.filter_map(~f=((k, rows)) =>
           switch (List.map(rows, ~f=other) |> Util.ListUtil.dedup) {
           | [_, _, ..._] as others => Some((k, others))
           | _ => None
           }
         ),
    );
  check_determines(
    "each family has one (label, shape-role) key",
    family_testable,
    fst,
    key_testable,
    key,
  );
  check_determines(
    "each (label, shape-role) key has one family",
    key_testable,
    key,
    family_testable,
    fst,
  );
};

/* family uniqueness: within a family, (out sort -> mold) is a
   function — rows sharing an out sort must have identical molds. */
let check_family_uniqueness = (): unit =>
  List.iter(
    ~f=
      (fam: Form.family) => {
        let defs = Form.defs_of(fam);
        check(
          bool,
          "every family is inhabited: " ++ Form.show_family(fam),
          true,
          defs != [],
        );
        List.iter(
          ~f=
            (d1: Form.def) =>
              List.iter(
                ~f=
                  (d2: Form.def) =>
                    if (d1.mold.out == d2.mold.out) {
                      check(
                        mold_testable,
                        "out->mold is a function in "
                        ++ Form.show_family(fam)
                        ++ " at "
                        ++ Sort.to_string(d1.mold.out),
                        d1.mold,
                        d2.mold,
                      );
                    },
                defs,
              ),
          defs,
        );
        List.iter(
          ~f=
            (d: Form.def) =>
              check(
                label_testable,
                "family label is row label: " ++ Form.show_family(fam),
                Form.label_of_family(fam),
                d.label,
              ),
          defs,
        );
      },
    Form.all_of_family,
  );

/* Says nothing of what is right: Alcotest logs each check, which took most of
   the time of the tests of every label at every sort. */
let check = (testable, name, expected, actual) =>
  if (!Alcotest.equal(testable, expected, actual)) {
    check(testable, name, expected, actual);
  };

/* classify_label is total and label-preserving; it picks the first
   remold candidate when one fits the sort (storing that sort), and
   otherwise falls back to stored-sort Any with the fallback mold
   (Parens: op wrapping one child; a multi-token family with rows: one
   of its own rows; bin for operator-shaped tokens, op otherwise). It
   emits TokInfix only where nothing else fits. */
let check_classify = (sort: Sort.t, label: FormLabel.t): unit => {
  let name = case_name(sort, label);
  let (id, stored) = Form.classify_label(sort, label);
  check(label_testable, "label: " ++ name, label, Form.label_of(id));
  /* TokInfix is a backup mold, so it is classified only where the token
     has no form of its own at the sort. Var-shaped delimiter prefixes
     never reach it (Var/TyVar/TyVarP cover all the IDP sorts), but the
     symbolic prefixes `-` and `=` have operator forms at only some
     sorts, so e.g. `-` at Typ does classify as TokInfix. */
  check(
    bool,
    "classify emits TokInfix only as a backup: " ++ name,
    true,
    switch (id) {
    | Form.TokInfix(_) =>
      Form.remold_candidates(label, sort)
      |> List.for_all(
           ~f=
             fun
             | (Form.TokInfix(_), _) => true
             | _ => false,
         )
    | _ => true
    },
  );
  switch (Form.remold_candidates(label, sort)) {
  | [(first, first_sort), ..._] =>
    check(form_id_testable, "first candidate: " ++ name, first, id);
    check(sort_testable, "stored sort: " ++ name, first_sort, stored);
    check(
      sort_testable,
      "mold sort: " ++ name,
      sort,
      Form.mold_of(id, stored).out,
    );
  | [] =>
    check(sort_testable, "fallback stored sort: " ++ name, Sort.Any, stored);
    let fallback_ok =
      switch (id) {
      | Compound(_) => is_compound_label(label)
      | Tok(_) => !is_compound_label(label)
      | TokInfix(_) => false
      };
    check(bool, "fallback class: " ++ name, true, fallback_ok);
    let mold = Form.mold_of(id, stored);
    switch (id, label) {
    | (Compound(Parens), _) =>
      check(
        mold_testable,
        "fallback mold: " ++ name,
        Mold.mk_op(Sort.Any, [Sort.Any]),
        mold,
      )
    /* A multi-token family always keeps one of its OWN row molds rather
       than the childless Any fallback (Form.mold_of), so that a tile
       with children never wears a mold without inner sorts (and a
       row-less multi-token family fails loudly rather than matching the
       childless fallback below). */
    | (Compound(fam), [_, _, ..._]) =>
      check(
        bool,
        "fallback mold is a row of the family: " ++ name,
        true,
        List.exists(Form.defs_of(fam), ~f=(def: Form.def) =>
          Mold.equal(def.mold, mold)
        ),
      );
      check(
        int,
        "fallback mold arity: " ++ name,
        List.length(label) - 1,
        List.length(mold.in_),
      );
    | (Compound(_), [] | [_])
    | (Tok(_), _)
    | (TokInfix(_), _) =>
      let fallback_mold =
        switch (label) {
        | [t]
            when
              Token.is_potential_operator(t)
              && !Token.is_potential_operand(t) =>
          Mold.mk_bin(Precedence.max, Sort.Any, [])
        | _ => Mold.mk_op(Sort.Any, [])
        };
      check(mold_testable, "fallback mold: " ++ name, fallback_mold, mold);
    };
  };
};

/* remold_candidates: every candidate carries the queried sort, fits
   it, and spells the label; candidates are Compound/Tok/TokInfix
   only, in three phases — Tok atoms, then compounds, then the
   TokInfix backups, which come last so that a symbolic prefix like
   `-` remolds to its real operator forms first; the compound
   candidates are the families of the label's matching rows (order
   pinned separately in check_same_label_order); TokInfix candidates
   appear exactly for InfixDelimiterPrefix tokens at its four sorts,
   with the concave-grout bin mold. */
let check_remold = (sort: Sort.t, label: FormLabel.t): unit => {
  let name = case_name(sort, label);
  let cands = Form.remold_candidates(label, sort);
  List.iter(
    ~f=
      ((c, st)) => {
        check(sort_testable, "candidate sort: " ++ name, sort, st);
        check(
          sort_testable,
          "candidate mold sort: " ++ name,
          sort,
          Form.mold_of(c, st).out,
        );
        check(
          label_testable,
          "candidate label: " ++ name,
          label,
          Form.label_of(c),
        );
      },
    cands,
  );
  let expected_compounds =
    Form.forms
    |> List.filter(~f=((_, def): (Form.family, Form.def)) =>
         def.label == label && def.mold.out == sort
       )
    |> List.map(~f=fst);
  let actual_compounds =
    cands
    |> List.filter_map(
         ~f=
           fun
           | (Form.Compound(fam), _) => Some(fam)
           | _ => None,
       );
  check(
    list(family_testable),
    "compound families (multiset): " ++ name,
    List.sort(~compare, expected_compounds),
    List.sort(~compare, actual_compounds),
  );
  let rec phases_ok = (cands, phase) =>
    switch (cands) {
    | [] => true
    | [(Form.Tok(_), _), ...tl] => phase <= 0 && phases_ok(tl, 0)
    | [(Form.Compound(_), _), ...tl] => phase <= 1 && phases_ok(tl, 1)
    | [(Form.TokInfix(_), _), ...tl] => phases_ok(tl, 2)
    };
  check(
    bool,
    "atoms, then compounds, then backups: " ++ name,
    true,
    phases_ok(cands, 0),
  );
  let expected_tok_infix =
    switch (label) {
    | [t] =>
      Form.is_infix_delimiter_op_prefix(t)
      && List.mem(
           [
             Sort.Exp,
             Pat,
             Typ,
             TPat,
             Drv(Exp),
             Drv(Pat),
             Drv(Typ),
             Drv(TPat),
           ],
           sort,
           ~equal=Sort.equal,
         )
    | _ => false
    };
  let tok_infix =
    cands
    |> List.filter(
         ~f=
           fun
           | (Form.TokInfix(_), _) => true
           | _ => false,
       );
  check(
    bool,
    "TokInfix candidate iff delimiter-prefix at an IDP sort: " ++ name,
    expected_tok_infix,
    tok_infix != [],
  );
  List.iter(
    ~f=
      ((c, st)) =>
        check(
          mold_testable,
          "TokInfix mold is the concave-grout bin: " ++ name,
          Mold.mk_bin(Precedence.concave_grout, sort, []),
          Form.mold_of(c, st),
        ),
    tok_infix,
  );
};

/* Same-label candidate order: where several families spell one
   label, the first candidate registered at a sort wins
   classification and leads the remold list (Form.same_label_rank).
   These pins state every intended order directly. */
let check_same_label_order = (): unit => {
  let compounds = (label: FormLabel.t, sort: Sort.t): list(Form.family) =>
    Form.remold_candidates(label, sort)
    |> List.filter_map(
         ~f=
           fun
           | (Form.Compound(fam), _) => Some(fam)
           | _ => None,
       );
  let pin = (name, label, sort, expected) =>
    check(list(family_testable), name, expected, compounds(label, sort));
  let drv = (s: Language.DrvSort.t) => Sort.Drv(s);
  pin("parens over aps at Exp", Token.tuple_lbl, Exp, [Parens, Ap]);
  pin("parens over aps at Pat", Token.tuple_lbl, Pat, [Parens, Ap]);
  pin("parens over aps at Typ", Token.tuple_lbl, Typ, [Parens, Ap]);
  pin(
    "aps over parens at Drv(Exp)",
    Token.tuple_lbl,
    drv(Exp),
    [Ap, Parens],
  );
  pin(
    "aps over parens at Drv(Pat)",
    Token.tuple_lbl,
    drv(Pat),
    [Ap, Parens],
  );
  pin("bin - over prefix - at Exp", ["-"], Exp, [Minus, UnaryMinus]);
  pin(
    "prefix - over bin - at Drv(Exp)",
    ["-"],
    drv(Exp),
    [UnaryMinus, Minus],
  );
  pin("bin + over prefix + (sum) at Typ", ["+"], Typ, [Plus, SumSingle]);
  pin(
    "entail over unary entail at Drv(Exp)",
    ["|-"],
    drv(Exp),
    [Entail, UnaryEntail],
  );
};

let tests = (
  "FormId",
  [
    test_case(
      "family is the (label, shape-role) quotient of the definition rows",
      `Quick,
      check_family_grouping,
    ),
    test_case("same-label candidate order", `Quick, check_same_label_order),
    /* A hole typed where a module item, signature item or module name goes
       is molded at that sort; with an expression mold there it would be
       styled as sort-inconsistent rather than as a hole. */
    test_case(
      "hole forms have a mold at every sort a hole is typed in", `Quick, () =>
      List.iter(
        ~f=
          (form: Form.atomic_form) => {
            let (_, molds) = Form.get_atomic_form(form);
            List.iter(
              ~f=
                (sort: Sort.t) =>
                  check(
                    bool,
                    Form.show_atomic_form(form)
                    ++ " at "
                    ++ Sort.to_string(sort),
                    true,
                    List.exists(
                      ~f=(m: Mold.t) => Sort.equal(m.out, sort),
                      molds,
                    ),
                  ),
              Sort.[Exp, Pat, Typ, TPat, Mod, Sig, MPat],
            );
          },
        [Form.ExplicitHole, Form.ImplicitHoleMarker],
      )
    ),
    test_case(
      "family uniqueness: (out sort -> mold) is a function; labels agree",
      `Quick,
      check_family_uniqueness,
    ),
    test_case(
      "Compound(family) label/mold agree with defs_of at each row sort",
      `Quick,
      () =>
      List.iter(
        ~f=
          (fam: Form.family) =>
            List.iter(
              ~f=
                (def: Form.def) => {
                  let name = Form.show_family(fam);
                  check(
                    label_testable,
                    name ++ " label",
                    def.label,
                    Form.label_of(Form.Compound(fam)),
                  );
                  check(
                    mold_testable,
                    name ++ " mold at " ++ Sort.to_string(def.mold.out),
                    def.mold,
                    Form.mold_of(Form.Compound(fam), def.mold.out),
                  );
                },
              Form.defs_of(fam),
            ),
        Form.all_of_family,
      )
    ),
    test_case(
      "a rowless multi-token family keeps an own row mold, not a childless one",
      `Quick,
      () => {
        /* Rule has rows only at Rul and Drv(Exp), Case only at Exp and
           Drv(Exp); classify_label stamps Sort.Any when nothing fits.
           Such a tile still has children, so its mold must have inner
           sorts — a childless operand mold made MakeTerm and
           Segment.remold_tile index past `in_`
           (Invalid_argument("List.nth_exn ..."), formerly Failure("nth")). */
        let check_row = (fam: Form.family, sort: Sort.t) => {
          let name = Form.show_family(fam) ++ " at " ++ Sort.to_string(sort);
          let mold = Form.mold_of(Form.Compound(fam), sort);
          check(
            int,
            name ++ ": mold arity",
            List.length(Form.label_of(Form.Compound(fam))) - 1,
            List.length(mold.in_),
          );
          check(
            bool,
            name ++ ": mold is a row of the family",
            true,
            List.exists(Form.defs_of(fam), ~f=(def: Form.def) =>
              Mold.equal(def.mold, mold)
            ),
          );
        };
        check_row(Rule, Sort.Any);
        check_row(Case, Sort.Mod);
        check_row(If, Sort.Any);
        check_row(Let, Sort.Any);
        /* and it stays in the requested language layer */
        check(
          sort_testable,
          "Rule at Drv(Pat) takes the Drv row",
          Sort.Drv(Exp),
          Form.mold_of(Form.Compound(Rule), Sort.Drv(Pat)).out,
        );
      },
    ),
    test_case(
      "multi-token fallback stays in requested language layer (never Drv unless Drv requested)",
      `Quick,
      () =>
      List.iter(
        ~f=
          fam =>
            if (fam != Form.Parens
                && List.length(Form.label_of(Form.Compound(fam))) >= 2) {
              let defs = Form.defs_of(fam);
              let first = List.hd_exn(defs);
              let first_non_drv =
                List.find(defs, ~f=(d: Form.def) =>
                  !Sort.is_drv(d.mold.out)
                );
              let first_drv =
                List.find(defs, ~f=(d: Form.def) => Sort.is_drv(d.mold.out));
              let expected_non_drv =
                Option.value(first_non_drv, ~default=first).mold;
              let expected_drv = Option.value(first_drv, ~default=first).mold;
              let any_mold = Form.mold_of(Form.Compound(fam), Sort.Any);
              check(
                mold_testable,
                Form.show_family(fam) ++ " at Any",
                expected_non_drv,
                any_mold,
              );
              if (Option.is_some(first_non_drv)) {
                check(
                  bool,
                  Form.show_family(fam) ++ " at Any is non-Drv",
                  false,
                  Sort.is_drv(any_mold.out),
                );
              };
              List.iter(
                ~f=
                  sort => {
                    let has_row =
                      List.exists(defs, ~f=(d: Form.def) =>
                        Sort.equal(d.mold.out, sort)
                      );
                    if (!has_row) {
                      let expected =
                        Sort.is_drv(sort) ? expected_drv : expected_non_drv;
                      check(
                        mold_testable,
                        Form.show_family(fam)
                        ++ " fallback at "
                        ++ Sort.to_string(sort),
                        expected,
                        Form.mold_of(Form.Compound(fam), sort),
                      );
                    };
                  },
                Sort.all,
              );
            },
        Form.all_of_family,
      )
    ),
    test_case(
      "mold_of prefers matching row, else first row in layer (If, Let, Ap, Rule pins)",
      `Quick,
      () => {
        /* If and Let declare Drv(Exp) before Exp in rows_of; non-Drv /
           Sort.Any fallbacks must still select the Exp row (never Drv
           unless the requested sort is Drv). Ap declares Exp, Pat, Typ,
           Drv(Exp), Drv(Pat); pinning catches silent changes to child
           parsing if rows_of is reordered within a layer. */
        let check_mold = (label, fam, requested, expected_out, expected_in) => {
          let mold = Form.mold_of(Form.Compound(fam), requested);
          check(sort_testable, label ++ ": out", expected_out, mold.out);
          check(
            list(sort_testable),
            label ++ ": in_",
            expected_in,
            mold.in_,
          );
        };
        check_mold(
          "If at Exp",
          Form.If,
          Sort.Exp,
          Sort.Exp,
          [Sort.Exp, Sort.Exp],
        );
        check_mold(
          "If at Drv(Exp)",
          Form.If,
          Sort.Drv(Exp),
          Sort.Drv(Exp),
          [Sort.Drv(Exp), Sort.Drv(Exp)],
        );
        check_mold(
          "If at Any falls back to Exp (non-Drv)",
          Form.If,
          Sort.Any,
          Sort.Exp,
          [Sort.Exp, Sort.Exp],
        );
        check_mold(
          "If at Pat falls back to Exp (non-Drv)",
          Form.If,
          Sort.Pat,
          Sort.Exp,
          [Sort.Exp, Sort.Exp],
        );
        check_mold(
          "If at Drv(Pat) falls back to Drv(Exp)",
          Form.If,
          Sort.Drv(Pat),
          Sort.Drv(Exp),
          [Sort.Drv(Exp), Sort.Drv(Exp)],
        );
        check_mold(
          "Let at Exp",
          Form.Let,
          Sort.Exp,
          Sort.Exp,
          [Sort.Pat, Sort.Exp],
        );
        check_mold(
          "Let at Drv(Exp)",
          Form.Let,
          Sort.Drv(Exp),
          Sort.Drv(Exp),
          [Sort.Drv(Pat), Sort.Drv(Exp)],
        );
        check_mold(
          "Let at Any falls back to Exp (non-Drv)",
          Form.Let,
          Sort.Any,
          Sort.Exp,
          [Sort.Pat, Sort.Exp],
        );
        check_mold(
          "Let at Pat falls back to Exp (non-Drv)",
          Form.Let,
          Sort.Pat,
          Sort.Exp,
          [Sort.Pat, Sort.Exp],
        );
        check_mold(
          "Let at Drv(Pat) falls back to Drv(Exp)",
          Form.Let,
          Sort.Drv(Pat),
          Sort.Drv(Exp),
          [Sort.Drv(Pat), Sort.Drv(Exp)],
        );
        check_mold("Ap at Exp", Form.Ap, Sort.Exp, Sort.Exp, [Sort.Exp]);
        check_mold("Ap at Pat", Form.Ap, Sort.Pat, Sort.Pat, [Sort.Pat]);
        check_mold("Ap at Typ", Form.Ap, Sort.Typ, Sort.Typ, [Sort.Typ]);
        check_mold(
          "Ap at Any falls back to first non-Drv row",
          Form.Ap,
          Sort.Any,
          Sort.Exp,
          [Sort.Exp],
        );
        check_mold(
          "Ap at Mod falls back to first non-Drv row",
          Form.Ap,
          Sort.Mod,
          Sort.Exp,
          [Sort.Exp],
        );
        check_mold(
          "Ap at Drv(Typ) falls back to first Drv row",
          Form.Ap,
          Sort.Drv(Typ),
          Sort.Drv(Exp),
          [Sort.Drv(Exp)],
        );
        check_mold(
          "Rule at Any falls back to Rul (non-Drv)",
          Form.Rule,
          Sort.Any,
          Sort.Rul,
          [Sort.Pat],
        );
        check_mold(
          "Rule at Drv(Pat) falls back to Drv(Exp)",
          Form.Rule,
          Sort.Drv(Pat),
          Sort.Drv(Exp),
          [Sort.Drv(Pat)],
        );
      },
    ),
    test_case(
      "classify_label on all form labels x all sorts: label-preserving, "
      ++ "first-candidate, never the unregistered fallback",
      `Quick,
      () =>
      List.iter(
        ~f=
          label =>
            List.iter(
              ~f=
                sort => {
                  check_classify(sort, label);
                  let (id, stored) = Form.classify_label(sort, label);
                  /* a registered label may classify as Tok when an atomic
                     class wins (e.g. "let" as a Var at Exp), but never as
                     the (Tok, Any) unregistered fallback */
                  check(
                    bool,
                    "registered label never (Tok, Any): "
                    ++ case_name(sort, label),
                    true,
                    switch (id, stored) {
                    | (Form.Tok(_), Sort.Any) => false
                    | _ => true
                    },
                  );
                },
              Sort.all,
            ),
        all_labels,
      )
    ),
    test_case(
      "classify_label on token corpus x all sorts: total, label-preserving, "
      ++ "sort-correct",
      `Quick,
      () =>
      List.iter(
        ~f=
          t =>
            List.iter(
              ~f=
                sort => {
                  check_classify(sort, [t]);
                  let (id, stored) = Form.classify_label(sort, [t]);
                  check(
                    bool,
                    "mold sort in {sort, Any}: " ++ case_name(sort, [t]),
                    true,
                    List.mem(
                      [sort, Sort.Any],
                      Form.mold_of(id, stored).out,
                      ~equal=Sort.equal,
                    ),
                  );
                  if (!is_compound_label([t])) {
                    check(
                      bool,
                      "unregistered token never Compound: "
                      ++ case_name(sort, [t]),
                      true,
                      switch (id) {
                      | Form.Compound(_) => false
                      | Form.Tok(_)
                      | Form.TokInfix(_) => true
                      },
                    );
                  };
                },
              Sort.all,
            ),
        token_corpus,
      )
    ),
    test_case(
      "remold_candidates on labels x sorts: sort-fit, label-preserving, "
      ++ "priority order, TokInfix placement",
      `Quick,
      () =>
      List.iter(
        ~f=
          label => List.iter(~f=sort => check_remold(sort, label), Sort.all),
        all_labels @ corpus_labels,
      )
    ),
    test_case(
      "is_infix_delimiter_op_prefix matches exactly the prefix tokens",
      `Quick,
      () => {
        let all_prefixes =
          Form.infix_delimiter_ops_prefixes @ Form.symbolic_delim_prefixes;
        let expected_set = String.Set.of_list(all_prefixes);
        List.iter(
          ~f=
            t =>
              check(
                bool,
                "prefix token is a member: " ++ t,
                true,
                Form.is_infix_delimiter_op_prefix(t),
              ),
          all_prefixes,
        );
        List.iter(
          ~f=
            t =>
              check(
                bool,
                "token membership agrees with prefix set: " ++ t,
                Set.mem(expected_set, t),
                Form.is_infix_delimiter_op_prefix(t),
              ),
          ["", "->", "=>", "let", "foo", ...token_corpus],
        );
      },
    ),
    /* Typing makes a token of each prefix, so a session sees ever more. */
    test_case(
      "the candidates kept per token do not grow with the tokens seen",
      `Quick,
      () => {
        let molds = () =>
          List.map(~f=t => Form.base_molds([t]), token_corpus);
        let before = molds();
        for (i in 1 to 30_000) {
          ignore(Form.base_molds(["x" ++ Int.to_string(i)]));
        };
        let (atomic, base) = Form.remembered_tokens();
        check(bool, "atomic candidates", true, atomic <= 10_000);
        check(bool, "base candidates", true, base <= 10_000);
        check(
          list(list(mold_testable)),
          "the same molds afterwards",
          before,
          molds(),
        );
      },
    ),
    test_case(
      "tokens_of_run examines a linear number of bytes on long runs",
      `Quick,
      () => {
        let check_linear = (label, mk_run, expected_tokens) => {
          let (n1, n2) = (500, 2000);
          let (toks1, w1) =
            Form.with_tokens_of_run_work(() =>
              Form.tokens_of_run(mk_run(n1))
            );
          let (toks2, w2) =
            Form.with_tokens_of_run_work(() =>
              Form.tokens_of_run(mk_run(n2))
            );
          check(list(string), label ++ " (n1)", expected_tokens(n1), toks1);
          check(list(string), label ++ " (n2)", expected_tokens(n2), toks2);
          check(
            bool,
            Printf.sprintf(
              "%s: work(%d)=%d should grow linearly over work(%d)=%d",
              label,
              n2,
              w2,
              n1,
              w1,
            ),
            true,
            w2 <= 5 * w1 && w2 <= 4 * n2 + 128,
          );
        };
        check_linear(
          "long identifier",
          n => String.make(n, 'a'),
          n => [String.make(n, 'a')],
        );
        check_linear(
          "long operator",
          n => String.make(n, '='),
          n => [String.make(n, '=')],
        );
        check_linear(
          "long float-like operand",
          n => "0." ++ String.make(n, '1'),
          n => ["0." ++ String.make(n, '1')],
        );
        /* Also check the agent diagnostic path from M7LDHQH. */
        let (n1, n2) = (500, 2000);
        let (res1, w1) =
          Form.with_tokens_of_run_work(() =>
            CompositionGo.Local.PerformUtils.find_reserved_binder(
              String.make(n1, 'a') ++ " ===",
            )
          );
        let (res2, w2) =
          Form.with_tokens_of_run_work(() =>
            CompositionGo.Local.PerformUtils.find_reserved_binder(
              String.make(n2, 'a') ++ " ===",
            )
          );
        check(option(string), "find_reserved_binder (n1)", None, res1);
        check(option(string), "find_reserved_binder (n2)", None, res2);
        check(
          bool,
          Printf.sprintf(
            "find_reserved_binder: work(%d)=%d should grow linearly over work(%d)=%d",
            n2,
            w2,
            n1,
            w1,
          ),
          true,
          w2 <= 5 * w1 && w2 <= 4 * n2 + 128,
        );
      },
    ),
  ]
  /* Reference specification: left-to-right incremental fold using
     Form.is_potential_token directly. */
  @ {
    let ref_tokens_of_run = (run: string): list(Token.t) =>
      Token.to_list(run)
      |> List.fold(~init=[], ~f=(tokens, char) =>
           switch (tokens) {
           | [last, ...before]
               when
                 String.equal(char, "<")
                 && String.length(last) > 1
                 && String.is_suffix(last, ~suffix="@") => [
               "@<",
               String.drop_suffix(last, 1),
               ...before,
             ]
           | [last, ...before]
               when Form.is_potential_token(Token.append(last, char)) => [
               Token.append(last, char),
               ...before,
             ]
           | _ => [char, ...tokens]
           }
         )
      |> List.rev;
    /* Property: tokens_of_run splits every run identically to the
       left-to-right is_potential_token fold. */
    let tokens_of_run_matches_incremental_fold = (run: string): bool =>
      List.equal(
        String.equal,
        Form.tokens_of_run(run),
        ref_tokens_of_run(run),
      );
    let alphabet = [|
      "a",
      "Z",
      "0",
      "9",
      "_",
      "'",
      "$",
      "^",
      "?",
      "!",
      "%",
      "&",
      "*",
      "+",
      ",",
      "-",
      ".",
      "/",
      ":",
      ";",
      "<",
      "=",
      ">",
      "@",
      "\\",
      "|",
      "~",
      "(",
      ")",
      "[",
      "]",
      "{",
      "}",
      "\"",
      "#",
      "`",
      " ",
      "∈",
      "≠",
      "¿",
      "⧖",
      "é",
      "λ",
      "日",
      "😀",
      "e\xcc\x81",
      "\xcc\x81",
    |];
    let gen_run = {
      open QCheck.Gen;
      let ( let* ) = bind;
      let (let+) = (g, f) => map(f, g);
      let* len = int_range(0, 24);
      let+ parts = list_size(return(len), oneof_array(alphabet));
      String.concat(parts);
    };
    let arb_run =
      QCheck.make(
        ~print=s => Printf.sprintf("%S", s),
        ~shrink=QCheck.Shrink.string,
        gen_run,
      );
    QuickAndSlow.law(
      ~quick=50,
      ~count=300,
      "tokens_of_run matches the incremental is_potential_token fold",
      arb_run,
      run => {
        if (!tokens_of_run_matches_incremental_fold(run)) {
          Alcotest.fail(
            Printf.sprintf(
              "tokens_of_run_matches_incremental_fold failed on %S",
              run,
            ),
          );
        };
        true;
      },
    );
  },
);
