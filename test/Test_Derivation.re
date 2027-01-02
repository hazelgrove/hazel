open Poly;
/* Tests for derivation mode logic: ALFA / propositional logic surface syntax,
   abbreviation parsing, and rule verification against the PropositionalLogic
   rule_set. */

open Alcotest;
open Haz3lcore;
open Language;
open Util;

/* ----------------------- parsing helpers ----------------------- */

/* Parse a string in the `Drv(Exp)` sort and extract the underlying
   `Drv.Exp.t`. The parser only wraps content as `DrvQuote(Exp(_), _)` when
   the Exp-level parser sees drv-specific tokens that don't fit in Exp; for
   bare identifiers or uppercase tokens the Exp parser succeeds on its own.
   So we only use this helper for strings containing drv-specific syntax
   (e.g. `|-`, `/\`, `\/`, `==>`, `[ ]`). Fails the test otherwise. */
let parse_drv_exp = (code: string): Drv.Exp.t => {
  switch (Parser.to_zipper(~root=Drv(Exp), code)) {
  | None => Alcotest.failf("Parser.to_zipper failed for %S", code)
  | Some(z) =>
    let term = MakeTerm.from_zip_for_sem(z, ~root=Drv(Exp)).term;
    switch (IdTagged.term_of(term)) {
    | DrvQuote(Exp(d), _) => d
    | _ =>
      Alcotest.failf(
        "expected DrvQuote(Exp(_), _) for %S, got %s",
        code,
        Exp.show(term),
      )
    };
  };
};

/* Parse a propositional logic proposition by embedding it on the right-hand
   side of a drv entailment judgement (`[] |- <code>`) so that the drv parser
   is forced to engage. Returns just the proposition. */
let parse_prop = (code: string): Drv.Exp.t => {
  let entail = parse_drv_exp("[] |- " ++ code);
  switch (Drv.Exp.term_of(entail)) {
  | Entail(_, p) => p
  | other =>
    Alcotest.failf(
      "expected Entail, got %s",
      other |> DrvTerm.Exp.cls_of_term |> DrvTerm.Exp.show_cls,
    )
  };
};

/* ----------------------- Drv.Exp smart constructors ----------------------- */
/* Build derivation expressions directly, bypassing parsing. This keeps the
   rule-verification tests focused on the checking logic rather than tokenization
   details. */

let d_var = (x: string): Drv.Exp.t => Drv.Exp.fresh(Var(x));
let d_ctx = (es: list(Drv.Exp.t)): Drv.Exp.t => Drv.Exp.fresh(Ctx(es));
let d_entail = (g: Drv.Exp.t, p: Drv.Exp.t): Drv.Exp.t =>
  Drv.Exp.fresh(Entail(g, p));
let d_and = (a, b): Drv.Exp.t => Drv.Exp.fresh(And(a, b));
let d_or = (a, b): Drv.Exp.t => Drv.Exp.fresh(Or(a, b));
let d_impl = (a, b): Drv.Exp.t => Drv.Exp.fresh(Impl(a, b));
let d_truth: Drv.Exp.t = Drv.Exp.fresh(Truth);
let d_falsity: Drv.Exp.t = Drv.Exp.fresh(Falsity);

/* ----------------------- syntax tests ----------------------- */

let check_term_cls =
    (~msg, ~expected: DrvTerm.Exp.cls, actual: DrvTerm.Exp.term) => {
  let actual_cls = DrvTerm.Exp.cls_of_term(actual);
  check(
    string,
    msg,
    DrvTerm.Exp.show_cls(expected),
    DrvTerm.Exp.show_cls(actual_cls),
  );
};

let test_parse_truth = () => {
  let e = parse_prop("Truth");
  check_term_cls(~msg="Truth parses", ~expected=Truth, Drv.Exp.term_of(e));
};

let test_parse_falsity = () => {
  let e = parse_prop("Falsity");
  check_term_cls(
    ~msg="Falsity parses",
    ~expected=Falsity,
    Drv.Exp.term_of(e),
  );
};

/* Capitalized bare names in Drv(Exp) are propositional variables. */
let test_parse_var = () => {
  let e = parse_prop("A");
  switch (Drv.Exp.term_of(e)) {
  | Var("A") => ()
  | other =>
    Alcotest.failf(
      "expected Var(\"A\"), got %s",
      other |> DrvTerm.Exp.cls_of_term |> DrvTerm.Exp.show_cls,
    )
  };
};

let test_parse_and = () => {
  let e = parse_prop("A /\\ B");
  switch (Drv.Exp.term_of(e)) {
  | And(l, r) =>
    switch (Drv.Exp.term_of(l), Drv.Exp.term_of(r)) {
    | (Var("A"), Var("B")) => ()
    | _ => Alcotest.fail("unexpected children for A /\\ B")
    }
  | _ => Alcotest.fail("A /\\ B did not parse as And")
  };
};

let test_parse_or = () => {
  let e = parse_prop("A \\/ B");
  switch (Drv.Exp.term_of(e)) {
  | Or(_, _) => ()
  | _ => Alcotest.fail("A \\/ B did not parse as Or")
  };
};

let test_parse_impl = () => {
  let e = parse_prop("A ==> B");
  switch (Drv.Exp.term_of(e)) {
  | Impl(_, _) => ()
  | _ => Alcotest.fail("A ==> B did not parse as Impl")
  };
};

/* /\ binds tighter than \/, so `A /\ B \/ C` is `(A /\ B) \/ C`. */
let test_parse_and_or_precedence = () => {
  let e = parse_prop("A /\\ B \\/ C");
  switch (Drv.Exp.term_of(e)) {
  | Or(l, _) =>
    switch (Drv.Exp.term_of(l)) {
    | And(_, _) => ()
    | _ => Alcotest.fail("expected /\\ inside \\/, got flat structure")
    }
  | _ => Alcotest.fail("A /\\ B \\/ C did not parse with Or at the top")
  };
};

/* \/ binds tighter than ==>, so `A \/ B ==> C` is `(A \/ B) ==> C`. */
let test_parse_or_impl_precedence = () => {
  let e = parse_prop("A \\/ B ==> C");
  switch (Drv.Exp.term_of(e)) {
  | Impl(l, _) =>
    switch (Drv.Exp.term_of(l)) {
    | Or(_, _) => ()
    | _ => Alcotest.fail("expected \\/ inside ==>")
    }
  | _ => Alcotest.fail("A \\/ B ==> C did not parse with Impl at the top")
  };
};

/* `!A` in propositional logic is sugar for `A ==> Falsity`. */
let test_parse_not_sugar = () => {
  let e = parse_prop("!A");
  switch (Drv.Exp.term_of(e)) {
  | Impl(l, r) =>
    switch (Drv.Exp.term_of(l), Drv.Exp.term_of(r)) {
    | (Var("A"), Falsity) => ()
    | _ => Alcotest.fail("!A did not desugar to A ==> Falsity")
    }
  | _ => Alcotest.fail("!A did not parse as an Impl")
  };
};

/* `|-` is the lowest precedence, so `A /\ B |- C` parses with Entail at the
   top. */
let test_parse_entail = () => {
  let e = parse_drv_exp("A /\\ B |- C");
  switch (Drv.Exp.term_of(e)) {
  | Entail(l, r) =>
    switch (Drv.Exp.term_of(l), Drv.Exp.term_of(r)) {
    | (And(_, _), Var("C")) => ()
    | _ => Alcotest.fail("unexpected children for A /\\ B |- C")
    }
  | _ => Alcotest.fail("A /\\ B |- C did not parse as Entail")
  };
};

/* [A, B] is a Ctx literal with two elements. */
let test_parse_ctx_literal = () => {
  let e = parse_drv_exp("[A, B] |- A");
  switch (Drv.Exp.term_of(e)) {
  | Entail(l, _) =>
    switch (Drv.Exp.term_of(l)) {
    | Ctx([a, b]) =>
      switch (Drv.Exp.term_of(a), Drv.Exp.term_of(b)) {
      | (Var("A"), Var("B")) => ()
      | _ => Alcotest.fail("ctx elements wrong")
      }
    | _ => Alcotest.fail("left of |- was not a 2-element Ctx")
    }
  | _ => Alcotest.fail("did not parse as Entail")
  };
};

/* Empty context literal [] on the left of |-. */
let test_parse_empty_ctx = () => {
  let e = parse_drv_exp("[] |- Truth");
  switch (Drv.Exp.term_of(e)) {
  | Entail(l, r) =>
    switch (Drv.Exp.term_of(l), Drv.Exp.term_of(r)) {
    | (Ctx([]), Truth) => ()
    | _ => Alcotest.fail("unexpected children for [] |- Truth")
    }
  | _ => Alcotest.fail("did not parse as Entail")
  };
};

/* ----------------------- abbreviation parsing tests ----------------------- */

/* `$x` is a quoted variable (abbreviation reference), not a regular variable.
   This is the simplification that replaced the old `$` prefix operator. */
let test_parse_dollar_var_is_quote = () => {
  let e = parse_prop("$a");
  switch (Drv.Exp.term_of(e)) {
  | Quote("$a") => ()
  | other =>
    Alcotest.failf(
      "expected Quote(\"$a\"), got %s",
      other |> DrvTerm.Exp.cls_of_term |> DrvTerm.Exp.show_cls,
    )
  };
};

let test_parse_dollar_longer_name = () => {
  let e = parse_prop("$foo");
  switch (Drv.Exp.term_of(e)) {
  | Quote("$foo") => ()
  | _ => Alcotest.fail("expected Quote(\"$foo\")")
  };
};

/* Without the `$` prefix, a lowercase identifier parses as a regular
   variable (not a Quote). */
let test_parse_plain_var_is_not_quote = () => {
  let e = parse_prop("a");
  switch (Drv.Exp.term_of(e)) {
  | Var("a") => ()
  | Quote(_) => Alcotest.fail("plain identifier parsed as Quote")
  | _ => Alcotest.fail("plain identifier did not parse as Var")
  };
};

/* Abbreviations compose with infix operators without requiring a space
   (this was previously broken by the `$` prefix operator). */
let test_parse_dollar_in_conjunction = () => {
  let e = parse_prop("$a /\\ $b");
  switch (Drv.Exp.term_of(e)) {
  | And(l, r) =>
    switch (Drv.Exp.term_of(l), Drv.Exp.term_of(r)) {
    | (Quote("$a"), Quote("$b")) => ()
    | _ => Alcotest.fail("expected two Quote children under And")
    }
  | _ => Alcotest.fail("did not parse as And")
  };
};

/* Parse a derivation quotation expression (`of_alfa_exp ... end`,
   `of_alfa_pat ... end`, `of_alfa_typ ... end`, `of_alfa_tpat ... end`,
   `of_prop ... end`, etc.): the expression and the `Drv.Any.t` in it. */
let parse_drv_quote = (code: string): (Exp.t, Drv.Any.t) =>
  switch (Parser.to_zipper(~root=Exp, code)) {
  | None => Alcotest.failf("Parser.to_zipper failed for %S", code)
  | Some(z) =>
    let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
    switch (IdTagged.term_of(term)) {
    | DrvQuote(d, _) => (term, d)
    | _ =>
      Alcotest.failf(
        "expected DrvQuote for %S, got %s",
        code,
        Exp.show(term),
      )
    };
  };

let test_printed_quote_sort = () => {
  let settings = ExpToSegment.Settings.editable(~inline=true);
  List.iter(
    [
      ("of_alfa_typ $t end", Sort.Drv(Typ)),
      ("of_alfa_tpat $a end", Sort.Drv(TPat)),
    ],
    ~f=((code, expected)) => {
      let (_, drv) = parse_drv_quote(code);
      switch (
        ExpToSegment.any_to_segment(
          ~ctx=ExpToSegment.in_scope_everywhere,
          ~settings,
          Drv(drv),
        )
      ) {
      | [Tile(tile)] =>
        check(string, code, Sort.show(expected), Sort.show(tile.sort))
      | _ => failf("expected one abbreviation tile for %s", code)
      };
    },
  );
};

let test_quoted_vars = () => {
  let cases = [
    ("of_alfa_exp fun x -> (x, 1) end", []),
    /* expression quotes */
    ("of_alfa_exp fun x -> $e end", ["$e"]),
    ("of_alfa_exp case x | L(a) => $e | R(b) => b end", ["$e"]),
    ("of_alfa_exp ($e, 1) end", ["$e"]),
    ("of_prop $e : Num end", ["$e"]),
    /* pattern quotes */
    ("of_alfa_exp fun $p -> 1 end", ["$p"]),
    ("of_alfa_exp case x | L($p) => 1 | R(b) => b end", ["$p"]),
    ("of_alfa_exp fun ($p, y) -> y end", ["$p"]),
    ("of_alfa_pat $p : Num end", ["$p"]),
    /* type quotes */
    ("of_alfa_exp fun (x : $t) -> x end", ["$t"]),
    ("of_alfa_exp case x | L(a : $t) => a | R(b) => b end", ["$t"]),
    ("of_alfa_typ $t * Num end", ["$t"]),
    ("of_prop 1 : $t end", ["$t"]),
    /* type pattern quotes */
    ("of_alfa_tpat $a end", ["$a"]),
    ("of_alfa_exp fun (x : rec $a -> Num) -> x end", ["$a"]),
    (
      "of_alfa_exp case x | L(a : rec $a -> Num) => a | R(b) => b end",
      ["$a"],
    ),
    ("of_alfa_typ (rec $a -> Num) * Bool end", ["$a"]),
    ("of_prop 1 : rec $a -> Num end", ["$a"]),
    /* multiple quotes */
    ("of_alfa_exp ($a, $b) end", ["$a", "$b"]),
    ("of_alfa_pat ($p, $q) end", ["$p", "$q"]),
    ("of_alfa_typ $t1 -> $t2 end", ["$t1", "$t2"]),
    ("of_alfa_exp fun ($p : $t) -> $e end", ["$e", "$p", "$t"]),
  ];
  List.iter(
    cases,
    ~f=((code, expected)) => {
      let (quote, drv) = parse_drv_quote(code);
      check(
        bool,
        code ++ " parses without holes",
        false,
        DrvTerm.Any.contains_hole(drv),
      );
      let (info, _, _) =
        Statics.uexp_to_info_map(
          ~only_type=false,
          ~ctx=Builtins.ctx_init(Some(Int)),
          ~ancestors=[],
          quote,
          Statics.Map.empty,
        );
      let sort = List.sort(~compare=String.compare);
      check(
        list(string),
        code,
        sort(expected),
        sort(List.map(Util.VarMap.to_list(info.co_ctx.uses), ~f=fst)),
      );
    },
  );
};

/* ----------------------- rule verification helpers ----------------------- */

let verify_rule =
    (rule: Rule.t, concl: Drv.Exp.t, prems: list(Drv.Exp.t)): RuleVerify.res => {
  let spec = RuleSpec.of_spec(rule);
  RuleVerify.verify(spec, (concl, prems));
};

let is_correct = (res: RuleVerify.res) => List.is_empty(res);

let check_correct = (~msg, rule, concl, prems) =>
  check(bool, msg, true, is_correct(verify_rule(rule, concl, prems)));

let check_incorrect = (~msg, rule, concl, prems) =>
  check(bool, msg, false, is_correct(verify_rule(rule, concl, prems)));

/* ----------------------- Truth_I ----------------------- */

let test_truth_i_correct = () =>
  check_correct(
    ~msg="[] |- Truth via Truth_I",
    Truth_I,
    d_entail(d_ctx([]), d_truth),
    [],
  );

/* The student sees which rule made the demand and what to check. */
let mismatch_feedback = (rule, concl, prems, required, advice) => {
  let failure = verify_rule(rule, concl, prems) |> List.hd_exn;
  let globals = Web.Globals.Model.init(~settings=Web.Settings.Model.init, ());
  let view =
    Web.ExplainThis.view(
      ~globals,
      ~inject=_ => Ui_effect.Ignore,
      ~explainThisModel=Web.ExplainThisModel.init,
      {
        cursor: None,
        indicated: None,
        projector: None,
        deduction:
          Some({
            rule:
              Some({
                rule,
                spec: RuleSpec.of_spec(rule),
              }),
            res: Incorrect(failure),
          }),
      },
    );
  module H = Virtual_dom_test_helpers.Node_helpers;
  let node = H.unsafe_convert_exn(view);
  let heading = H.select(node, ~selector=".section-title") |> List.hd_exn;
  check(string, "plain heading", Rule.show(rule), H.inner_text(heading));
  let shown = H.inner_text(node);
  List.iter(
    [Rule.show(rule) ++ " requires " ++ required, advice], ~f=substring =>
    check(bool, shown, true, String.is_substring(shown, ~substring))
  );
};

let test_truth_i_wrong_concl = () =>
  check_incorrect(
    ~msg="[] |- A cannot be derived by Truth_I",
    Truth_I,
    d_entail(d_ctx([]), d_var("A")),
    [],
  );

let test_truth_i_extra_premise = () =>
  check_incorrect(
    ~msg="Truth_I with an extra premise is a mismatch",
    Truth_I,
    d_entail(d_ctx([]), d_truth),
    [d_entail(d_ctx([]), d_truth)],
  );

/* ----------------------- Assumption ----------------------- */

let test_assumption_single = () =>
  check_correct(
    ~msg="[A] |- A via Assumption",
    Assumption,
    d_entail(d_ctx([d_var("A")]), d_var("A")),
    [],
  );

let test_assumption_picks_member = () =>
  check_correct(
    ~msg="[A, B] |- B via Assumption",
    Assumption,
    d_entail(d_ctx([d_var("A"), d_var("B")]), d_var("B")),
    [],
  );

let test_assumption_empty_ctx = () =>
  check_incorrect(
    ~msg="[] |- A not derivable by Assumption",
    Assumption,
    d_entail(d_ctx([]), d_var("A")),
    [],
  );

let test_assumption_not_in_ctx = () =>
  check_incorrect(
    ~msg="[B] |- A not derivable by Assumption",
    Assumption,
    d_entail(d_ctx([d_var("B")]), d_var("A")),
    [],
  );

/* ----------------------- And_I / And_E_L / And_E_R ----------------------- */

let test_and_i_correct = () =>
  check_correct(
    ~msg="[] |- A /\\ B from [|- A, |- B]",
    And_I,
    d_entail(d_ctx([]), d_and(d_var("A"), d_var("B"))),
    [d_entail(d_ctx([]), d_var("A")), d_entail(d_ctx([]), d_var("B"))],
  );

let test_and_i_missing_premise = () =>
  check_incorrect(
    ~msg="And_I with one premise is a mismatch",
    And_I,
    d_entail(d_ctx([]), d_and(d_var("A"), d_var("B"))),
    [d_entail(d_ctx([]), d_var("A"))],
  );

let test_and_i_wrong_connective = () =>
  check_incorrect(
    ~msg="And_I cannot derive an Or conclusion",
    And_I,
    d_entail(d_ctx([]), d_or(d_var("A"), d_var("B"))),
    [d_entail(d_ctx([]), d_var("A")), d_entail(d_ctx([]), d_var("B"))],
  );

/* Premises and conclusion must share a single context variable. */
let test_and_i_mismatched_ctx = () =>
  check_incorrect(
    ~msg="And_I with mismatched contexts between conclusion and premises",
    And_I,
    d_entail(d_ctx([d_var("G")]), d_and(d_var("A"), d_var("B"))),
    [
      d_entail(d_ctx([d_var("G")]), d_var("A")),
      d_entail(d_ctx([d_var("H")]), d_var("B")),
    ],
  );

let test_and_e_l_correct = () =>
  check_correct(
    ~msg="[] |- A from [|- A /\\ B] via And_E_L",
    And_E_L,
    d_entail(d_ctx([]), d_var("A")),
    [d_entail(d_ctx([]), d_and(d_var("A"), d_var("B")))],
  );

let test_and_e_l_takes_right = () =>
  check_incorrect(
    ~msg="And_E_L cannot conclude the right conjunct",
    And_E_L,
    d_entail(d_ctx([]), d_var("B")),
    [d_entail(d_ctx([]), d_and(d_var("A"), d_var("B")))],
  );

let test_and_e_r_correct = () =>
  check_correct(
    ~msg="[] |- B from [|- A /\\ B] via And_E_R",
    And_E_R,
    d_entail(d_ctx([]), d_var("B")),
    [d_entail(d_ctx([]), d_and(d_var("A"), d_var("B")))],
  );

/* ----------------------- Or_I_L / Or_I_R ----------------------- */

let test_or_i_l_correct = () =>
  check_correct(
    ~msg="[] |- A \\/ B from [|- A] via Or_I_L",
    Or_I_L,
    d_entail(d_ctx([]), d_or(d_var("A"), d_var("B"))),
    [d_entail(d_ctx([]), d_var("A"))],
  );

let test_or_i_l_wrong_side = () =>
  check_incorrect(
    ~msg="Or_I_L cannot be used when the premise is the right disjunct",
    Or_I_L,
    d_entail(d_ctx([]), d_or(d_var("A"), d_var("B"))),
    [d_entail(d_ctx([]), d_var("B"))],
  );

let test_or_i_r_correct = () =>
  check_correct(
    ~msg="[] |- A \\/ B from [|- B] via Or_I_R",
    Or_I_R,
    d_entail(d_ctx([]), d_or(d_var("A"), d_var("B"))),
    [d_entail(d_ctx([]), d_var("B"))],
  );

/* ----------------------- Implies_I / Implies_E ----------------------- */

/* Implies_I discharges the hypothesis by extending the context by `a`. */
let test_implies_i_correct = () =>
  check_correct(
    ~msg="[] |- A ==> B from [[A] |- B] via Implies_I",
    Implies_I,
    d_entail(d_ctx([]), d_impl(d_var("A"), d_var("B"))),
    [d_entail(d_ctx([d_var("A")]), d_var("B"))],
  );

let test_implies_i_context_not_extended = () =>
  check_incorrect(
    ~msg="Implies_I fails when hypothesis is not added to the premise ctx",
    Implies_I,
    d_entail(d_ctx([]), d_impl(d_var("A"), d_var("B"))),
    [d_entail(d_ctx([]), d_var("B"))],
  );

let test_implies_e_correct = () =>
  check_correct(
    ~msg="Modus ponens: [] |- B from [|- A ==> B, |- A]",
    Implies_E,
    d_entail(d_ctx([]), d_var("B")),
    [
      d_entail(d_ctx([]), d_impl(d_var("A"), d_var("B"))),
      d_entail(d_ctx([]), d_var("A")),
    ],
  );

/* ----------------------- Falsity_E ----------------------- */

/* Ex falso: from a proof of False, anything follows. */
let test_falsity_e_correct = () =>
  check_correct(
    ~msg="[] |- A from [|- Falsity] via Falsity_E",
    Falsity_E,
    d_entail(d_ctx([]), d_var("A")),
    [d_entail(d_ctx([]), d_falsity)],
  );

/* ----------------------- rule_set-level tests ----------------------- */

/* A rule that no rule set has can never be chosen. */
let test_rule_images_available = () =>
  check(
    list(string),
    "rules in no rule set",
    [],
    RuleImage.all
    |> List.filter(~f=image =>
         List.for_all(RuleImage.all_of_rule_set, ~f=rule_set =>
           Option.is_none(RuleImage.to_rule(rule_set, image))
         )
       )
    |> List.map(~f=RuleImage.show),
  );

/* Rules from other rule sets (e.g. ALFA typing) should not be dispatchable
   against the PropositionalLogic rule_set. */
let test_propositional_rule_set_only_includes_prop_logic = () => {
  check(
    bool,
    "Assumption is in PropositionalLogic",
    true,
    Option.is_some(RuleImage.to_rule(PropositionalLogic, Assumption)),
  );
  check(
    bool,
    "T_True is NOT in PropositionalLogic",
    true,
    Option.is_none(RuleImage.to_rule(PropositionalLogic, T_True)),
  );
  check(
    bool,
    "And_I is in PropositionalLogic",
    true,
    Option.is_some(RuleImage.to_rule(PropositionalLogic, And_I)),
  );
};

/* ----------------------- DerivationExercise manipulations ----------------------- */

let test_blank_spec_defaults = () => {
  let spec = Web.DerivationExercise.blank_spec(~title="t", ~module_name="M");
  check(string, "title", "t", spec.title);
  check(string, "module_name", "M", spec.module_name);
  check(int, "max_points default is 10", 10, spec.max_points);
  check(
    bool,
    "rule_set defaults to PropositionalLogic",
    true,
    spec.rule_set == PropositionalLogic,
  );
  check(int, "blank spec starts with one tree", 1, List.length(spec.trees));
};

/* The tree-manipulation helpers (`add_abbr`, `del_abbr`, ...) are defined
   over `p(Editor.t)` because they need to build fresh `Editor.t` nodes via
   `DerivationExercise.init`. We lift a blank spec into an `eds` so we can
   exercise them in tests. */
let eds_of_blank_spec = (): Web.DerivationExercise.eds => {
  let spec = Web.DerivationExercise.blank_spec(~title="t", ~module_name="M");
  Web.DerivationExercise.mapi(spec, (pos, z) =>
    Editor.Model.mk(z, ~root=Web.DerivationExercise.root_of_pos(pos))
  );
};

let test_add_abbr_grows_trees = () => {
  let eds = eds_of_blank_spec();
  let eds' = Web.DerivationExercise.add_abbr(eds, ~index=0);
  check(
    int,
    "add_abbr increments tree count",
    List.length(eds.trees) + 1,
    List.length(eds'.trees),
  );
};

let test_del_abbr_shrinks_trees = () => {
  let eds = eds_of_blank_spec();
  let eds' = Web.DerivationExercise.add_abbr(eds, ~index=0);
  let eds'' = Web.DerivationExercise.del_abbr(eds', ~index=0);
  check(
    int,
    "add_abbr then del_abbr returns to original tree count",
    List.length(eds.trees),
    List.length(eds''.trees),
  );
};

/* Adding an abbreviation at index 0 should renumber an existing
   `Abbr(Some(0))` reference inside later trees up to `Abbr(Some(1))`. */
let test_add_abbr_shifts_references = () => {
  let eds = eds_of_blank_spec();
  /* Add a premise to the first (and only) tree, then replace that premise
     with an abbreviation reference pointing at tree 0. */
  let with_prem =
    Web.DerivationExercise.add_premise(eds, ~pos=Trees(0, Value), ~index=0);
  let with_ref =
    Web.DerivationExercise.switch_abbr(
      with_prem,
      ~pos=Trees(0, Children(0, Value)),
      ~index=Some(0),
    );
  let grown = Web.DerivationExercise.add_abbr(with_ref, ~index=0);
  /* The original tree has shifted to position 1. Its single child should now
     be `Abbr(Some(1))`. */
  let tree = List.nth_exn(grown.trees, 1);
  switch (Tree.nth(tree, Children(0, Value))) {
  | Abbr(Some(1)) => ()
  | Abbr(other) =>
    Alcotest.failf(
      "expected Abbr(Some(1)) after shift, got Abbr(%s)",
      switch (other) {
      | None => "None"
      | Some(n) => "Some(" ++ Int.to_string(n) ++ ")"
      },
    )
  | Just(_) => Alcotest.fail("expected an Abbr node, got Just")
  };
};

/* Pushing an abbreviation back inline copies its tree into a second place
   on the slide; the copy must get fresh piece ids, since ids are resolved
   slide-wide (jump-to-tile, cursor inspector) and a shared id would always
   resolve to the abbreviation's source (#2277). */
let test_push_premise_fresh_ids = () => {
  let ids = (ed: Editor.t) => Segment.IDs.all(Zipper.zip(ed.state.zipper));
  /* Tree 0 is abbreviation d0; tree 1 has a premise referring to it. */
  let eds = Web.DerivationExercise.add_abbr(eds_of_blank_spec(), ~index=0);
  /* Give the abbreviation a premise too, so the copy is a tree, not a node. */
  let eds =
    Web.DerivationExercise.add_premise(eds, ~pos=Trees(0, Value), ~index=0);
  let eds =
    eds
    |> Web.DerivationExercise.add_premise(_, ~pos=Trees(1, Value), ~index=0)
    |> Web.DerivationExercise.switch_abbr(
         _,
         ~pos=Trees(1, Children(0, Value)),
         ~index=Some(0),
       );
  let eds =
    Web.DerivationExercise.push_premise(
      eds,
      ~pos=Trees(1, Children(0, Value)),
    );
  let tree_ids = tree =>
    Tree.flatten(tree)
    |> List.concat_map(~f=a =>
         switch (a) {
         | Web.DerivationExercise.Abbr.Just(d) =>
           ids(d.Web.DerivationExercise.jdmt)
         | Abbr(_) => []
         }
       );
  let source_ids = tree_ids(List.nth_exn(eds.trees, 0));
  let inlined_ids =
    tree_ids(
      Tree.nth_node(List.nth_exn(eds.trees, 1), Children(0, Value)),
    );
  check(
    int,
    "inlined tree has the abbreviation's premise too",
    2,
    List.length(
      Tree.flatten(
        Tree.nth_node(List.nth_exn(eds.trees, 1), Children(0, Value)),
      ),
    ),
  );
  check(
    bool,
    "no id in the inlined tree occurs in the abbreviation's tree",
    true,
    List.for_all(inlined_ids, ~f=id =>
      !List.mem(source_ids, id, ~equal=Id.equal)
    ),
  );
};

/* Editor.Model.refresh_ids makes a copy to live beside the original: it has
   the same text and no id in common, keeps the probes on their pieces (and
   drops one whose piece is gone), and takes along no completion that was not
   accepted. A deletion may have freed a delimiter that completion
   needs to give back to its owner, even in the fresh copy. */
type copy_source =
  | Plain
  | Selected
  | Completing(Selection.buffer);

let copy_cases =
  QCheck.(
    quad(
      oneof_list(Sort.[Exp, Drv(Exp)]),
      oneof([
        map(
          ts => (Test_ParserPieces.tokens_text(ts), None),
          Test_ParserPieces.arb_tokens,
        ),
        map(
          keyword =>
            (keyword ++ " x = 1 in x", Some(String.length(keyword))),
          oneof_list(["let", "type", "module"]),
        ),
      ]),
      list_small(nat_small),
      oneof_list([
        Plain,
        Selected,
        Completing(Unparsed),
        Completing(Parsed),
      ]),
    )
    |> set_print(((root, (text, deletion), probes, source)) =>
         Printf.sprintf(
           "%S%s at %s, probes %s, %s",
           text,
           Option.value_map(
             deletion,
             ~default="",
             ~f=Printf.sprintf(" backspace at %d"),
           ),
           Sort.show(root),
           String.concat(~sep=" ", List.map(probes, ~f=Int.to_string)),
           switch (source) {
           | Plain => "plain"
           | Selected => "selected"
           | Completing(Unparsed) => "completing a word"
           | Completing(Parsed) => "completing code"
           },
         )
       )
  );

let pieces = (z: Zipper.t) => Segment.IDs.all(Zipper.zip(z));

let edited_source = (~root, (text, deletion)) => {
  let parse = text => Option.value_exn(Parser.to_zipper(~root, text));
  switch (deletion) {
  | None => parse(text)
  | Some(at) =>
    let (text, at) =
      Sort.equal(root, Exp) ? (text, at) : ("{" ++ text ++ "}", at + 1);
    let z = parse(text) |> Test_TypingOrder.move_to(at);
    let after =
      Test_TypingOrder.perform_at(
        ~root,
        ~syntax=CachedSyntax.init(z),
        z,
        Destruct(Local(Left, ByChar)),
      );
    if (String.equal(Printer.of_zipper(z), Printer.of_zipper(after))) {
      QCheck.Test.fail_report("backspace did not edit the source");
    };
    /* Put the released = and its in on opposite sides of the caret. */
    Test_TypingOrder.move_to(at - 1 + String.length(" x ="), after);
  };
};

let program_with = (z, probes, source) => {
  let ids = pieces(z);
  let piece_at = n => List.nth(ids, Int.rem(n, max(1, List.length(ids))));
  /* The first probe is on no piece */
  let probed = [Id.mk(), ...List.filter_map(probes, ~f=piece_at)];
  let z =
    List.fold(probed, ~init=z, ~f=(z, id) =>
      Zipper.add_manual(id, Probe, z)
    );
  switch (source) {
  | Selected => Option.value(Zipper.select(Left, z), ~default=z)
  | Plain
  | Completing(_) => z
  };
};

let copy_with_suggestion = (~root, z, source) => {
  let parse = text => Option.value_exn(Parser.to_zipper(~root, text));
  let buffered =
    switch (source) {
    | Plain
    | Selected => z
    | Completing(mode) =>
      let content =
        switch (mode) {
        | Unparsed => [
            Piece.Secondary({
              id: Id.mk(),
              content: Comment("b"),
            }),
          ]
        | Parsed => Zipper.zip(parse("+ 2"))
        };
      Zipper.set_buffer(z, ~mode, ~content);
    };
  let model = Editor.Model.mk(z, ~root);

  Editor.Model.refresh_ids({
    ...model,
    state: {
      ...model.state,
      zipper: buffered,
    },
  }).
    state.
    zipper;
};

/* A probe as the place of its piece in the program, not its id */
let probes_at = (z: Zipper.t) =>
  List.filter_map(z.refractors.manuals, ~f=((id, entry)) =>
    List.findi(pieces(z), ~f=(_, id') => Id.equal(id, id'))
    |> Option.map(~f=((i, _)) => (i, Refractors.show_entry(entry)))
  )
  |> List.sort(~compare=Poly.compare);

let completion = z =>
  CanonicalCompletion.for_make_term(MakeTerm.semantic_source(z)).
    completed_seg;

/* Fresh ids must leave the text and the completed program unchanged. */
let same_program = (z, copy) => {
  let text = Printer.of_zipper(~holes="?");
  String.equal(text(z), text(copy))
  && EditingPrelude.equal_segment(completion(z), completion(copy))
  || QCheck.Test.fail_reportf(
       "same_program: text or completion differs for %S and %S",
       text(z),
       text(copy),
     );
};

/* No piece id survives the copy. */
let fresh_ids = (z, copy) => {
  let ids = pieces(z);
  List.for_all(pieces(copy), ~f=id => !List.mem(ids, id, ~equal=Id.equal))
  || QCheck.Test.fail_report("fresh_ids");
};

/* Keep every live probe at its old position and drop every dead one. */
let same_live_probes = (z, copy: Zipper.t) => {
  let live = probes_at(z);
  live == probes_at(copy)
  && List.length(copy.refractors.manuals) == List.length(live)
  || QCheck.Test.fail_report("same_live_probes");
};

/* Both copies keep the edited program and live probes. The editor also
   discards unaccepted suggestions. A second version sharing the benchmark
   renaming still drops probes whose pieces are gone and keeps stable ids
   for pieces it shares. */
let refresh_ids = ((root, text, probes, source)) => {
  let z = program_with(edited_source(~root, text), probes, source);
  let renaming = ref(Id.Map.empty);
  let benchmark = EditorWork.fresh_copy(~renaming, z);
  let copy = copy_with_suggestion(~root, z, source);
  let later_base = {
    ...edited_source(~root, text),
    refractors: z.refractors,
  };
  let later =
    switch (pieces(later_base)) {
    | [id, ..._] => Zipper.add_manual(id, Probe, later_base)
    | [] => later_base
    };
  let benchmark_later = EditorWork.fresh_copy(~renaming, later);
  let replay = EditorWork.fresh_copy(~renaming, z);
  List.for_all([benchmark, copy], ~f=copy =>
    same_program(z, copy) && fresh_ids(z, copy) && same_live_probes(z, copy)
  )
  && same_program(later, benchmark_later)
  && fresh_ids(later, benchmark_later)
  && same_live_probes(later, benchmark_later)
  && (
    List.equal(Id.equal, pieces(replay), pieces(benchmark))
    || QCheck.Test.fail_report("shared renaming changed ids")
  );
};

let prop_refresh_ids =
  QuickAndSlow.law(
    ~quick=8,
    ~count=300,
    "a copy: same accepted text and completion, fresh ids, same live probes",
    copy_cases,
    refresh_ids,
  );

/* A repeat call hits; 8 newer exercise states evict the entry. */
let test_stitch_term_memo_bounded = () => {
  let eds = eds_of_blank_spec();
  let stitched = Web.DerivationExercise.stitch_term(eds);
  check(
    bool,
    "repeat call returns the cached result",
    true,
    phys_equal(Web.DerivationExercise.stitch_term(eds), stitched),
  );
  for (_ in 1 to 8) {
    ignore(Web.DerivationExercise.stitch_term(eds_of_blank_spec()));
  };
  check(
    bool,
    "evicted after 8 newer states",
    false,
    phys_equal(Web.DerivationExercise.stitch_term(eds), stitched),
  );
};

/* ----------------------- number literals ----------------------- */

let print_drv = (d: Drv.Exp.t): string =>
  Grammar.DrvQuote(Exp(d), Jdmt)
  |> IdTagged.fresh
  |> ExpToSegment.exp_to_segment(
       ~ctx=ExpToSegment.in_scope_everywhere,
       ~settings=ExpToSegment.Settings.of_core(~inline=true, CoreSettings.on),
     )
  |> Printer.of_segment;

/* The browser's machine integers are 32 bits wide, so the first is already
   too big for one there, and the second is too big for 64 bits. */
let test_parse_large_numbers = () =>
  List.iter(
    ~f=
      n =>
        check(
          string,
          n,
          "of_jdmt " ++ n ++ " end",
          print_drv(parse_prop(n)),
        ),
    ["12345678901", "123456789012345678901234567890"],
  );

let check_evaluates =
    (
      check_rule,
      ~msg,
      rule,
      op: DrvGrammar.op_bin,
      e1: string,
      e2: string,
      value: string,
    ) => {
  let eval = (e, v) => Drv.Exp.fresh(Eval(e, v));
  let (n1, n2) = (parse_prop(e1), parse_prop(e2));
  check_rule(
    ~msg,
    rule,
    eval(Drv.Exp.fresh(BinOp(op, n1, n2)), parse_prop(value)),
    [eval(n1, n1), eval(n2, n2)],
  );
};

/* 1410065408 is what 100000 * 100000 wraps to in 32 bits. */
let test_times_is_exact = () => {
  check_evaluates(
    check_correct,
    ~msg="exact product",
    E_Times,
    Times,
    "100000",
    "100000",
    "10000000000",
  );
  check_evaluates(
    check_incorrect,
    ~msg="wrapped product",
    E_Times,
    Times,
    "100000",
    "100000",
    "1410065408",
  );
};

let test_compare_large_numbers = () =>
  check_evaluates(
    check_correct,
    ~msg="numbers past 64 bits that differ by one",
    E_Lt_T,
    Lt,
    "99999999999999999999",
    "100000000000000000000",
    "True",
  );

/* Its premises once bound one name for both numbers while its side condition
   read two others, so checking a correct step raised. */
let test_equal_numbers = () => {
  check_evaluates(
    check_correct,
    ~msg="equal numbers",
    E_Eq_T,
    Eq,
    "2",
    "2",
    "True",
  );
  check_evaluates(
    check_incorrect,
    ~msg="unequal numbers",
    E_Eq_T,
    Eq,
    "2",
    "3",
    "True",
  );
};

/* Every other rule that reads a number, on a step that holds and on one that
   does not. */
let test_number_rules = () => {
  List.iter(
    ~f=
      ((rule, op, e1, e2, value, holds)) =>
        check_evaluates(
          holds ? check_correct : check_incorrect,
          ~msg=Rule.show(rule) ++ " on " ++ e1 ++ ", " ++ e2 ++ ": " ++ value,
          rule,
          op,
          e1,
          e2,
          value,
        ),
    [
      (Rule.E_Plus, DrvGrammar.Plus, "2", "3", "5", true),
      (E_Plus, Plus, "2", "3", "6", false),
      (E_Minus, Minus, "2", "3", "-1", true),
      (E_Minus, Minus, "2", "3", "1", false),
      (E_Lt_F, Lt, "2", "2", "False", true),
      (E_Lt_F, Lt, "2", "3", "False", false),
      (E_Gt_T, Gt, "3", "2", "True", true),
      (E_Gt_T, Gt, "2", "2", "True", false),
      (E_Gt_F, Gt, "2", "2", "False", true),
      (E_Gt_F, Gt, "3", "2", "False", false),
      (E_Eq_F, Eq, "2", "3", "False", true),
      (E_Eq_F, Eq, "2", "2", "False", false),
    ],
  );
  let five = parse_prop("5");
  let negated = value =>
    Drv.Exp.fresh(Eval(Drv.Exp.fresh(Neg(five)), parse_prop(value)));
  let prems = [Drv.Exp.fresh(Eval(five, five))];
  check_correct(~msg="E_Neg", E_Neg, negated("-5"), prems);
  check_incorrect(~msg="E_Neg, wrong sign", E_Neg, negated("5"), prems);
};

/* A side condition can only read what matching the conclusion and premises
   bound. Matching each against itself binds exactly those names. */
let test_side_conditions_are_bound = () => {
  let unbound = rule => {
    let { concl, prems, tests }: RuleSpec.t = RuleSpec.of_spec(rule);
    let (bound, _) =
      List.fold(
        [concl, ...prems], ~init=(String.Map.empty, []), ~f=(acc, e) =>
        RuleVerify.go_spec(acc, (Exp(e), Exp(e)))
      );
    List.concat_map(tests, ~f=RuleFormula.get_symbols)
    |> List.filter(~f=name => !Map.mem(bound, name))
    |> List.map(~f=name => Rule.show(rule) ++ ": " ++ name);
  };
  check(
    list(string),
    "side-condition variables that nothing binds",
    [],
    List.concat_map(Rule.all, ~f=unbound),
  );
};

/* Synthesis for a pair let under gradual typing gives the body's type. */
let test_gradual_let_pair = () => {
  let typ = Drv.Typ.fresh;
  let pat = x => Drv.Pat.fresh(Var(x));
  let syn = (ctx, e, t) => d_entail(ctx, Drv.Exp.fresh(Syn(e, t)));
  let num = typ(Num);
  let bool = typ(Bool);
  let has = (x, t) => Drv.Exp.fresh(HasType(d_var(x), t));
  let gamma = d_ctx([]);
  let inner = d_ctx(Drv.Exp.cons_ctx([has("x", num)], has("y", bool)));
  let let_pair =
    Drv.Exp.fresh(
      Let(
        Drv.Pat.fresh(Pair(pat("x"), pat("y"))),
        d_var("p"),
        d_var("x"),
      ),
    );
  let pair = typ(Prod(num, bool));
  let prems = [
    syn(gamma, d_var("p"), pair),
    Drv.Exp.fresh(MatchedProd(pair, pair)),
    syn(inner, d_var("x"), num),
  ];
  check_correct(
    ~msg="the body's type",
    S_LetPair_GT,
    syn(gamma, let_pair, num),
    prems,
  );
  check_incorrect(
    ~msg="another type",
    S_LetPair_GT,
    syn(gamma, let_pair, bool),
    prems,
  );
};

/* Regression for #3025: editing a derivation cell must go through the cell's
   own model. It used to update a fresh, empty `CodeEditable.Model.mk`, so
   everything but the editor (context menu, and the statics/dynamics that
   completion and go-to-definition read) was thrown away. */
let test_edit_updates_cell_model = () => {
  module M = Web.DerivationExerciseMode;
  let settings = Web.Settings.Model.init;
  let model =
    M.Model.of_spec(
      ~settings,
      ~instructor_mode=false,
      Web.DerivationExercise.blank_spec(~title="t", ~module_name="t"),
    );
  let pos = Web.DerivationExercise.Prelude;
  let updated =
    M.Update.update(
      ~settings,
      ~schedule_action=_ => (),
      ~scratch_mode=true,
      Editor(pos, MainEditor(ContextMenu(Util.Menu.Open))),
      model,
    );
  let cell =
    Web.DerivationExercise.get_stitched_opt(pos, updated.model.cells)
    |> Option.value_exn;
  check(
    bool,
    "context menu opened in the cell's model",
    true,
    Option.is_some(cell.editor.context_menu),
  );
};

let cell_test_model = () => {
  let settings = Web.Settings.Model.init;
  (
    settings,
    Web.DerivationExerciseMode.Model.of_spec(
      ~settings,
      ~instructor_mode=false,
      Web.DerivationExercise.blank_spec(~title="t", ~module_name="t"),
    ),
  );
};

/* An edit must keep the statics the cell already has. */
let test_edit_preserves_cell_statics = () => {
  module M = Web.DerivationExerciseMode;
  let (settings, model) = cell_test_model();
  let pos = Web.DerivationExercise.Prelude;
  let marker = Id.mk();
  let cell =
    Web.DerivationExercise.get_stitched_opt(pos, model.cells)
    |> Option.value_exn;
  let model = {
    ...model,
    cells:
      Web.DerivationExercise.put_stitched(
        pos,
        model.cells,
        {
          ...cell,
          editor: {
            ...cell.editor,
            statics: {
              ...cell.editor.statics,
              error_ids: [marker],
            },
          },
        },
      ),
  };
  let updated =
    M.Update.update(
      ~settings,
      ~schedule_action=_ => (),
      ~scratch_mode=true,
      Editor(pos, MainEditor(ContextMenu(Util.Menu.Open))),
      model,
    );
  let cell' =
    Web.DerivationExercise.get_stitched_opt(pos, updated.model.cells)
    |> Option.value_exn;
  check(
    bool,
    "statics survive an edit",
    true,
    List.equal(Id.equal, cell'.editor.statics.error_ids, [marker]),
  );
};

/* Evaluation results reach a cell the user can't edit; other result actions
   (e.g. toggling the stepper) don't. */
let test_read_only_result_action = () => {
  module M = Web.DerivationExerciseMode;
  let (settings, model) = cell_test_model();
  let pos = Web.DerivationExercise.Prelude;
  let send = action =>
    M.Update.update(
      ~settings,
      ~schedule_action=_ => (),
      ~scratch_mode=false,
      Editor(pos, ResultAction(action)),
      model,
    );
  check(
    bool,
    "prelude is read-only for a student",
    false,
    Web.DerivationExercise.is_editable(
      ~instructor_mode=false,
      ~trees=model.editors.trees,
      pos,
    ),
  );
  let result_of =
      (cells: Web.DerivationExercise.stitched(Web.CellEditor.Model.t)) =>
    Calc.get_value(
      (
        Web.DerivationExercise.get_stitched_opt(pos, cells) |> Option.value_exn
      ).
        result.
        result,
    );
  check(
    bool,
    "UpdateResult lands in a read-only cell",
    true,
    phys_equal(
      result_of(send(UpdateResult(ProgramResult.evaluating)).model.cells),
      ProgramResult.evaluating,
    ),
  );
  check_raises(
    "ToggleStepper is invalid in a read-only cell",
    Web.Updated.InvalidAction,
    () =>
    ignore(send(ToggleStepper))
  );
};

/* An edit aimed at a position that no longer names a cell is dropped
   quietly, the same rule as a late worker result (#3121 + #3129). */
let test_edit_missing_cell_dropped = () => {
  module M = Web.DerivationExerciseMode;
  let (settings, model) = cell_test_model();
  let missing = Web.DerivationExercise.Trees(0, Children(0, Value));
  let updated =
    M.Update.update(
      ~settings,
      ~schedule_action=_ => (),
      ~scratch_mode=true,
      Editor(missing, MainEditor(ContextMenu(Util.Menu.Open))),
      model,
    );
  check(
    bool,
    "missing-cell edit leaves model untouched",
    true,
    phys_equal(updated.model, model),
  );
};

/* After a debounced edit on a Scratch/Doc derivation slide, RefreshStatics
   must reach DerivationExerciseMode.Update.calculate (not be swallowed by
   ScratchMode.Update.calculate) so statics and judgement status catch up. */
let test_scratch_drv_refresh_statics = () => {
  module S = Web.ScratchMode;
  let settings = Web.Settings.Model.init;
  let core_no_dyn = {
    ...settings.core,
    elaborate: true,
    dynamics: false,
  };
  let pad = S.Scratchpad.blank_drv(~settings=core_no_dyn, "D");
  let scratch: S.Model.t = {
    current: 0,
    scratchpads: [pad],
  };
  let drv_of = (s: S.Model.t) =>
    switch (List.nth_exn(s.scratchpads, 0).kind) {
    | Drv(m) => m
    | Code(_) => fail("expected a derivation scratchpad")
    };
  let goal = Web.DerivationExercise.Trees(0, Value);
  /* Pick Truth_I and enter `[] |- Truth` in the goal judgement. */
  let scratch =
    S.Update.update(
      ~settings,
      ~is_documentation=false,
      ~schedule_action=_ => (),
      DrvAction(
        MapEditor(
          Web.DerivationExercise.switch_rule(~pos=goal, ~rule=Some(Truth_I)),
        ),
      ),
      scratch,
    ).
      model;
  let drv = drv_of(scratch);
  let edited_goal =
    Editor.Model.mk(
      ~root=Drv(Exp),
      Web.DerivationExercise.zipper_of_code(~root=Drv(Exp), "[] |- Truth"),
    );
  let drv = {
    ...drv,
    editors:
      Web.DerivationExercise.put_main_editor(
        ~selection=goal,
        drv.editors,
        edited_goal,
      ),
  };
  let scratch: S.Model.t = {
    ...scratch,
    scratchpads: [
      {
        ...List.nth_exn(scratch.scratchpads, 0),
        kind: Drv(drv),
      },
    ],
  };
  Fun.protect(
    ~finally=
      () => {
        Web.CodeWithStatics.StaticsDebounce.timer_id := None;
        Web.CodeWithStatics.StaticsDebounce.force_on_next := false;
      },
    () => {
      /* Deliver RefreshStatics (what the 225ms debounce timer fires) and
         recalculate through ScratchMode with is_edited=false. */
      let scratch =
        S.Update.update(
          ~settings,
          ~is_documentation=false,
          ~schedule_action=_ => (),
          DrvAction(RefreshStatics),
          scratch,
        ).
          model;
      let scratch =
        S.Update.calculate(
          ~settings=core_no_dyn,
          ~autoprobe_mode=Haz3lcore.AutoProbe.Off,
          ~is_edited=false,
          ~schedule_action=_ => (),
          scratch,
        );
      let goal_cell =
        Web.DerivationExercise.get_stitched_opt(goal, drv_of(scratch).cells)
        |> Option.value_exn;
      let elab = goal_cell.editor.statics.elaborated;
      let eval_result =
        switch (
          WorkerServer.evaluate_sync({
            expr: elab,
            eval_info_map:
              EvalInfo.of_info_map(
                ~targets=goal_cell.editor.statics.targets,
                ~probe_all=false,
                goal_cell.editor.statics.info_map,
              ),
            prev: IncrEval.empty,
          })
        ) {
        | Ok((result, state)) =>
          ProgramResult.ResultOk(
            ProgramResult.{
              result,
              state,
            },
          )
        | Error(e) => ProgramResult.ResultFail(e)
        };
      /* Deliver the evaluated judgement back and recalculate: verified_tree
         must now mark the goal Correct (not left stale). */
      let scratch =
        S.Update.update(
          ~settings,
          ~is_documentation=false,
          ~schedule_action=_ => (),
          DrvAction(Editor(goal, ResultAction(UpdateResult(eval_result)))),
          scratch,
        ).
          model;
      let scratch =
        S.Update.calculate(
          ~settings=core_no_dyn,
          ~autoprobe_mode=Haz3lcore.AutoProbe.Off,
          ~is_edited=false,
          ~schedule_action=_ => (),
          scratch,
        );
      let info =
        Web.DerivationExerciseMode.Model.get_derivation_info_at(
          goal,
          drv_of(scratch),
        )
        |> Option.value_exn;
      check(
        string,
        "goal judgement is verified Correct after RefreshStatics",
        Web.DrvGrading.VerifiedTree.show_res(Correct),
        Web.DrvGrading.VerifiedTree.show_res(info.res),
      );
    },
  );
};

/* RefreshStatics asks for a recalculation and forces the next statics run. */
let test_refresh_statics_forces = () => {
  module M = Web.DerivationExerciseMode;
  let (settings, model) = cell_test_model();
  Web.CodeWithStatics.StaticsDebounce.force_on_next := false;
  /* Reset the global flag even if a check fails, so it can't leak into later
     tests. */
  Fun.protect(
    ~finally=() => Web.CodeWithStatics.StaticsDebounce.force_on_next := false,
    () => {
      let updated =
        M.Update.update(
          ~settings,
          ~schedule_action=_ => (),
          RefreshStatics,
          model,
        );
      check(
        bool,
        "force_on_next set",
        true,
        Web.CodeWithStatics.StaticsDebounce.force_on_next^,
      );
      check(bool, "recalculate requested", true, updated.recalculate);
    },
  );
};

/* ----------------------- test registration ----------------------- */

/* A premise-edit fixture whose cells can be told apart: the derivation
   `root (∧-I) <- mid (∨-I-L) <- leaf (⊃-I)`. Every existing cell carries its
   own rule, and cells created by an edit carry none, so the rule at a
   landing position names the cell the selection landed on. */
let premise_root = Web.DerivationExercise.Trees(0, Value);
let premise_mid = Web.DerivationExercise.Trees(0, Children(0, Value));
let premise_leaf =
  Web.DerivationExercise.Trees(0, Children(0, Children(0, Value)));

let tagged_eds = (): Web.DerivationExercise.eds => {
  open Web.DerivationExercise;
  let eds = eds_of_blank_spec();
  let eds = add_premise(eds, ~pos=premise_root, ~index=0);
  let eds = add_premise(eds, ~pos=premise_mid, ~index=0);
  eds
  |> switch_rule(~pos=premise_root, ~rule=Some(RuleImage.And_I))
  |> switch_rule(~pos=premise_mid, ~rule=Some(RuleImage.Or_I_L))
  |> switch_rule(~pos=premise_leaf, ~rule=Some(RuleImage.Implies_I));
};

let landed_on =
    (eds: Web.DerivationExercise.eds, pos: Web.DerivationExercise.pos)
    : option(RuleImage.t) => {
  switch (pos) {
  | Trees(i, tree_pos) =>
    switch (Tree.nth(List.nth_exn(eds.trees, i), tree_pos)) {
    | Just({ rule, _ }) => rule
    | Abbr(_) => fail("selected an abbreviation reference")
    }
  | Prelude
  | Setup => fail("expected a derivation cell")
  };
};

let landing: testable(option(RuleImage.t)) =
  option(testable(Fmt.of_to_string(RuleImage.show), (==)));

let created = None;
let cell = rule => Some(rule);

module H = Virtual_dom_test_helpers.Node_helpers;

let premise_view = (eds: Web.DerivationExercise.eds) => {
  open Web.DerivationExerciseMode;
  let settings = {
    ...Web.Settings.Model.init,
    instructor_mode: true,
  };
  let spec = Web.DerivationExercise.map(eds, editor => editor.state.zipper);
  let model = Model.of_spec(~settings, ~instructor_mode=true, spec);
  let actions = ref([]);
  let record = action =>
    Ui_effect.of_sync_fun(() => actions := [action, ...actions^], ());
  let nodes =
    View.view(
      ~globals=Web.Globals.Model.init(~settings, ()),
      ~signal=(e: View.event) => record(`Signal(e)),
      ~inject=(a: Update.t) => record(`Edit(a)),
      ~inject_explainthis=_ => Ui_effect.Ignore,
      ~selection=None,
      ~scratch_mode=true,
      model,
    );
  (List.map(nodes, ~f=H.unsafe_convert_exn), actions);
};

let click_in_view = (eds, ~button) => {
  let (nodes, actions) = premise_view(eds);
  let button = button(nodes);
  module Js = Js_of_ocaml.Js;
  FakePage.check_mousedown_keeps_focus(button);
  H.User_actions.click_on(button);
  /* The newly selected editor becomes available after the click. */
  let focused = ref(false);
  let editor =
    Js.Unsafe.obj([|
      ("focus", Js.Unsafe.inject(Js.wrap_callback(_ => focused := true))),
    |]);
  let lookup = id =>
    Js.to_string(id) == "active-code-editor"
      ? Js.Opt.return(editor) : Js.null;
  FakePage.with_props(
    FakePage.document(),
    [("getElementById", Js.Unsafe.inject(Js.wrap_callback(lookup)))],
    () =>
    ignore(FocusEffect.execute(): bool)
  );
  check(bool, "focus the active editor after render", true, focused^);
  switch (List.rev(actions^)) {
  | [
      `Edit(MapEditor(edit)),
      `Signal(MakeActive(InCell(pos, MainEditor))),
    ] => (
      edit(eds),
      pos,
    )
  | _ => fail("a premise edit injects one edit and selects one main editor")
  };
};

let by_class = (nodes, cls) =>
  List.concat_map(nodes, ~f=node => H.select(node, ~selector="." ++ cls));

let children_with = (~cls, node: H.t): list(H.t) =>
  switch (node) {
  | Element({ children, _ }) =>
    List.filter(children, ~f=child => H.has_class(child, ~cls))
  | Text(_)
  | Widget => []
  };

let only = (what: string): (list(H.t) => H.t) =>
  fun
  | [node] => node
  | found => failf("expected one %s, found %d", what, List.length(found));

/* Whether [node] is the label-and-menu of the cell labelled [label]. */
let is_cell_label = (~label: string, node: H.t): bool =>
  H.has_class(node, ~cls="deduction-label-wrapper")
  && List.exists(children_with(~cls="deduction-label", node), ~f=l =>
       String.equal(String.strip(H.inner_text(l)), label)
     );

let cell_label = (nodes: list(H.t), ~label: string): H.t =>
  by_class(nodes, "deduction-label-wrapper")
  |> List.filter(~f=is_cell_label(~label))
  |> only("cell labelled " ++ label);

/* The menu item [tooltip] of the cell labelled [label]. */
let menu_item = (~label, ~tooltip, nodes) =>
  cell_label(nodes, ~label)
  |> children_with(~cls="dropdown")
  |> only("dropdown")
  |> children_with(~cls="named-menu-item")
  |> List.filter(~f=item =>
       String.is_substring(H.inner_text(item), ~substring=tooltip)
     )
  |> only(tooltip);

/* The button adding premise [index] of the cell labelled [label]. */
let add_premise_button = (~label, ~index, nodes) =>
  by_class(nodes, "deduction-prems-label")
  |> List.filter(~f=node =>
       List.exists(
         children_with(~cls="deduction-label-wrapper", node),
         ~f=is_cell_label(~label),
       )
     )
  |> only("premises of " ++ label)
  |> children_with(~cls="deduction-prems")
  |> only("premise list")
  |> children_with(~cls="deduction-just-wrapper")
  |> (wrappers => List.nth_exn(wrappers, index))
  |> children_with(~cls="add-premise-btn")
  |> only("add-premise button");

let add_abbr_button = (~index, nodes) =>
  by_class(nodes, "add-abbr-btn")
  |> (buttons => List.nth_exn(buttons, index));

/* The view's premise-edit buttons apply their edit and select the cell it
   affected. */
let test_premise_edit_buttons_select = () => {
  let eds = tagged_eds();
  let lands = (msg, expected_pos, expected, (eds, pos)) => {
    check(
      testable(Fmt.of_to_string(Web.DerivationExercise.show_pos), (==)),
      msg,
      expected_pos,
      pos,
    );
    check(landing, msg, expected, landed_on(eds, pos));
  };
  lands(
    "add premise selects the new cell",
    Trees(0, Children(1, Value)),
    created,
    click_in_view(eds, ~button=add_premise_button(~label="∧-I", ~index=1)),
  );
  lands(
    "add a nested premise",
    Trees(0, Children(0, Children(1, Value))),
    created,
    click_in_view(eds, ~button=add_premise_button(~label="∨-I-L", ~index=1)),
  );
  lands(
    "delete premise selects the parent",
    premise_mid,
    cell(RuleImage.Or_I_L),
    click_in_view(
      eds,
      ~button=menu_item(~label="⊃-I", ~tooltip="Delete Premise"),
    ),
  );
  lands(
    "pop selects the popped cell",
    premise_root,
    cell(RuleImage.Implies_I),
    click_in_view(
      eds,
      ~button=menu_item(~label="⊃-I", ~tooltip="Pop out to Abbr"),
    ),
  );
  lands(
    "push selects the pushed cell",
    Trees(1, Children(0, Children(0, Value))),
    cell(RuleImage.Implies_I),
    click_in_view(
      Web.DerivationExercise.pop_premise(eds, ~pos=premise_leaf),
      ~button=menu_item(~label="•", ~tooltip="Push back Abbr"),
    ),
  );
  let popped = Web.DerivationExercise.pop_premise(eds, ~pos=premise_leaf);
  lands(
    "delete first abbreviation",
    premise_root,
    cell(RuleImage.And_I),
    click_in_view(
      popped,
      ~button=menu_item(~label="⊃-I", ~tooltip="Delete Abbr"),
    ),
  );
  lands(
    "delete last tree",
    premise_root,
    cell(RuleImage.Implies_I),
    click_in_view(
      popped,
      ~button=menu_item(~label="∧-I", ~tooltip="Delete Abbr"),
    ),
  );
  let three =
    eds
    |> Web.DerivationExercise.add_abbr(~index=0)
    |> Web.DerivationExercise.add_abbr(~index=2);
  lands(
    "pop from the middle tree",
    Trees(1, Value),
    cell(RuleImage.Implies_I),
    click_in_view(
      three,
      ~button=menu_item(~label="⊃-I", ~tooltip="Pop out to Abbr"),
    ),
  );
  lands(
    "delete the middle tree",
    Trees(1, Value),
    created,
    click_in_view(
      three,
      ~button=menu_item(~label="∧-I", ~tooltip="Delete Abbr"),
    ),
  );
  lands(
    "add abbr selects the new abbr",
    premise_root,
    created,
    click_in_view(eds, ~button=add_abbr_button(~index=0)),
  );
};

let missing_reference_has_no_pop = () => {
  let missing =
    tagged_eds()
    |> Web.DerivationExercise.pop_premise(~pos=premise_leaf)
    |> Web.DerivationExercise.del_premise(~pos=premise_root);
  let (nodes, _) = premise_view(missing);
  let menu =
    cell_label(nodes, ~label="•")
    |> children_with(~cls="dropdown")
    |> only("dropdown");
  check(
    bool,
    "no deduction to pop",
    false,
    String.is_substring(H.inner_text(menu), ~substring="Pop out to Abbr"),
  );
};

let delete_only_root_selects_setup = () => {
  let (eds, pos) =
    click_in_view(
      tagged_eds(),
      ~button=menu_item(~label="∧-I", ~tooltip="Delete Abbr"),
    );
  check(int, "no roots", 0, List.length(eds.trees));
  check(
    string,
    "selected Setup",
    Web.DerivationExercise.show_pos(Setup),
    Web.DerivationExercise.show_pos(pos),
  );
};

let tests = (
  "Derivation",
  [
    test_case(
      "missing reference cannot be popped",
      `Quick,
      missing_reference_has_no_pop,
    ),
    test_case(
      "delete only root selects Setup",
      `Quick,
      delete_only_root_selects_setup,
    ),
    test_case(
      "side conditions read only bound variables",
      `Quick,
      test_side_conditions_are_bound,
    ),
    test_case("S_LetPair_GT", `Quick, test_gradual_let_pair),
    /* syntax */
    test_case(
      "every rule is in a rule set",
      `Quick,
      test_rule_images_available,
    ),
    test_case("parse Truth", `Quick, test_parse_truth),
    test_case("parse Falsity", `Quick, test_parse_falsity),
    test_case("parse Var (capitalized)", `Quick, test_parse_var),
    test_case("parse A /\\ B", `Quick, test_parse_and),
    test_case("parse A \\/ B", `Quick, test_parse_or),
    test_case("parse A ==> B", `Quick, test_parse_impl),
    test_case(
      "parse /\\ binds tighter than \\/",
      `Quick,
      test_parse_and_or_precedence,
    ),
    test_case(
      "parse \\/ binds tighter than ==>",
      `Quick,
      test_parse_or_impl_precedence,
    ),
    test_case("parse ! as Impl(_, Falsity)", `Quick, test_parse_not_sugar),
    test_case("parse |- as Entail", `Quick, test_parse_entail),
    test_case("parse [A, B] as Ctx", `Quick, test_parse_ctx_literal),
    test_case("parse [] as empty Ctx", `Quick, test_parse_empty_ctx),
    test_case("a quotation keeps its single dollar", `Quick, () =>
      check(
        string,
        "printed",
        "of_jdmt $a end",
        print_drv(parse_prop("$a")),
      )
    ),
    test_case("parse large numbers", `Quick, test_parse_large_numbers),
    /* abbreviations */
    test_case(
      "Printed abbreviations keep their sort",
      `Quick,
      test_printed_quote_sort,
    ),
    test_case("parse $a as Quote", `Quick, test_parse_dollar_var_is_quote),
    test_case(
      "parse $foo (longer name) as Quote",
      `Quick,
      test_parse_dollar_longer_name,
    ),
    test_case(
      "parse plain a as Var (not Quote)",
      `Quick,
      test_parse_plain_var_is_not_quote,
    ),
    test_case(
      "parse $a /\\ $b without spaces around $",
      `Quick,
      test_parse_dollar_in_conjunction,
    ),
    test_case(
      "The co_ctx of a quotation has what it quotes, in all sorts",
      `Quick,
      test_quoted_vars,
    ),
    /* rule verification */
    test_case(
      "a wrong conclusion or number of premises names the chosen rule",
      `Quick,
      () => {
        let truth = d_entail(d_ctx([]), d_truth);
        mismatch_feedback(
          Truth_I,
          d_entail(d_ctx([]), d_var("A")),
          [],
          "Truth here. You wrote A",
          "Check the rule or the conclusion",
        );
        mismatch_feedback(
          Truth_I,
          truth,
          [truth],
          "0 premises",
          "Check the rule or the premises",
        );
      },
    ),
    test_case("Truth_I correct", `Quick, test_truth_i_correct),
    test_case("Truth_I wrong conclusion", `Quick, test_truth_i_wrong_concl),
    test_case("Truth_I extra premise", `Quick, test_truth_i_extra_premise),
    test_case("Assumption [A] |- A", `Quick, test_assumption_single),
    test_case("Assumption [A, B] |- B", `Quick, test_assumption_picks_member),
    test_case("Assumption [] |- A fails", `Quick, test_assumption_empty_ctx),
    test_case(
      "Assumption [B] |- A fails",
      `Quick,
      test_assumption_not_in_ctx,
    ),
    test_case("And_I correct", `Quick, test_and_i_correct),
    test_case("And_I missing premise", `Quick, test_and_i_missing_premise),
    test_case("And_I wrong connective", `Quick, test_and_i_wrong_connective),
    test_case("And_I mismatched contexts", `Quick, test_and_i_mismatched_ctx),
    test_case("And_E_L correct", `Quick, test_and_e_l_correct),
    test_case("And_E_L wrong side", `Quick, test_and_e_l_takes_right),
    test_case("And_E_R correct", `Quick, test_and_e_r_correct),
    test_case("Or_I_L correct", `Quick, test_or_i_l_correct),
    test_case("Or_I_L wrong side", `Quick, test_or_i_l_wrong_side),
    test_case("Or_I_R correct", `Quick, test_or_i_r_correct),
    test_case("Implies_I correct", `Quick, test_implies_i_correct),
    test_case(
      "Implies_I ctx not extended",
      `Quick,
      test_implies_i_context_not_extended,
    ),
    test_case("Implies_E (modus ponens)", `Quick, test_implies_e_correct),
    test_case("Falsity_E correct", `Quick, test_falsity_e_correct),
    test_case("E_Times is exact", `Quick, test_times_is_exact),
    test_case("E_Lt_T on large numbers", `Quick, test_compare_large_numbers),
    test_case("E_Eq_T checks its numbers", `Quick, test_equal_numbers),
    test_case("the other number rules", `Quick, test_number_rules),
    /* rule_set membership */
    test_case(
      "PropositionalLogic rule_set membership",
      `Quick,
      test_propositional_rule_set_only_includes_prop_logic,
    ),
    /* exercise manipulations */
    test_case(
      "premise-edit buttons select the affected cell",
      `Quick,
      test_premise_edit_buttons_select,
    ),
    test_case("blank_spec defaults", `Quick, test_blank_spec_defaults),
    test_case("add_abbr grows trees", `Quick, test_add_abbr_grows_trees),
    test_case("del_abbr shrinks trees", `Quick, test_del_abbr_shrinks_trees),
    test_case(
      "add_abbr shifts existing refs",
      `Quick,
      test_add_abbr_shifts_references,
    ),
    test_case(
      "push_premise gives the inlined copy fresh ids",
      `Quick,
      test_push_premise_fresh_ids,
    ),
    test_case(
      "stitch_term memo is bounded",
      `Quick,
      test_stitch_term_memo_bounded,
    ),
    test_case(
      "edit updates the cell model (#3025)",
      `Quick,
      test_edit_updates_cell_model,
    ),
    test_case(
      "edit preserves the cell's statics (#3025)",
      `Quick,
      test_edit_preserves_cell_statics,
    ),
    test_case(
      "read-only cells take only evaluation results (#3025)",
      `Quick,
      test_read_only_result_action,
    ),
    test_case(
      "RefreshStatics forces a statics run (#3025)",
      `Quick,
      test_refresh_statics_forces,
    ),
    test_case(
      "editing a missing cell is dropped quietly (#3121 + #3129)",
      `Quick,
      test_edit_missing_cell_dropped,
    ),
    test_case(
      "Scratch Drv slide refreshes statics and status after RefreshStatics",
      `Quick,
      test_scratch_drv_refresh_statics,
    ),
  ]
  @ prop_refresh_ids,
);
