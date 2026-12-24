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

/* ----------------------- E_Case_L: substitution under binders ----------------------- */

let d_num = (n: int): Drv.Exp.t => Drv.Exp.fresh(NumLit(Bigint.of_int(n)));
let d_injl = (e: Drv.Exp.t): Drv.Exp.t => Drv.Exp.fresh(InjL(e));
let d_injr = (e: Drv.Exp.t): Drv.Exp.t => Drv.Exp.fresh(InjR(e));
let d_eval = (e: Drv.Exp.t, v: Drv.Exp.t): Drv.Exp.t =>
  Drv.Exp.fresh(Eval(e, v));
let p_var = (x: string): Drv.Pat.t => IdTagged.fresh(Var(x): Drv.Pat.term);
/* `case e of L(x) -> e1 else R(y) -> e2`; case binders are always wrapped in
   InjL/InjR patterns, as RuleSpec.case builds them. */
let d_case = (e, x, e1, y, e2): Drv.Exp.t =>
  Drv.Exp.fresh(
    Case(
      e,
      IdTagged.fresh(InjL(p_var(x)): Drv.Pat.term),
      e1,
      IdTagged.fresh(InjR(p_var(y)): Drv.Pat.term),
      e2,
    ),
  );

/* case L(1) of L(x) -> (case L(2) of L(x) -> x else R(y) -> y)
              else R(y) -> y
   evaluates to 2: the inner case rebinds x, so substituting 1 for x in the
   outer branch leaves the inner branch alone. */
let test_e_case_l_inner_case_shadows = () => {
  let inner = d_case(d_injl(d_num(2)), "x", d_var("x"), "y", d_var("y"));
  check_correct(
    ~msg="E_Case_L: inner case rebinding x is not substituted into",
    E_Case_L,
    d_eval(
      d_case(d_injl(d_num(1)), "x", inner, "y", d_var("y")),
      d_num(2),
    ),
    [
      d_eval(d_injl(d_num(1)), d_injl(d_num(1))),
      d_eval(inner, d_num(2)),
    ],
  );
};

/* case R(1) of L(x) -> x
              else R(y) -> (case R(2) of L(x) -> x else R(y) -> y)
   evaluates to 2: the inner case rebinds y, so substituting 1 for y in the
   outer branch leaves the inner branch alone. */
let test_e_case_r_inner_case_shadows = () => {
  let inner = d_case(d_injr(d_num(2)), "x", d_var("x"), "y", d_var("y"));
  check_correct(
    ~msg="E_Case_R: inner case rebinding y is not substituted into",
    E_Case_R,
    d_eval(
      d_case(d_injr(d_num(1)), "x", d_var("x"), "y", inner),
      d_num(2),
    ),
    [
      d_eval(d_injr(d_num(1)), d_injr(d_num(1))),
      d_eval(inner, d_num(2)),
    ],
  );
};

/* The answer the old substitution produced: [1/x] pushed into the inner
   case, so the derivation claims the program evaluates to 1. */
let test_e_case_l_old_wrong_premise_rejected = () => {
  let inner = d_case(d_injl(d_num(2)), "x", d_var("x"), "y", d_var("y"));
  let wrongly_substituted =
    d_case(d_injl(d_num(2)), "x", d_num(1), "y", d_var("y"));
  check_incorrect(
    ~msg="E_Case_L: substituting into the inner case is rejected",
    E_Case_L,
    d_eval(
      d_case(d_injl(d_num(1)), "x", inner, "y", d_var("y")),
      d_num(1),
    ),
    [
      d_eval(d_injl(d_num(1)), d_injl(d_num(1))),
      d_eval(wrongly_substituted, d_num(1)),
    ],
  );
};

let test_subst_stops_at_case_binder = () => {
  let inner = d_case(d_injl(d_num(2)), "x", d_var("x"), "y", d_var("x"));
  /* [1/x] inner: the L branch rebinds x, the R branch does not. */
  let expected = d_case(d_injl(d_num(2)), "x", d_var("x"), "y", d_num(1));
  check(
    bool,
    "[1/x](case L(2) of L(x) -> x else R(y) -> x)",
    true,
    Drv.Exp.eq(
      Drv.Exp.subst(d_num(1), "x", inner),
      expected,
      ~skip_hole=false,
    ),
  );
};

let test_subst_stops_at_parenthesized_binder = () => {
  let f =
    Drv.Exp.fresh(
      Fun(IdTagged.fresh(Parens(p_var("x")): Drv.Pat.term), d_var("x")),
    );
  check(
    bool,
    "[1/x](fun (x) -> x) = fun (x) -> x",
    true,
    Drv.Exp.eq(Drv.Exp.subst(d_num(1), "x", f), f, ~skip_hole=false),
  );
};

let d_fun = (x, body) => Drv.Exp.fresh(Fun(p_var(x), body));
let d_pair = (a, b) => Drv.Exp.fresh(Pair(a, b));

let test_e_let_avoids_capture = () => {
  let value = d_fun("u", d_var("y"));
  let body = d_fun("y", d_var("x"));
  let e = Drv.Exp.fresh(Let(p_var("x"), value, body));
  let result = d_fun("y'", value);
  check_correct(
    ~msg="let x = (fun u -> y) in fun y -> x keeps y free",
    E_Let,
    d_eval(e, result),
    [d_eval(value, value), d_eval(result, result)],
  );
  let captured = d_fun("y", value);
  check_incorrect(
    ~msg="the captured result is rejected",
    E_Let,
    d_eval(e, captured),
    [d_eval(value, value), d_eval(captured, captured)],
  );
};

let test_subst_avoids_capture = () => {
  let subst = (~msg, body, expected) =>
    check(
      bool,
      msg,
      true,
      Drv.Exp.eq(
        Drv.Exp.subst(d_var("y"), "x", body),
        expected,
        ~skip_hole=false,
      ),
    );
  let pair = (x, y) => d_pair(d_var(x), d_var(y));
  let fix = (x, body) => Drv.Exp.fresh(Fix(p_var(x), body));
  subst(
    ~msg="fix renames its uses and avoids an existing inner binder",
    fix("y", d_fun("y'", pair("x", "y"))),
    fix("y''", d_fun("y'", pair("y", "y''"))),
  );
  let let_pair = (y, def, body) =>
    Drv.Exp.fresh(
      Let(
        IdTagged.fresh(Pair(p_var(y), p_var("z")): Drv.Pat.term),
        def,
        body,
      ),
    );
  subst(
    ~msg="a pair-let binds only in its body",
    let_pair("y", pair("x", "y"), pair("x", "y")),
    let_pair("y'", pair("y", "y"), pair("y", "y'")),
  );
  subst(
    ~msg="each case branch has its own scope",
    d_case(d_var("x"), "y", pair("y", "x"), "x", pair("x", "y")),
    d_case(d_var("y"), "y'", pair("y'", "y"), "x", pair("x", "y")),
  );
  subst(
    ~msg="only the branch with a free x needs renaming",
    d_case(d_var("x"), "y", d_var("y"), "y", pair("x", "y")),
    d_case(d_var("y"), "y", d_var("y"), "y'", pair("y", "y'")),
  );
  let closed = d_fun("y", d_var("y"));
  check(
    bool,
    "a bound name in the replacement cannot be captured",
    true,
    Drv.Exp.eq(
      Drv.Exp.subst(closed, "x", d_fun("y", d_var("x"))),
      d_fun("y", closed),
      ~skip_hole=false,
    ),
  );
};

/* ----------------------- glb on recursive types ----------------------- */

let t_fresh = (t: Drv.Typ.term): Drv.Typ.t => Drv.Typ.fresh(t);
let t_rec = (a: string, body: Drv.Typ.t): Drv.Typ.t =>
  t_fresh(Rec(IdTagged.fresh(Var(a): Drv.TPat.term), body));
let t_sum = (t1, t2) => t_fresh(Sum(t1, t2));
let t_var = a => t_fresh(Var(a));
let t_num = t_fresh(Num);
let t_hole = t_fresh(TypHole);

let check_glb = (~msg, t1, t2, expected) =>
  check(
    bool,
    msg,
    true,
    Drv.Typ.eq(Drv.Typ.glb(t1, t2), expected, ~skip_hole=false),
  );

let test_glb_rec_same_binder = () =>
  check_glb(
    ~msg="glb(rec a. a + ?, rec a. a + Num) = rec a. a + Num",
    t_rec("a", t_sum(t_var("a"), t_hole)),
    t_rec("a", t_sum(t_var("a"), t_num)),
    t_rec("a", t_sum(t_var("a"), t_num)),
  );

let test_glb_rec_different_binders = () =>
  check_glb(
    ~msg="glb(rec a. a + ?, rec b. b + Num) = rec c. c + Num",
    t_rec("a", t_sum(t_var("a"), t_hole)),
    t_rec("b", t_sum(t_var("b"), t_num)),
    t_rec("c", t_sum(t_var("c"), t_num)),
  );

/* The binder name of a [rec] type, if it is one with a variable binder. */
let rec_binder = (t: Drv.Typ.t): option(string) =>
  switch (Drv.Typ.term_of(t)) {
  | Rec({ term: Var(a), _ }, _) => Some(a)
  | Rec({ term: Hole(_) | Quote(_), _ }, _)
  | Hole(_)
  | Quote(_)
  | Var(_)
  | Parens(_)
  | Num
  | Bool
  | Arrow(_)
  | Prod(_)
  | Unit
  | Sum(_)
  | TypHole => None
  };

/* The result keeps the first binder's name when that cannot capture
   anything, rather than inventing a fresh one. */
let test_glb_rec_keeps_readable_binder = () => {
  let result =
    Drv.Typ.glb(
      t_rec("a", t_sum(t_var("a"), t_hole)),
      t_rec("b", t_sum(t_var("b"), t_num)),
    );
  check(
    option(string),
    "glb(rec a. a + ?, rec b. b + Num) binds a",
    Some("a"),
    rec_binder(result),
  );
  check(
    bool,
    "glb(rec a. a + ?, rec b. b + Num) = rec a. a + Num",
    true,
    Drv.Typ.eq(
      result,
      t_rec("a", t_sum(t_var("a"), t_num)),
      ~skip_hole=false,
    ),
  );
};

/* Keeping the first binder [a] would capture the free [a] in the second
   body, so a fresh name must be used: the result is rec c. c + a, not
   rec a. a + a. [eq] shares the renaming, so it is checked on the same
   pair. */
let test_glb_rec_avoids_capture = () => {
  let result =
    Drv.Typ.glb(
      t_rec("a", t_sum(t_var("a"), t_hole)),
      t_rec("b", t_sum(t_var("b"), t_var("a"))),
    );
  check(
    bool,
    "glb(rec a. a + ?, rec b. b + a) does not bind a",
    false,
    Option.equal(String.equal, rec_binder(result), Some("a")),
  );
  check(
    bool,
    "glb(rec a. a + ?, rec b. b + a) = rec c. c + a",
    true,
    Drv.Typ.eq(
      result,
      t_rec("c", t_sum(t_var("c"), t_var("a"))),
      ~skip_hole=false,
    ),
  );
  check(
    bool,
    "rec a. a + a != rec b. b + a",
    false,
    Drv.Typ.eq(
      t_rec("a", t_sum(t_var("a"), t_var("a"))),
      t_rec("b", t_sum(t_var("b"), t_var("a"))),
      ~skip_hole=false,
    ),
  );
};

/* [?] is the identity of glb, on either side. */
let test_glb_hole = () => {
  let types =
    Drv.Typ.[
      ("Num", t_num),
      ("Bool", fresh(Bool)),
      ("Unit", fresh(Unit)),
      ("a", t_var("a")),
      ("?", t_hole),
      ("Num -> Bool", fresh(Arrow(t_num, fresh(Bool)))),
      ("Num * ?", fresh(Prod(t_num, t_hole))),
      ("Num + Bool", t_sum(t_num, fresh(Bool))),
      ("rec a. a + ?", t_rec("a", t_sum(t_var("a"), t_hole))),
    ];
  List.iter(
    types,
    ~f=((name, t)) => {
      check_glb(~msg="glb(?, " ++ name ++ ")", t_hole, t, t);
      check_glb(~msg="glb(" ++ name ++ ", ?)", t, t_hole, t);
    },
  );
};

let test_glb_parens = () => {
  let parens = t => t_fresh(Parens(t));
  check_glb(~msg="glb((Num), Num) = Num", parens(t_num), t_num, t_num);
  check_glb(~msg="glb(Num, (?)) = Num", t_num, parens(t_hole), t_num);
  check_glb(
    ~msg="glb((?), (Num)) = Num",
    parens(t_hole),
    parens(t_num),
    t_num,
  );
  check_glb(
    ~msg="glb((Num), (Num)) = Num",
    parens(t_num),
    parens(t_num),
    t_num,
  );
  let arrow = t_in => t_fresh(Arrow(t_in, t_num));
  check_glb(
    ~msg="glb((Num) -> Num, (Num) -> Num) = Num -> Num",
    arrow(parens(t_num)),
    arrow(parens(t_num)),
    arrow(t_num),
  );
  check_glb(
    ~msg="glb((Num), (?)) = Num",
    parens(t_num),
    parens(t_hole),
    t_num,
  );
};

/* Parens are stripped before verification in the editor, but the checks
   still look through them. */
let test_e_let_parenthesized_binder = () => {
  let x_paren = IdTagged.fresh(Parens(p_var("x")): Drv.Pat.term);
  check_correct(
    ~msg="E_Let: let (x) = 1 in x evaluates to 1",
    E_Let,
    d_eval(Drv.Exp.fresh(Let(x_paren, d_num(1), d_var("x"))), d_num(1)),
    [d_eval(d_num(1), d_num(1)), d_eval(d_num(1), d_num(1))],
  );
};

let test_t_var_parenthesized_var = () => {
  let num = t_fresh(Num);
  check_correct(
    ~msg="T_Var: x : Num |- (x) : Num",
    T_Var,
    d_entail(
      d_ctx([Drv.Exp.fresh(HasType(d_var("x"), num))]),
      Drv.Exp.fresh(HasType(Drv.Exp.fresh(Parens(d_var("x"))), num)),
    ),
    [],
  );
};

let test_s_let_pair_gt = () => {
  let gamma = d_ctx([]);
  let syn = (ctx, e, t) => d_entail(ctx, Drv.Exp.fresh(Syn(e, t)));
  let binding = (x, t) => Drv.Exp.fresh(HasType(d_var(x), t));
  let t_bool = t_fresh(Bool);
  let product = t_fresh(Prod(t_num, t_bool));
  let gamma' =
    d_ctx(Drv.Exp.cons_ctx([binding("x", t_num)], binding("y", t_bool)));
  let pat = IdTagged.fresh(Pair(p_var("x"), p_var("y")): Drv.Pat.term);
  let def = d_pair(d_num(1), Drv.Exp.fresh(True));
  let body = d_var("y");
  let e = Drv.Exp.fresh(Let(pat, def, body));
  let prems = [
    syn(gamma, def, product),
    Drv.Exp.fresh(MatchedProd(product, product)),
    syn(gamma', body, t_bool),
  ];
  check_correct(
    ~msg="let (x, y) = (1, true) in y synthesizes Bool",
    S_LetPair_GT,
    syn(gamma, e, t_bool),
    prems,
  );
  check_incorrect(
    ~msg="the conclusion must agree with the body",
    S_LetPair_GT,
    syn(gamma, e, t_num),
    prems,
  );
};

/* S_If_GT (GradualALFA, which includes RecursiveALFA's rec types) types an
   if by the glb of its branch types. */
let test_s_if_gt_rec_branches = () => {
  let gamma = d_ctx([]);
  let ana = (e, t) => d_entail(gamma, Drv.Exp.fresh(Ana(e, t)));
  let syn = (e, t) => d_entail(gamma, Drv.Exp.fresh(Syn(e, t)));
  let (e, e1, e2) = (d_var("b"), d_var("u"), d_var("v"));
  check_correct(
    ~msg="S_If_GT with branch types rec a. a + ? and rec a. a + Num",
    S_If_GT,
    syn(
      Drv.Exp.fresh(If(e, e1, e2)),
      t_rec("a", t_sum(t_var("a"), t_num)),
    ),
    [
      ana(e, t_fresh(Bool)),
      syn(e1, t_rec("a", t_sum(t_var("a"), t_hole))),
      syn(e2, t_rec("a", t_sum(t_var("a"), t_num))),
    ],
  );
};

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
    M.Model.is_editable(~instructor_mode=false, pos, model),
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
                ~probe_all=false,
                ~targets=goal_cell.editor.statics.targets,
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

let tests = (
  "Derivation",
  [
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
    test_case("parse large numbers", `Quick, test_parse_large_numbers),
    /* abbreviations */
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
    /* rule verification */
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
    /* substitution under binders / glb on recursive types */
    test_case(
      "E_Case_L: inner case rebinding x",
      `Quick,
      test_e_case_l_inner_case_shadows,
    ),
    test_case(
      "E_Case_R: inner case rebinding y",
      `Quick,
      test_e_case_r_inner_case_shadows,
    ),
    test_case(
      "E_Case_L: old substitution into inner case rejected",
      `Quick,
      test_e_case_l_old_wrong_premise_rejected,
    ),
    test_case(
      "subst stops at case binder",
      `Quick,
      test_subst_stops_at_case_binder,
    ),
    test_case(
      "subst stops at parenthesized binder",
      `Quick,
      test_subst_stops_at_parenthesized_binder,
    ),
    test_case(
      "E_Let preserves free variables",
      `Quick,
      test_e_let_avoids_capture,
    ),
    test_case(
      "subst avoids capture under binders",
      `Quick,
      test_subst_avoids_capture,
    ),
    test_case("glb rec, same binder", `Quick, test_glb_rec_same_binder),
    test_case(
      "glb rec, different binders",
      `Quick,
      test_glb_rec_different_binders,
    ),
    test_case(
      "glb rec keeps a readable binder",
      `Quick,
      test_glb_rec_keeps_readable_binder,
    ),
    test_case("glb rec avoids capture", `Quick, test_glb_rec_avoids_capture),
    test_case("glb with ? is the other type", `Quick, test_glb_hole),
    test_case("glb looks through parens", `Quick, test_glb_parens),
    test_case(
      "E_Let with a parenthesized binder",
      `Quick,
      test_e_let_parenthesized_binder,
    ),
    test_case(
      "T_Var with a parenthesized variable",
      `Quick,
      test_t_var_parenthesized_var,
    ),
    test_case("S_LetPair_GT uses the body type", `Quick, test_s_let_pair_gt),
    test_case(
      "S_If_GT with rec branch types",
      `Quick,
      test_s_if_gt_rec_branches,
    ),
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
    test_case("blank_spec defaults", `Quick, test_blank_spec_defaults),
    test_case("add_abbr grows trees", `Quick, test_add_abbr_grows_trees),
    test_case("del_abbr shrinks trees", `Quick, test_del_abbr_shrinks_trees),
    test_case(
      "add_abbr shifts existing refs",
      `Quick,
      test_add_abbr_shifts_references,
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
  ],
);
