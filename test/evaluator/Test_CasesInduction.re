open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Test_ProofMap.Harness;
open Poly;

/* The two splits. `cases e` gives each case the case equation
 * `e == pat` and no inductive hypothesis. `induction e` gives each case
 * its inductive hypotheses and no case equation, a computed `e` is first
 * generalized, and the facts that mention `e` are out of scope in its
 * cases. Nothing gives both: an inductive hypothesis kept beside a fact
 * tying the case to the scrutinee's actual value would prove too much. */

let tl = "let tl = fun xs -> case xs | [] => [] | _ :: t => t end in ";

/* The bodies of the root split's cases. */
let case_bodies = (proof: Proof.t): list(Proof.t) => {
  let rec split = (p: Proof.t) =>
    switch (p.term) {
    | Cases(_, cases)
    | Induction(_, cases) => List.map(~f=snd, cases)
    | Assume(_, _, body)
    | Forall(_, body) => split(body)
    | Have(_, _, sub, _) => split(sub)
    | _ => Alcotest.fail("no split at the root")
    };
  split(proof);
};

/* Printed without spaces, which the printer places loosely. */
let printed = (e: Exp.t): string =>
  print_exp(e) |> String.split(~on=' ') |> String.concat(~sep="");

/* The facts in scope in a case body, by name, with their statements. */
let facts = (pm: ProofMap.t, body: Proof.t): list((string, string)) =>
  switch (ProofMap.lookup(Proof.rep_id(body), pm)) {
  | Some({ctx, _}) =>
    SemanticCtx.facts(ctx)
    |> List.map(~f=((name, _, fact)) =>
         (name, printed(shown(pm, Proof.rep_id(body), fact)))
       )
  | None => Alcotest.fail("no scope recorded for the case")
  };

let check_goal = (msg, expected, pm, body) =>
  check(
    string,
    msg,
    expected,
    printed(shown(pm, Proof.rep_id(body), incoming_of(pm, body))),
  );

let check_fact = (msg, ~name, expected, pm, body) =>
  check(
    option(string),
    msg,
    expected,
    List.Assoc.find(facts(pm, body), name, ~equal=String.equal),
  );

let both_cases = (src: string): (ProofMap.t, Proof.t, Proof.t) => {
  let (pm, proof) = run(src);
  switch (case_bodies(proof)) {
  | [nil, cons] => (pm, nil, cons)
  | _ => Alcotest.fail("expected two cases")
  };
};

let test_induction_has_no_case_equation = () => {
  let (pm, nil, cons) =
    both_cases(
      "theorem t = forall xs: [Int] -> xs == xs proof induction xs | [] => ? | y :: rest => ? end in t",
    );
  check_fact("no case equation for []", ~name="case_eq", None, pm, nil);
  check_fact("no case equation for ::", ~name="case_eq", None, pm, cons);
  check_fact(
    "the inductive hypothesis",
    ~name="ih_rest",
    Some("rest==rest"),
    pm,
    cons,
  );
};

let test_cases_has_no_inductive_hypothesis = () => {
  let (pm, _, cons) =
    both_cases(
      "theorem t = forall xs: [Int] -> xs == xs proof cases xs | [] => ? | y :: rest => ? end in t",
    );
  check_fact(
    "the case equation",
    ~name="case_eq",
    Some("xs==y::rest"),
    pm,
    cons,
  );
  check_fact("no inductive hypothesis", ~name="ih_rest", None, pm, cons);
};

/* With `xs == [1]` in scope beside the unconditional `ih_rest`, the cons
 * case could prove anything about `xs`. */
let test_induction_hides_facts_about_a_variable = () => {
  let src = "theorem t = forall xs: [Int] -> forall n: Int -> n == 1 ==> xs == [1] ==> xs == xs proof assume hn = n == 1 => assume h = xs == [1] => induction xs | [] => ? | y :: rest => ? end in t";
  let (pm, nil, cons) = both_cases(src);
  check_fact("the fact about xs is out of scope", ~name="h", None, pm, nil);
  check_fact("the fact about xs is out of scope", ~name="h", None, pm, cons);
  check_fact(
    "a fact that doesn't mention xs stays",
    ~name="hn",
    Some("n==1"),
    pm,
    cons,
  );
};

let test_cases_keeps_facts_about_a_variable = () => {
  let (pm, _, cons) =
    both_cases(
      "theorem t = forall xs: [Int] -> xs == [1] ==> xs == xs proof assume h = xs == [1] => cases xs | [] => ? | y :: rest => ? end in t",
    );
  check_fact(
    "the fact about xs stays",
    ~name="h",
    Some("xs==[1]"),
    pm,
    cons,
  );
};

/* Induction on a computed value is induction on a fresh variable in its
 * place. The cases' goals and hypotheses have the pattern in place of
 * `tl(xs)`, and nothing in scope says what `tl(xs)` is. */
let test_induction_generalizes_a_computed_scrutinee = () => {
  let (pm, nil, cons) =
    both_cases(
      tl
      ++ "theorem t = forall xs: [Int] -> tl(xs) == [] ==> tl(xs) == tl(xs) proof assume h = tl(xs) == [] => induction tl(xs) | [] => ? | y :: rest => ? end in t",
    );
  check_goal("the [] case's goal", "[]==[]", pm, nil);
  check_goal("the :: case's goal", "y::rest==y::rest", pm, cons);
  check_fact(
    "the inductive hypothesis",
    ~name="ih_rest",
    Some("rest==rest"),
    pm,
    cons,
  );
  check_fact("no case equation", ~name="case_eq", None, pm, nil);
  check_fact(
    "the fact about tl(xs) is out of scope",
    ~name="h",
    None,
    pm,
    nil,
  );
};

let test_cases_on_a_computed_scrutinee = () => {
  let (pm, _, cons) =
    both_cases(
      tl
      ++ "theorem t = forall xs: [Int] -> tl(xs) == [] ==> tl(xs) == tl(xs) proof assume h = tl(xs) == [] => cases tl(xs) | [] => ? | y :: rest => ? end in t",
    );
  check_fact(
    "the case equation",
    ~name="case_eq",
    Some("tl(xs)==y::rest"),
    pm,
    cons,
  );
  check_fact("no inductive hypothesis", ~name="ih_rest", None, pm, cons);
  check_fact(
    "the fact about tl(xs) stays",
    ~name="h",
    Some("tl(xs)==[]"),
    pm,
    cons,
  );
};

/* Induction on `[1]` gives the `::` case `ih_t: false`, the goal itself.
 * Sound only because the `[]` case has no case equation `[1] == []` to
 * close it with, so it stays open. */
let test_induction_on_a_literal_proves_nothing = () => {
  let (pm, proof) =
    run_named(
      "bad",
      "theorem bad = false proof induction [1] | [] => rewrite case_eq end | h :: t => rewrite ih_t end end in bad",
    );
  check(
    bool,
    "the [] case can't cite a case equation",
    true,
    has_mark_kind(
      pm,
      proof,
      fun
      | ProofMark.UnknownEquality("case_eq") => true
      | _ => false,
    ),
  );
  check(
    bool,
    "not proven",
    false,
    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
  );
};

/* A split's cases have to cover its scrutinee's type, so a split with
 * none is not exhaustive, unless the type has no values, where it proves
 * its goal. */
let empty_split = (src: string) => {
  let (pm, proof) = run(src);
  (
    ProofMap.marks_of(Proof.rep_id(proof), pm),
    ProofMap.full_status_of_proof(pm, proof),
  );
};

let test_empty_split_is_not_exhaustive = () =>
  List.iter(
    ~f=
      src =>
        check(
          bool,
          src,
          true,
          switch (empty_split(src)) {
          | ([ProofMark.InductionNotExhaustive], _) => true
          | _ => false
          },
        ),
    [
      "theorem t = forall b: Bool -> b == b proof cases b end in t",
      "theorem t = forall xs: [Int] -> xs == xs proof induction xs end in t",
    ],
  );

/* A split with no cases whose scrutinee isn't a variable. With no `|`
 * tiles, the split's child is the scrutinee alone, whose ids the split
 * used to adopt, so its info overwrote the scrutinee's type and the
 * scrutinee read as untyped. Its type is known (`[]` is a list, of
 * unknown element type), so it is not exhaustive, not untyped. */
let test_empty_split_on_computed_scrutinee = () => {
  let rec split = (p: Proof.t) =>
    switch (p.term) {
    | Cases(_)
    | Induction(_) => p
    | Seq(_, next)
    | Forall(_, next) => split(next)
    | _ => Alcotest.fail("no split")
    };
  List.iter(
    ~f=
      src => {
        let (pm, proof) = run(src);
        check(
          bool,
          src,
          true,
          ProofMap.marks_of(Proof.rep_id(split(proof)), pm)
          == [ProofMark.InductionNotExhaustive],
        );
      },
    [
      "theorem t = forall n: Int -> n > 0 || true proof cases n > 0 end in t",
      "let sign = fun n -> if n > 0 then 1 else 0 in theorem t = forall n: Int -> sign(n) <= 1 proof at sign(n) do step end; cases n > 0 end in t",
      "theorem t = [] == [] proof induction [] end in t",
    ],
  );
};

let test_empty_split_on_void_proves = () => {
  let (marks, status) =
    empty_split("theorem t = forall v: Void -> false proof cases v end in t");
  check(bool, "no marks", true, marks == []);
  check(bool, "proven", true, status == ProofMap.Proven);
};

/* A case pattern in parens or with an ascription is the scrutinee in
 * the case, not a strict part of it, so it is not one of its own
 * inductive hypotheses: that hypothesis would be the case's goal. */
let wrapped_case = (pat: string) => {
  let src =
    "theorem t = forall xs: [Int] -> xs == [] proof induction xs | [] => rewrite refl end | "
    ++ pat
    ++ " => at y :: t do rewrite ih end end; rewrite refl end end in t";
  let (pm, proof) = run(src);
  let hypotheses =
    switch (case_bodies(proof)) {
    | [_, cons] =>
      facts(pm, cons)
      |> List.map(~f=fst)
      |> List.filter(~f=name => String.is_prefix(name, ~prefix="ih"))
    | _ => Alcotest.fail("expected two cases")
    };
  (ProofMap.full_status_of_proof(pm, proof), hypotheses);
};

let test_wrapped_case_is_not_its_own_hypothesis = (pat, ()) => {
  let (status, hypotheses) = wrapped_case(pat);
  check(bool, "not proven", false, status == ProofMap.Proven);
  check(list(string), "the hypotheses", ["ih_t"], hypotheses);
};

/* Inside a `have`, whose statement's binders are introduced by an
 * explicit `forall l =>`, an induction case gets its inductive
 * hypotheses as in a theorem, where the statement's binders are
 * introduced on their own: in the checker's scope, and in the statics',
 * so that citing `ih_u` resolves. */
let test_induction_in_have_has_hypotheses = () => {
  let src = "theorem t = true proof have h = forall l: [Int] -> forall a: Int -> l == l proof forall l => forall a => induction l | [] => ? | z :: u => ? end => ? in t";
  let exp = parse_exp(src);
  let (state, statics, elab) = eval_with_proof(exp);
  let pm = EvaluatorState.get_proof_map(state);
  let cons =
    switch (case_bodies(proof_of(elab))) {
    | [_, cons] => cons
    | _ => Alcotest.fail("expected two cases")
    };
  check_fact(
    "the inductive hypothesis",
    ~name="ih_u",
    Some("u==u"),
    pm,
    cons,
  );
  let in_statics =
    switch (Statics.Map.lookup(Proof.rep_id(cons), statics)) {
    | Some(Info.InfoProof({ctx, _})) =>
      Option.is_some(Ctx.lookup_theorem(ctx, "ih_u"))
    | _ => Alcotest.fail("no statics recorded for the case")
    };
  check(bool, "the statics have ih_u in scope", true, in_statics);
};

/* The reported proof: citing `ih_u` inside the `have` is not refused. */
let test_have_cites_its_inductive_hypothesis = () => {
  let src = "let rev = fun xs -> case xs | [] => [] | y :: t => rev(t) @ [y] end in theorem t = true proof have snoc = forall l: [Int] -> forall a: Int -> rev(l @ [a]) == a :: rev(l) proof forall l => forall a => induction l | [] => ? | z :: u => at z :: u @ [a] do rewrite cons_app end end; at rev(z :: (u @ [a])) do step end; at rev(u @ [a]) do rewrite ih_u end end; ? end => ? in t";
  let (pm, proof) = run(src);
  check_mark_free("the steps citing ih_u", pm, proof);
};

let tests = (
  "CasesInduction",
  [
    test_case(
      "a split with no cases is not exhaustive",
      `Quick,
      test_empty_split_is_not_exhaustive,
    ),
    test_case(
      "a split with no cases on a computed scrutinee is typed",
      `Quick,
      test_empty_split_on_computed_scrutinee,
    ),
    test_case(
      "a split with no cases on Void proves its goal",
      `Quick,
      test_empty_split_on_void_proves,
    ),
    test_case(
      "an induction case has no case equation",
      `Quick,
      test_induction_has_no_case_equation,
    ),
    test_case(
      "a cases case has no inductive hypothesis",
      `Quick,
      test_cases_has_no_inductive_hypothesis,
    ),
    test_case(
      "an induction case doesn't see facts about its scrutinee",
      `Quick,
      test_induction_hides_facts_about_a_variable,
    ),
    test_case(
      "a cases case keeps facts about its scrutinee",
      `Quick,
      test_cases_keeps_facts_about_a_variable,
    ),
    test_case(
      "induction generalizes a computed scrutinee",
      `Quick,
      test_induction_generalizes_a_computed_scrutinee,
    ),
    test_case(
      "cases on a computed scrutinee",
      `Quick,
      test_cases_on_a_computed_scrutinee,
    ),
    test_case(
      "induction on a literal proves nothing",
      `Quick,
      test_induction_on_a_literal_proves_nothing,
    ),
    test_case(
      "a case pattern in parens is not its own hypothesis",
      `Quick,
      test_wrapped_case_is_not_its_own_hypothesis("(y :: t)"),
    ),
    test_case(
      "an ascribed case pattern is not its own hypothesis",
      `Quick,
      test_wrapped_case_is_not_its_own_hypothesis("(y :: t : [Int])"),
    ),
    test_case(
      "a case pattern in two wrappers keeps its inner hypotheses",
      `Quick,
      test_wrapped_case_is_not_its_own_hypothesis("((y :: t))"),
    ),
    test_case(
      "an induction inside a have has its inductive hypotheses",
      `Quick,
      test_induction_in_have_has_hypotheses,
    ),
    test_case(
      "an induction inside a have can cite its hypothesis",
      `Quick,
      test_have_cites_its_inductive_hypothesis,
    ),
  ],
);
