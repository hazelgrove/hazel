open Alcotest;
open Language;
open Test_ProofMap.Harness;

/* Hypothesis naming: fixed names and shadowing, named forms, `alias`.
 *
 * The rules under test:
 *
 *   1. Every auto-installed fact takes its base name (`case_eq`,
 *      `ih_<var>`, `have`) with no freshening, and an `assume` takes the
 *      name it is given, so a second introduction of a name in an inner
 *      scope shadows the first (`SemanticCtx.add_hypothesis`).
 *   2. Citation resolves innermost first, because `Ctx.extend` prepends
 *      and `Ctx.lookup_theorem` takes the first match. Citing a shadowed
 *      name is not an error: it denotes the nearest enclosing
 *      introduction.
 *   3. `cases <e> as <h>` names the split's case equation in every
 *      case, and `assume <h> = <e>` names the assumption, so with
 *      distinct names a deep leaf can still cite an outer introduction.
 *   4. `alias <h> = <fact> => ...` binds an already-known fact to a
 *      second name: the way to reach a fact that has already been
 *      shadowed. */

let marks_of = (pm, proof): list(ProofMark.t) =>
  switch (find_marked_sub(pm, proof)) {
  | None => []
  | Some((_, marks)) => marks
  };

let check_has_unknown_equality = (msg, name, pm, proof) =>
  if (!
        has_mark_kind(
          pm,
          proof,
          fun
          | ProofMark.UnknownEquality(n) => String.equal(n, name)
          | _ => false,
        )) {
    Alcotest.fail(
      msg
      ++ ": expected UnknownEquality(\""
      ++ name
      ++ "\"), got "
      ++ String.concat(
           ~sep="; ",
           List.map(~f=ProofMark.show, marks_of(pm, proof)),
         ),
    );
  };

/* Which fact did a name resolve to?
 *
 * `revert <name> => ?` resolves the name through `cited_fact` and moves
 * that proposition into the body's goal as an antecedent (`F ==> G`), so
 * the body's goal shows what the name denoted. That is sharper than
 * checking for marks, since an unrelated rewrite failure is a mark too. */
let rec find_revert = (p: Proof.t): option(Proof.t) =>
  switch (p.term) {
  | Revert(_, _, _) => Some(p)
  | Seq(a, b) =>
    switch (find_revert(a)) {
    | Some(_) as r => r
    | None => find_revert(b)
    }
  | Parens(b)
  | Forall(_, b)
  | Assume(_, _, b)
  | Alias(_, _, b)
  | Generalize(_, b)
  | Witness(_, b)
  | Obtain(_, _, _, b) => find_revert(b)
  | Have(_, _, sub, b) =>
    switch (find_revert(sub)) {
    | Some(_) as r => r
    | None => find_revert(b)
    }
  | Cases(_, cases)
  | Induction(_, cases) =>
    List.find_map(~f=((_, b)) => find_revert(b), cases)
  | EmptyHole
  | Invalid(_)
  | MultiHole(_)
  | AxiomStep(_)
  | AlgebriteStep(_)
  | EvalStep
  | Evaluate => None
  | Focus({body, _}) => find_revert(body)
  };

/* The antecedent a `revert <name>` moved into the goal, as printed text,
   read off the body's incoming goal `F ==> G`. (The revert node's own
   outgoing is its body's, which for a `?` body is the goal passed
   through.) */
let reverted_antecedent = (pm: ProofMap.t, proof: Proof.t): string =>
  switch (find_revert(proof)) {
  | None => Alcotest.fail("no revert node in the proof")
  | Some({term: Revert(_, _, body), _}) =>
    switch (ProofMap.lookup(Proof.rep_id(body), pm)) {
    | Some({incoming: Some(g), _}) => print_exp(g)
    | _ => Alcotest.fail("the revert's body has no incoming goal")
    }
  | Some(_) => Alcotest.fail("find_revert returned a non-revert node")
  };

let check_resolves_to = (msg, ~name_denotes: string, pm, proof) => {
  let got = reverted_antecedent(pm, proof);
  if (!contains(got, name_denotes)) {
    Alcotest.fail(
      msg
      ++ ": expected the cited name to denote `"
      ++ name_denotes
      ++ "`, but the reverted goal is: "
      ++ got,
    );
  };
};

/* --- 1. innermost wins (`Ctx.lookup_theorem`) ------------------------- */

/* Two nested `assume`s, both named `h`. Reverting the name shows that
 * it denotes the inner one. */
let nested_assume_src =
  "theorem t = forall x: Int -> forall y: Int -> x == 1 ==> y == 2 ==> x == x proof "
  ++ "assume h = x == 1 => assume h = y == 2 => revert h => ? in t";

let test_shadowed_name_resolves_innermost = () => {
  let (pm, proof) = run(nested_assume_src);
  check_resolves_to(
    "the shadowed name `h` must resolve to the INNER assumption",
    ~name_denotes="y == 2",
    pm,
    proof,
  );
};

/* The same claim on the other lookup path. `revert` resolves a name
 * through `SemanticCtx`/`Ctx.lookup_theorem`; an axiom step resolves it
 * through `ProofCtx.lookup_rule` over `ProofCtx.of_theorem_ctx`. Both
 * have to agree, or a name would mean one thing to `revert` and another
 * to `rewrite`. Here the two candidate facts have different left-hand
 * sides, so only the innermost reading can rewrite the target `m`. */
let test_axiom_step_also_resolves_innermost = () => {
  let (pm, proof) =
    run(
      "theorem t = forall n: Int -> forall m: Int -> n == 1 ==> m == 2 ==> m == m proof "
      ++ "assume h = n == 1 => assume h = m == 2 => at m do rewrite h end end; ? in t",
    );
  check_mark_free(
    "an axiom step citing a shadowed name must resolve to the INNER fact, "
    ++ "exactly as revert does",
    pm,
    proof,
  );
};

/* --- 2. `assume <h> = ...`: naming at introduction ------------------ */

/* With the inner assumption under a name of its own, the outer one
 * stays citable under its name. */
let test_named_assume_leaves_outer_citable = () => {
  let (pm, proof) =
    run(
      "theorem t = forall x: Int -> forall y: Int -> x == 1 ==> y == 2 ==> x == x proof "
      ++ "assume hx = x == 1 => assume hy = y == 2 => revert hx => ? in t",
    );
  check_resolves_to(
    "a distinct inner name leaves the outer assumption citable",
    ~name_denotes="x == 1",
    pm,
    proof,
  );
};

let test_assume_name_denotes_its_own_fact = () => {
  let (pm, proof) =
    run(
      "theorem t = forall x: Int -> forall y: Int -> x == 1 ==> y == 2 ==> x == x proof "
      ++ "assume hx = x == 1 => assume hy = y == 2 => revert hy => ? in t",
    );
  check_resolves_to(
    "an assume's name denotes the assumption it was attached to",
    ~name_denotes="y == 2",
    pm,
    proof,
  );
};

/* --- 3. an aliased `case_eq` cited from a deep leaf ---------------- */

/* Two nested splits, each `true` case starting with the steps it is
 * given. Unaliased, the inner split's `case_eq` shadows the outer one, so
 * at depth the name denotes the inner equation. */
let two_splits = (outer: string, inner: string, cite: string): string =>
  "theorem t = forall n: Int -> forall m: Int -> n == n proof "
  ++ "cases n > 0 | true => "
  ++ outer
  ++ "cases m > 0 | true => "
  ++ inner
  ++ "revert "
  ++ cite
  ++ " => ? | false => ? end | false => ? end in t";

let test_bare_case_eq_at_depth_is_the_inner_one = () => {
  let (pm, proof) = run(two_splits("", "", "case_eq"));
  check_resolves_to(
    "at depth the bare `case_eq` is the INNER split's equation",
    ~name_denotes="m > 0",
    pm,
    proof,
  );
};

/* Aliased, the outer split's equation is citable from the deep leaf, as
 * in Test_Milestone_STLC's `progress`. */
let test_aliased_split_cited_from_deep_leaf = () => {
  let (pm, proof) = run(two_splits("alias hn = case_eq => ", "", "hn"));
  check_resolves_to(
    "an aliased outer equation is citable inside a nested split",
    ~name_denotes="n > 0",
    pm,
    proof,
  );
  check_mark_free("citing an aliased outer equation is mark-free", pm, proof);
};

/* --- 4. duplicate names shadow too --------------------------------- */

/* Naming is not a uniqueness constraint. Two aliases may take the same
 * name; the inner one shadows the outer, exactly as the fixed names do. */
let test_duplicate_name_shadows = () => {
  let (pm, proof) =
    run(two_splits("alias h = case_eq => ", "alias h = case_eq => ", "h"));
  check_resolves_to(
    "a duplicate name shadows: it denotes the inner split",
    ~name_denotes="m > 0",
    pm,
    proof,
  );
};

/* --- 5. `alias`: naming a fact past a shadow ------------------------- */

/* The outer split is unnamed, so inside the inner split its `case_eq` is
 * shadowed. An `alias` taken in the outer scope, where the name still
 * resolves to it, carries it in under a name the inner split doesn't
 * take. */
let test_alias_keeps_outer_fact_past_a_shadow = () => {
  let (pm, proof) =
    run(
      "theorem t = forall n: Int -> forall m: Int -> n == n proof "
      ++ "cases n > 0 | true => alias hn = case_eq => "
      ++ "cases m > 0 | true => revert hn => ? "
      ++ "| false => ? end | false => ? end in t",
    );
  check_resolves_to(
    "an alias taken before the shadowing split keeps the outer fact",
    ~name_denotes="n > 0",
    pm,
    proof,
  );
  check_mark_free("alias is mark-free", pm, proof);
};

/* An alias resolves its fact the way `revert` does, so it also accepts
 * the proposition spelled out. That is the only way to reach a fact that
 * is already shadowed where the alias is written. */
let test_alias_by_spelled_out_proposition = () => {
  let (pm, proof) =
    run(
      "theorem t = forall x: Int -> forall y: Int -> x == 1 ==> y == 2 ==> x == x proof "
      ++ "assume h = x == 1 => assume h = y == 2 => alias hx = x == 1 => "
      ++ "revert hx => ? in t",
    );
  check_resolves_to(
    "alias resolves a spelled-out proposition, reaching a shadowed fact",
    ~name_denotes="x == 1",
    pm,
    proof,
  );
};

/* Aliasing something that is not in scope gets revert's mark, and the
 * body is checked against the unchanged goal. */
let test_alias_unknown_fact_marks = () => {
  let (pm, proof) =
    run(
      "theorem t = forall n: Int -> n == n proof "
      ++ "alias hn = n == 99 => at n == n do rewrite refl end end in t",
    );
  if (!
        has_mark_kind(
          pm,
          proof,
          fun
          | ProofMark.UnknownFactReverted => true
          | _ => false,
        )) {
    Alcotest.fail(
      "aliasing a fact that is not in scope should mark "
      ++ "UnknownFactReverted, got "
      ++ String.concat(
           ~sep="; ",
           List.map(~f=ProofMark.show, marks_of(pm, proof)),
         ),
    );
  };
};

/* An alias asserts nothing new, so it is obligation-free and
 * goal-preserving: a proof that closes without it closes with it. */
let test_alias_incurs_no_obligation = () => {
  let (pm, proof) =
    run(
      "theorem t = forall n: Int -> n == 1 ==> n == n proof "
      ++ "assume h = n == 1 => alias hn = h => "
      ++ "at n == n do rewrite refl end end in t",
    );
  check_mark_free("alias is mark-free and goal-preserving", pm, proof);
  /* Zero, not "one fewer": the `assume` here is an implication intro
     (the goal's antecedent is exactly what it assumes), which is
     obligation-free, and the alias adds nothing. */
  Alcotest.check(
    Alcotest.int,
    "alias incurs no obligation of its own",
    0,
    List.length(ProofMap.obligations_of_proof(pm, proof)),
  );
};

/* --- 6. names that were never introduced ---------------------------- */

let test_unknown_name_is_unknown_equality = () => {
  let (pm, proof) =
    run(
      "theorem t = forall n: Int -> n == n proof "
      ++ "cases n > 0 | true => rewrite hzz end; ? "
      ++ "| false => ? end in t",
    );
  check_has_unknown_equality(
    "citing a name that was never introduced",
    "hzz",
    pm,
    proof,
  );
};

/* A fact's name is scoped to the form that introduced it. */
/* A sub-pattern in parens or a projector is the same hypothesis as the
 * bare one, so it is named for its variable. */
let test_wrapped_sub_pattern_is_named_for_its_variable = () =>
  List.iter(
    ~f=
      pat_src => {
        let exp =
          Test_Evaluator_Prelude.parse_exp(
            "case (? : (rec t -> +Z+S(t))) | "
            ++ pat_src
            ++ " => 0 | _ => 1 end",
          );
        let statics = ProofStatics.of_info_map(fst(statics_and_elab(exp)));
        let pat =
          switch (exp.term) {
          | Match(_, [(p, _), ..._]) => p
          | _ => fail("expected a case expression: " ++ pat_src)
          };
        let t =
          switch (statics.typ(Pat.rep_id(pat))) {
          | Some(t) => t
          | None => fail("no type for pattern: " ++ pat_src)
          };
        check(
          list(string),
          pat_src,
          ["ih_n"],
          List.map(
            ~f=Induction.hypothesis_name,
            Induction.hypotheses(statics, t, pat),
          ),
        );
      },
    ["S(n)", "S((n))", "S(^^fold(n))"],
  );

let test_name_is_scoped_to_its_form = () => {
  let (pm, proof) =
    run(
      "theorem t = forall n: Int -> n == n proof "
      ++ "cases n > 0 | true => alias hn = case_eq => ? | false => ? end; "
      ++ "rewrite hn end in t",
    );
  check_has_unknown_equality(
    "a fact's name does not escape its form",
    "hn",
    pm,
    proof,
  );
};

let tests = (
  "HypothesisNaming",
  [
    test_case(
      "shadowed bare name resolves innermost",
      `Quick,
      test_shadowed_name_resolves_innermost,
    ),
    test_case(
      "rewrite steps resolve innermost too",
      `Quick,
      test_axiom_step_also_resolves_innermost,
    ),
    test_case(
      "a distinctly named assume leaves the outer one citable",
      `Quick,
      test_named_assume_leaves_outer_citable,
    ),
    test_case(
      "a fact's name denotes its own fact",
      `Quick,
      test_assume_name_denotes_its_own_fact,
    ),
    test_case(
      "bare case_eq at depth is the inner split's",
      `Quick,
      test_bare_case_eq_at_depth_is_the_inner_one,
    ),
    test_case(
      "aliased split cited from a deep leaf",
      `Quick,
      test_aliased_split_cited_from_deep_leaf,
    ),
    test_case("duplicate names shadow", `Quick, test_duplicate_name_shadows),
    test_case(
      "alias keeps an outer fact past a shadow",
      `Quick,
      test_alias_keeps_outer_fact_past_a_shadow,
    ),
    test_case(
      "alias resolves a spelled-out proposition",
      `Quick,
      test_alias_by_spelled_out_proposition,
    ),
    test_case(
      "alias of an unknown fact marks",
      `Quick,
      test_alias_unknown_fact_marks,
    ),
    test_case(
      "alias incurs no obligation",
      `Quick,
      test_alias_incurs_no_obligation,
    ),
    test_case(
      "a name never introduced is UnknownEquality",
      `Quick,
      test_unknown_name_is_unknown_equality,
    ),
    test_case(
      "a fact's name does not escape its form",
      `Quick,
      test_name_is_scoped_to_its_form,
    ),
    test_case(
      "a wrapped sub-pattern is named for its variable",
      `Quick,
      test_wrapped_sub_pattern_is_named_for_its_variable,
    ),
  ],
);
