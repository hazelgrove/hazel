open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Poly;

module Status = Web.Obligations.Status;
module Exits = Web.Obligations.Exits;

/* A theorem's obligations as its header and side-condition circles show
 * them: the status, with its count of open conditions, the exits that
 * discharge a pending one, and the goals as written.
 *
 * Reuses the Test_ProofMap harness. */

let eval_with_proof = Test_ProofMap.eval_with_proof;
let proof_of = Test_ProofMap.proof_of;
let check_exp = Test_ProofMap.check_exp;

let run = Test_ProofMap.run;

let bool_check = (msg, expected, actual) =>
  Alcotest.check(Alcotest.bool, msg, expected, actual);

let int_check = (msg, expected, actual) =>
  Alcotest.check(Alcotest.int, msg, expected, actual);

let contains_substring = (haystack: string, needle: string): bool => {
  let hl = String.length(haystack);
  let nl = String.length(needle);
  let rec go = i =>
    i
    + nl <= hl
    && (String.sub(haystack, ~pos=i, ~len=nl) == needle || go(i + 1));
  nl == 0 || go(0);
};

let str_check = (msg, expected, actual) =>
  Alcotest.check(Alcotest.string, msg, expected, actual);

/* A sample program with two obligations in its proof, the premises of
 * its two `gt` steps:
 *
 *   z > 1   Pending    (open; nothing in scope covers it)
 *   2 > 1   Evaluated  (ground; closed evaluation)
 */
let gt = {|theorem gt = forall x: Int -> x > 1 ==> x + 0 == x proof assume h = x > 1 => at x + 0 do algebra x end end; at x == x do rewrite refl end end in
|};
let repro =
  gt
  ++ {|theorem t = forall z: Int -> z + 0 + (2 + 0) == z + 2
proof at z + 0 do rewrite gt end end; at 2 + 0 do rewrite gt end end; rewrite refl end
in t|};

/* --- status mapping ----------------------------------------------- */

/* The header's status: proven; proven relying on the unfinished theorems
 * a proof cites, which aren't counted as gaps; or incomplete, with a
 * count of its open conditions. Only proven scores. */
let test_status = () => {
  let status = src => {
    let (pm, proof) = Test_ProofMap.Harness.run_named("t", src);
    Status.(label(of_proof(pm, proof)));
  };
  str_check(
    "proven",
    "proven",
    status(
      {|theorem t = 1 == 1 proof at 1 == 1 do rewrite refl end end in t|},
    ),
  );
  str_check(
    "relying",
    "proven*",
    status(
      {|theorem lemma = forall n: Int -> n + 0 == n proof ? in theorem t = 2 + 0 == 2 proof at 2 + 0 do rewrite lemma end end; rewrite refl end in t|},
    ),
  );
  let (pm, proof) =
    Test_ProofMap.Harness.run_named(
      "t",
      {|theorem lemma = forall n: Int -> n + 0 == n proof ? in theorem t = 2 + 0 == 2 proof at 2 + 0 do rewrite lemma end end; rewrite refl end in t|},
    );
  bool_check(
    "relying names what it assumes",
    true,
    Status.of_proof(pm, proof) == Status.Relying(["lemma"]),
  );
  str_check("an open condition", "incomplete · 1 open", status(repro));
  str_check(
    "a hole",
    "incomplete",
    status({|theorem t = 1 + 1 == 2 proof ? in t|}),
  );
  let score = src =>
    Web.Theorems.Model.get_score(
      Test_StepperView.Fixture.mk(src).cell.theorems,
    );
  let score_t = Alcotest.(option(pair(float(0.), float(0.))));
  Alcotest.check(
    score_t,
    "an open condition scores 0, beside the proven gt",
    Some((1., 2.)),
    score(repro),
  );
  /* Both theorems count; neither is proven outright. */
  Alcotest.check(
    score_t,
    "relying on an unfinished lemma scores 0",
    Some((0., 2.)),
    score(
      {|theorem lemma = forall n: Int -> n + 0 == n proof ? in theorem t = 2 + 0 == 2 proof at 2 + 0 do rewrite lemma end end; rewrite refl end in t|},
    ),
  );
};

/* End to end: the repro theorem's goal reaches `true` but one obligation
 * is pending, so the chip is the ProvenModulo one, while the bool status
 * stays `Some(true)`. */
let test_repro_status_is_proven_modulo = () => {
  let (pm, proof) = Test_ProofMap.Harness.run_named("t", repro);
  switch (ProofMap.full_status_of_proof(pm, proof)) {
  | ProvenModulo(obs) =>
    int_check("exactly one pending", 1, List.length(obs))
  | Proven => Alcotest.fail("expected ProvenModulo, got Proven")
  | Incomplete => Alcotest.fail("expected ProvenModulo, got Incomplete")
  };
  Alcotest.check(
    Alcotest.option(bool),
    "bool status is untouched",
    Some(true),
    ProofMap.status_of_proof(pm, proof),
  );
};

/* A proof with no obligations at all is plain Proven; a hole is
 * Incomplete. */
let test_status_proven_and_incomplete = () => {
  let (pm, proof) =
    run({|theorem t = 1 == 1 proof at 1 == 1 do rewrite refl end end in t|});
  bool_check(
    "obligation-free proof is Proven",
    true,
    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
  );
  let (pm, proof) = run({|theorem t = 1 + 1 == 2 proof ? in t|});
  bool_check(
    "hole proof is Incomplete",
    true,
    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Incomplete,
  );
};

/* --- covering facts ------------------------------------------------- */

/* A Remote discharge recovers its covering fact from the obligation's own
 * recorded bindings: an open closed circle's justification names it. */
let test_remote_fact_is_the_covering_fact = () => {
  let (pm, proof) =
    Test_ProofMap.Harness.run_named(
      "t",
      gt
      ++ {|theorem t = forall y: Int -> y > 1 ==> y + 0 == y proof assume h = y > 1 => at y + 0 do rewrite gt end end; rewrite refl end in t|},
    );
  let obs = ProofMap.obligations_of_proof(pm, proof);
  List.iter(
    ~f=
      (ob: Obligation.t) =>
        switch (ob.discharge, Obligation.remote_fact(ob)) {
        | (Remote(_), Some((name, fact))) =>
          str_check("the hypothesis that covers it", "h", name);
          check_exp("the fact's statement", "y > 1", fact);
        | (Remote(_), None) =>
          Alcotest.fail("no covering fact recovered for a Remote discharge")
        | (Evaluated | Pending, fact) =>
          bool_check("only a Remote discharge has a fact", true, fact == None)
        },
    obs,
  );
  bool_check(
    "the program has a Remote discharge",
    true,
    List.exists(
      ~f=(ob: Obligation.t) => Obligation.remote_fact(ob) != None,
      obs,
    ),
  );
};

/* --- readable goals ------------------------------------------------ */

/* An obligation's goal is kept as written, naming the function rather
 * than carrying its body. */
let test_goal_is_as_written = () => {
  let src = {|let d = fun q -> q + 1 in
theorem t = forall y -> 1 == 1
proof have h = d(y) != 0 proof ? => at 1 == 1 do rewrite refl end end
in t|};
  let (pm, proof) = run(src);
  let obs = ProofMap.obligations_of_proof(pm, proof);
  int_check("one premise obligation", 1, List.length(obs));
  switch (obs) {
  | [ob] => check_exp("the goal is what was written", "d(y) != 0", ob.goal)
  | _ => ()
  };
};

/* --- a step's exits ------------------------------------------------- */

/* Availability is computed from the obligation's own data plus the
 * theorem's syntax, so these tests run the real checker. (The
 * patch/round-trip side is Test_EditorTransform's: ids are per-parse, so
 * patches must be applied to the zipper they were built from.) */

let run_with_ctx = (src: string): (ProofMap.t, Proof.t, Exits.ctx) => {
  let (state, info_map, elab) = src |> parse_exp |> eval_with_proof;
  let proof = Test_ProofMap.Harness.proof_of_named("t", elab);
  let proof_map = EvaluatorState.get_proof_map(state);
  let typing = ref(Ctx.empty);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (
            Exp.term_of(e),
            Statics.Map.lookup_exp(Exp.rep_id(e), info_map),
          ) {
          | (Theorem(_), Some(info)) => typing := info.ctx
          | _ => ()
          };
          continue(e);
        },
      elab,
    );
  (
    proof_map,
    proof,
    {
      proof,
      proof_map,
      program: {
        info_map,
        typing: typing^,
      },
    },
  );
};

let pending_of = (pm, proof): list(Obligation.t) =>
  ProofMap.obligations_of_proof(pm, proof)
  |> List.filter(~f=Obligation.is_pending);

let one_pending = (msg, pm, proof): Obligation.t =>
  switch (pending_of(pm, proof)) {
  | [ob] => ob
  | obs =>
    Alcotest.fail(
      msg
      ++ ": expected exactly one pending obligation, got "
      ++ string_of_int(List.length(obs)),
    )
  };

/* The obligation arises inside an induction case and mentions that
 * case's own binder. */
let case_scoped_src =
  gt
  ++ {|theorem t = forall n: Int -> n + 0 == n
proof induction n | 0 => ? | m => at m + 0 do rewrite gt end end; at m == m do rewrite refl end end end
in t|};

let test_exits_at_case_binder = () => {
  let (pm, proof, ctx) = run_with_ctx(case_scoped_src);
  let obs = pending_of(pm, proof);
  let ob =
    switch (
      List.find(
        ~f=(ob: Obligation.t) => Exp.occurs_free_any(["m"], ob.goal),
        obs,
      )
    ) {
    | Some(ob) => ob
    | None =>
      Alcotest.fail(
        "expected a pending obligation mentioning the case binder `m`, got "
        ++ string_of_int(List.length(obs)),
      )
    };
  switch (Exits.for_step(~ctx, ob)) {
  | [prove, split] =>
    bool_check("prove here is available", true, prove.patch != None);
    bool_check("split is available", true, split.patch != None);
  | actions =>
    Alcotest.fail(
      "expected two actions, got " ++ string_of_int(List.length(actions)),
    )
  };
  /* And the wrapping region is inside the case, so the emitted `have`'s
   * proposition can mention `m` at all. */
  switch (Exits.region_of(~ctx, ob)) {
  | Some(region) =>
    bool_check(
      "the region is the case body, not the whole proof",
      false,
      Id.compare(Proof.rep_id(region), Proof.rep_id(proof)) == 0,
    );
    bool_check(
      "and it contains the incurring step",
      true,
      Exits.proof_contains(~origin=ob.origin, region),
    );
  | None => Alcotest.fail("no wrapping region found for a case obligation")
  };
};

/* A discharged obligation has no exits. */
let test_no_exits_when_discharged = () => {
  let (pm, proof, ctx) = run_with_ctx(repro);
  let discharged =
    ProofMap.obligations_of_proof(pm, proof)
    |> List.filter(~f=ob => !Obligation.is_pending(ob));
  bool_check(
    "the repro has discharged obligations to check",
    true,
    List.length(discharged) > 0,
  );
  List.iter(
    ~f=
      ob =>
        int_check(
          "no exits on a discharged obligation",
          0,
          List.length(Exits.for_step(~ctx, ob)),
        ),
    discharged,
  );
};

/* Against a theorem whose proof doesn't hold the incurring step, the
 * exits are disabled, with a reason, rather than misdirected. */
let test_exits_disabled_outside_the_theorem = () => {
  let (pm, proof, _) = run_with_ctx(repro);
  let ob = one_pending("repro", pm, proof);
  let ctx: Exits.ctx = {
    proof: Proof.fresh(EmptyHole),
    proof_map: ProofMap.empty,
    program: {
      info_map: Statics.Map.empty,
      typing: Ctx.empty,
    },
  };
  switch (Exits.for_step(~ctx, ob)) {
  | [prove, split] =>
    bool_check("prove here disabled", true, prove.patch == None);
    bool_check("split disabled", true, split.patch == None);
    bool_check(
      "and says why",
      true,
      contains_substring(prove.title, "Unavailable"),
    );
  | actions =>
    Alcotest.fail(
      "expected two actions, got " ++ string_of_int(List.length(actions)),
    )
  };
};

/* An exit that would break the proof shows disabled. Splitting on a
 * condition the goal mentions rewrites the goal of the steps below it. */
let test_split_disabled_when_it_breaks_a_step = () => {
  let (pm, proof, ctx) =
    run_with_ctx(
      "theorem t = forall x: Int -> x == 1 proof have h = x == 1 proof ? => at x do rewrite h end end; at 1 == 1 do rewrite refl end end in t",
    );
  let ob = one_pending("split", pm, proof);
  switch (Exits.for_step(~ctx, ob)) {
  | [prove, split] =>
    bool_check("prove here enabled", true, prove.patch != None);
    bool_check("split disabled", true, split.patch == None);
    str_check(
      "and says why",
      "Unavailable: it would break a step of the proof",
      split.title,
    );
  | exits => Alcotest.fail(string_of_int(List.length(exits)) ++ " exits")
  };
};

/* The marks on a theorem's steps. */
let marks = (f: Test_StepperView.Fixture.t): list(string) =>
  Test_StepperView.Fixture.all(f)
  |> List.concat_map(~f=(row: Web.StepperRows.t) =>
       switch (row.entry) {
       | Some(entry) => List.map(~f=ProofMark.show, entry.marks)
       | None => []
       }
     );

/* The exits of a theorem stepped in the editor, as its view gets them. */
let exits_ctx = (f: Test_StepperView.Fixture.t): Exits.ctx => {
  proof: f.theorem.proof,
  proof_map: f.cell.theorems.proof_map,
  program: f.theorem.program,
};

/* Every exit enabled writes a proof the checker marks nowhere. */
let test_exits_write_unmarked_proofs = () =>
  List.iter(
    ~f=
      src => {
        let w = Test_StepperView.Writing.mk(src);
        List.iter(
          ~f=
            ob =>
              List.iter(
                ~f=
                  (exit: Exits.t) =>
                    switch (exit.patch) {
                    | Some(patch) =>
                      Alcotest.check(
                        Alcotest.(list(string)),
                        exit.label
                        ++ " on "
                        ++ Test_ProofMap.print_exp(ob.goal),
                        [],
                        marks(Test_StepperView.Writing.write(w, patch).f),
                      )
                    | None => ()
                    },
                Exits.for_step(~ctx=exits_ctx(w.f), ob),
              ),
          pending_of(w.f.cell.theorems.proof_map, w.f.theorem.proof),
        );
      },
    [
      gt
      ++ "theorem t = forall z: Int -> z + 0 == z proof at z + 0 do rewrite gt end end; at z == z do rewrite refl end end in t",
      "let f = fun n -> if n <= 0 then 1 else f(n - 1) in theorem t = forall y: Int -> 8 / f(y) + 0 == 8 / f(y) proof at 8 / f(y) + 0 do algebra 8 / f(y) end end in t",
      "theorem t = forall z: Int -> !!(8 / z) proof rewrite standard end in t",
      "let loop = fun (u : Int) -> loop(u) + 1 in theorem t = 0 * loop(0) == 0 proof at 0 * loop(0) do algebra 0 end end; rewrite refl end in t",
    ],
  );

/* Prove here names its fact, with a name nothing in scope at the step
 * that needs it has: here `h` is the variable, so the fact is `h1`. */
let test_prove_here_names_a_fresh_fact = () => {
  let w =
    Test_StepperView.Writing.mk(
      gt
      ++ "theorem t = forall h: Int -> h + 0 == h proof at h + 0 do rewrite gt end end; at h == h do rewrite refl end end in t",
    );
  let ob =
    one_pending("prove here", w.f.cell.theorems.proof_map, w.f.theorem.proof);
  switch (Exits.for_step(~ctx=exits_ctx(w.f), ob)) {
  | [{patch: Some(patch), _}, _] =>
    let w = Test_StepperView.Writing.write(w, patch);
    let text = Haz3lcore.Printer.of_zipper(~holes="?", w.zipper);
    bool_check(
      "names the fact h1: " ++ text,
      true,
      contains_substring(text, "have h1 = h > 1 proof ? =>"),
    );
    Alcotest.check(Alcotest.(list(string)), "no marks", [], marks(w.f));
  | _ => Alcotest.fail("prove here unavailable")
  };
};

/* Exits are checked against the proof's check, so a proof not yet
 * checked offers none. */
let test_exits_wait_for_the_check = () => {
  let (pm, proof, ctx) = run_with_ctx(repro);
  let ob = one_pending("repro", pm, proof);
  switch (
    Exits.for_step(
      ~ctx={
        ...ctx,
        proof_map: ProofMap.empty,
      },
      ob,
    )
  ) {
  | [prove, split] =>
    bool_check("prove here disabled", true, prove.patch == None);
    bool_check("split disabled", true, split.patch == None);
  | exits => Alcotest.fail(string_of_int(List.length(exits)) ++ " exits")
  };
};

/* A new name or an implication in the goal must not discharge the
 * citation that put the fact there. */
let check_unfinished_citation = (statement, steps, ()) => {
  open Test_ProofMap.Harness;
  let (pm, proof) =
    run_named(
      "t",
      "theorem lemma = "
      ++ statement
      ++ " proof ? in theorem t = false proof "
      ++ steps
      ++ " in t",
    );
  switch (ProofMap.full_status_of_proof(pm, proof)) {
  | ProvenModulo([{kind: Citation, goal, _}]) =>
    check_exp("the original theorem statement", statement, goal);
    bool_check(
      "the header names the source theorem",
      true,
      Status.of_proof(pm, proof) == Status.Relying(["lemma"]),
    );
  | _ => fail("expected one pending citation\n" ++ dump(pm, proof))
  };
};

let tests = (
  "Obligations",
  [
    test_case(
      "alias retains an unfinished theorem's citation",
      `Quick,
      check_unfinished_citation("false", "alias h = lemma => rewrite h end"),
    ),
    test_case(
      "alias by proposition retains the citation across aliases",
      `Quick,
      check_unfinished_citation(
        "false == true",
        "alias h = false => alias k = h => revert k => step",
      ),
    ),
    test_case(
      "revert by name retains an unfinished theorem's citation",
      `Quick,
      check_unfinished_citation("false", "revert lemma => step"),
    ),
    test_case(
      "revert by proposition retains the citation",
      `Quick,
      check_unfinished_citation("false", "revert false => step"),
    ),
    test_case(
      "revert with cites the whole unfinished theorem",
      `Quick,
      check_unfinished_citation(
        "forall x: Int -> x != x",
        "revert lemma with x = 1 => at 1 != 1 do step end; step",
      ),
    ),
    test_case(
      "every exit enabled writes a proof the checker accepts",
      `Quick,
      test_exits_write_unmarked_proofs,
    ),
    test_case(
      "a proof not yet checked has no exits enabled",
      `Quick,
      test_exits_wait_for_the_check,
    ),
    test_case(
      "an exit that would break a step is disabled, with a reason",
      `Quick,
      test_split_disabled_when_it_breaks_a_step,
    ),
    test_case(
      "the exits at an induction case wrap the case's body",
      `Quick,
      test_exits_at_case_binder,
    ),
    test_case(
      "a discharged obligation has no exits",
      `Quick,
      test_no_exits_when_discharged,
    ),
    test_case(
      "exits outside the theorem are disabled, with a reason",
      `Quick,
      test_exits_disabled_outside_the_theorem,
    ),
    test_case(
      "the header reads proven, proven* or incomplete with a count",
      `Quick,
      test_status,
    ),
    test_case(
      "one pending obligation makes a proven theorem ProvenModulo",
      `Quick,
      test_repro_status_is_proven_modulo,
    ),
    test_case(
      "obligation-free and hole proofs are Proven / Incomplete",
      `Quick,
      test_status_proven_and_incomplete,
    ),
    test_case(
      "a Remote discharge has its covering fact",
      `Quick,
      test_remote_fact_is_the_covering_fact,
    ),
    test_case(
      "an obligation's goal is as written",
      `Quick,
      test_goal_is_as_written,
    ),
    test_case(
      "prove here names its fact with a name nothing in scope has",
      `Quick,
      test_prove_here_names_a_fresh_fact,
    ),
  ],
);
