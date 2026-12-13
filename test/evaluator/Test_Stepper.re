open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* Steps `exp` to completion, always taking the first offered step, and calls
   `on_state(exp, steps)` on every state reached (including the final one)
   with the steps offered there. Returns the final state. */
let step_through =
    (~on_state: (Exp.t, list(EvaluatorStep.step)) => unit, exp: Exp.t): Exp.t => {
  let settings = CoreSettings.on;
  let rec go = (fuel, exp) => {
    let steps =
      switch (EvaluatorStep.get_status(~settings, exp, Environment.empty)) {
      | AutoStep(step) => [step]
      | AvailableSteps(steps) => steps
      };
    on_state(exp, steps);
    switch (steps) {
    | [] => exp
    | [step, ..._] =>
      if (fuel == 0) {
        Alcotest.fail("Step limit exceeded");
      };
      switch (EvaluatorStep.take_step(step)) {
      | Some(exp) => go(fuel - 1, exp)
      | None => Alcotest.fail("take_step failed")
      };
    };
  };
  go(100, exp);
};

/* Elaborates `body` under a recursive `fac` whose calls are wrapped in a
   `pause fac($v)` filter, so the filter sits directly around each redex
   (#2331). */
let pause_fac_program = (body: string): Exp.t =>
  elaborate(
    parse_exp(
      {|let fac : Int -> Int =
          fun n -> if n < 2 then 2 else n * fac(n - 1)
        in
        pause fac($v) in
        |}
      ++ body,
    ),
  );

let tests = (
  "Evaluator.Stepper",
  [
    test_case(
      "Simple arithmetic",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let result =
          full_small_step_reduction(
            bin_op(Float(Plus), float(1.), float(2.)),
          );

        Alcotest.check(
          step_limited,
          "1. +. 2. = 3.",
          LimitedCompleted((float(3.), EvaluatorState.empty)),
          result,
        );
      },
    ),
    test_case(
      "Simple arithmetic with unboxing",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        open Exp;
        let result =
          full_small_step_reduction(
            ap(
              Forward,
              fn(
                Pat.var("x"),
                bin_op(Int(Plus), var("x"), int(1)),
                None,
                None,
              ),
              int(5),
            ),
          );

        Alcotest.check(
          step_limited,
          "(fun x -> x + 1)(5)",
          LimitedCompleted((int(6), EvaluatorState.empty)),
          result,
        );
      },
    ),
    test_case("Single step ascription of list", `Quick, () => {
      check(
        option(dhexp_typ),
        "let x  =[1,2,3,4] : [Int] in x -> let x = [1 : Int, 2 : Int, 3 : Int, 4 : Int] in x",
        Some(
          parse_exp({|let x = [1 : Int, 2 : Int, 3 : Int, 4 : Int] in x|}),
        ),
        single_step(
          elaborate(parse_exp({|let x  =[1,2,3,4] : [Int] in x|})),
        ),
      )
    }),
    /* #2331: a `pause` filter directly around a redex made
       EvaluatorStep.persist raise "exp_idx: e1 not found in e2", crashing
       the stepper. Every step offered along the way must persist and
       refresh back to itself. */
    test_case(
      "Steps under a pause filter persist and refresh (#2331)",
      `Quick,
      () => {
        let refreshes_to_itself = (exp, step) =>
          switch (
            EvaluatorStep.refresh_step(
              ~settings=CoreSettings.on,
              exp,
              Environment.empty,
              EvaluatorStep.persist(step),
            )
          ) {
          | Some((_, step')) =>
            Id.equal(
              EvaluatorStep.get_step_id(step'),
              EvaluatorStep.get_step_id(step),
            )
          | None => false
          };
        check(
          dhexp_typ,
          "fac(3) = 12",
          parse_exp("12"),
          step_through(
            ~on_state=
              (exp, steps) =>
                List.iter(steps, ~f=step =>
                  check(
                    bool,
                    "step "
                    ++ Transition.show_step_kind(
                         EvaluatorStep.get_step_kind(step),
                       )
                    ++ " refreshes to itself",
                    true,
                    refreshes_to_itself(exp, step),
                  )
                ),
            pause_fac_program("fac(3)"),
          ),
        );
      },
    ),
    /* `nth_exp` must invert `exp_idx` for every subexpression, including
       equal-up-to-wrapper occurrences (siblings, and a `pause` filter
       directly around a redex, #2331). Checked on every state along the
       evaluation of a program with a `pause` filter. */
    test_case(
      "nth_exp inverts exp_idx on every subexpression (#2331)",
      `Quick,
      () => {
        let check_all = (e: Exp.t) => {
          let subs = ref([]);
          let _ =
            Exp.map_term(
              ~f_exp=
                (cont, sub) => {
                  subs := [sub, ...subs^];
                  cont(sub);
                },
              e,
            );
          List.iter(subs^, ~f=sub =>
            check(
              bool,
              "nth_exp (exp_idx sub e) returns sub",
              true,
              switch (ProofHacks.nth_exp(sub, ProofHacks.exp_idx(sub, e), e)) {
              | Some(found) => Id.equal(Exp.rep_id(found), Exp.rep_id(sub))
              | None => false
              },
            )
          );
        };
        let _ =
          step_through(
            ~on_state=(exp, _) => check_all(exp),
            pause_fac_program("fac(3) + fac(3)"),
          );
        ();
      },
    ),
    /* Issue #2790: substituting into a mismatched annotation leaves the
       copied term under an Asc wrapper that equals it up to ascriptions.
       Every offered step must still persist and refresh to itself. */
    test_case(
      "Steps inside a substituted ascription persist",
      `Quick,
      () => {
        let steps = exp =>
          switch (
            EvaluatorStep.get_status(
              ~settings=CoreSettings.on,
              exp,
              Environment.empty,
            )
          ) {
          | AutoStep(step) => [step]
          | AvailableSteps(steps) => steps
          };
        let exp = elaborate(parse_exp("let x : Bool = 1 + 1 in x"));
        let exp =
          switch (
            List.find(
              ~f=
                (step: EvaluatorStep.step) =>
                  String.equal(
                    Transition.stepper_justification(
                      EvaluatorStep.get_step_kind(step),
                    ),
                    Transition.stepper_justification(LetBind("x")),
                  ),
              steps(exp),
            )
            |> Option.bind(~f=EvaluatorStep.take_step)
          ) {
          | Some(exp) => exp
          | None => fail("expected a LetBind(x) step")
          };
        check(bool, "steps are offered", false, List.is_empty(steps(exp)));
        List.iter(
          ~f=
            (step: EvaluatorStep.step) => {
              let refreshed =
                EvaluatorStep.refresh_step(
                  ~settings=CoreSettings.on,
                  exp,
                  Environment.empty,
                  EvaluatorStep.persist(step),
                );
              check(
                option(testable(Fmt.using(Id.show, Fmt.string), Id.equal)),
                Transition.show_step_kind(EvaluatorStep.get_step_kind(step))
                ++ " refreshes to itself",
                Some(EvaluatorStep.get_step_id(step)),
                refreshed
                |> Option.map(~f=((_, step)) =>
                     EvaluatorStep.get_step_id(step)
                   ),
              );
            },
          steps(exp),
        );
      },
    ),
    /* exp_idx and nth_exp must stay inverse on nested occurrences: in
       `(1 : Int) : Int`, the ascriptions and the literal all equal `1` up to
       ascriptions, and are indexed 0, 1, ... in pre-order. */
    test_case(
      "exp_idx and nth_exp round-trip on nested ascriptions",
      `Quick,
      () => {
        let root = parse_exp("(1 : Int) : Int");
        let nodes = ref([]);
        let _ =
          Exp.map_term(
            ~f_exp=
              (cont, exp) => {
                nodes := [exp, ...nodes^];
                cont(exp);
              },
            root,
          );
        let nodes = List.rev(nodes^);
        let literal = List.last_exn(nodes);
        let occurrences =
          List.filter(~f=Equality.ignoring_ascriptions.exp(literal), nodes);
        check(
          bool,
          "asc wrappers and literal all occur",
          true,
          List.length(occurrences) >= 3,
        );
        List.iteri(
          ~f=
            (i, node) => {
              check(
                int,
                "exp_idx is pre-order index",
                i,
                ProofHacks.exp_idx(node, root),
              );
              check(
                option(testable(Fmt.using(Id.show, Fmt.string), Id.equal)),
                "nth_exp returns the same node",
                Some(Exp.rep_id(node)),
                ProofHacks.nth_exp(literal, i, root)
                |> Option.map(~f=Exp.rep_id),
              );
            },
          occurrences,
        );
      },
    ),
  ],
);
