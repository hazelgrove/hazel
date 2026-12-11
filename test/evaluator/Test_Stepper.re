open Alcotest;
open Language;
open Test_Evaluator_Prelude;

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
        let settings = CoreSettings.on;
        let refreshes_to_itself = (exp, step) =>
          switch (
            EvaluatorStep.refresh_step(
              ~settings,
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
        let rec go = (fuel, exp) => {
          if (fuel == 0) {
            Alcotest.fail("Step limit exceeded");
          };
          let steps =
            switch (
              EvaluatorStep.get_status(~settings, exp, Environment.empty)
            ) {
            | AutoStep(step) => [step]
            | AvailableSteps(steps) => steps
            };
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
          );
          switch (steps) {
          | [] => exp
          | [step, ..._] =>
            switch (EvaluatorStep.take_step(step)) {
            | Some(exp) => go(fuel - 1, exp)
            | None => Alcotest.fail("take_step failed")
            }
          };
        };
        check(
          dhexp_typ,
          "fac(3) = 12",
          parse_exp("12"),
          go(
            100,
            elaborate(
              parse_exp(
                {|let fac : Int -> Int =
                    fun n -> if n < 2 then 2 else n * fac(n - 1)
                  in
                  pause fac($v) in
                  fac(3)|},
              ),
            ),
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
        let settings = CoreSettings.on;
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
        let rec go = (fuel, exp) => {
          check_all(exp);
          if (fuel == 0) {
            Alcotest.fail("Step limit exceeded");
          };
          switch (EvaluatorStep.get_status(~settings, exp, Environment.empty)) {
          | AutoStep(step)
          | AvailableSteps([step, ..._]) =>
            switch (EvaluatorStep.take_step(step)) {
            | Some(exp) => go(fuel - 1, exp)
            | None => Alcotest.fail("take_step failed")
            }
          | AvailableSteps([]) => ()
          };
        };
        go(
          100,
          elaborate(
            parse_exp(
              {|let fac : Int -> Int =
                  fun n -> if n < 2 then 2 else n * fac(n - 1)
                in
                pause fac($v) in
                fac(3) + fac(3)|},
            ),
          ),
        );
      },
    ),
  ],
);
