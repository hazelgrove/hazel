open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let tests = (
  "Evaluator.Stepper",
  [
    test_case(
      "Replay a hinted test without losing its hint",
      `Quick,
      () => {
        let program =
          parse_exp({|let x = 4 in hint "Try again" test x + 1 == 3 end|})
          |> elaborate;
        let (_, state) = Evaluator.evaluate(~env=Builtins.env_init, program);
        switch (EvaluatorState.get_tests(state)) {
        | [
            (
              _,
              [{status: Fail, hint, replay_predicate: Some(predicate), _}],
            ),
          ] =>
          check(string, "recorded hint", "Try again", hint);
          check(
            option(list(dhexp_typ)),
            "replay shows the failing comparison",
            Some(List.map(~f=parse_exp, ["4 + 1 == 3", "5 == 3", "false"])),
            EvaluatorStep.replay_failed_test(predicate),
          );
        | _ => fail("Expected one recorded hinted failure")
        };
      },
    ),
    test_case(
      "Replay a recorded test failure",
      `Quick,
      () => {
        let program =
          parse_exp("let x = 4 in test x + 1 == 3 end") |> elaborate;
        let (_, state) = Evaluator.evaluate(~env=Builtins.env_init, program);
        switch (EvaluatorState.get_tests(state)) {
        | [(_, [{replay_predicate: Some(predicate), _}])] =>
          check(
            option(list(dhexp_typ)),
            "the trace retains the failing comparison",
            Some(List.map(~f=parse_exp, ["4 + 1 == 3", "5 == 3", "false"])),
            EvaluatorStep.replay_failed_test(~step_limit=2, predicate),
          );
          check(
            option(list(dhexp_typ)),
            "a partial trace does not explain the failure",
            None,
            EvaluatorStep.replay_failed_test(~step_limit=1, predicate),
          );
        | _ => fail("Expected one recorded failure")
        };
      },
    ),
    test_case(
      "Replay requires a false result",
      `Quick,
      () => {
        check(
          option(list(dhexp_typ)),
          "literal false needs no reductions",
          Some([parse_exp("false")]),
          EvaluatorStep.replay_failed_test(
            ~step_limit=0,
            parse_exp("false"),
          ),
        );
        check(
          option(list(dhexp_typ)),
          "true is not a failure",
          None,
          EvaluatorStep.replay_failed_test(parse_exp("true")),
        );
      },
    ),
    test_case(
      "Replay stops at an indeterminate condition",
      `Quick,
      () => {
        let predicate =
          parse_exp("let x = 1 + 2 in if _ then x == 3 else false")
          |> elaborate;
        check(
          option(list(dhexp_typ)),
          "a trace that gets stuck at a hole is unavailable",
          None,
          EvaluatorStep.replay_failed_test(predicate),
        );
      },
    ),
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
  ],
);
