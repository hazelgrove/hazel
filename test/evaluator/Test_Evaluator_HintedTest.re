open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let status_testable =
  testable(Fmt.using(TestStatus.show, Fmt.string), Poly.equal);

let run_tests = (program: string): list((TestStatus.t, option(string))) => {
  let (_, elab) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      parse_exp(program),
    );
  let (_, state) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  EvaluatorState.get_tests(state)
  |> List.concat_map(~f=((_, reports)) =>
       List.map(reports, ~f=(r: TestMap.instance_report) =>
         (r.status, r.hint)
       )
     );
};

let check_tests = (name, program, expected) =>
  test_case(name, `Quick, () =>
    check(
      list(pair(status_testable, option(string))),
      name,
      expected,
      run_tests(program),
    )
  );

let tests = (
  "Evaluator.HintedTest",
  [
    check_tests(
      "string literal hint",
      {|hint "msg" test false end|},
      [(TestStatus.Fail, Some("msg"))],
    ),
    check_tests(
      "passing hinted test records hint",
      {|hint "msg" test true end|},
      [(TestStatus.Pass, Some("msg"))],
    ),
    check_tests(
      "parenthesized string literal hint",
      {|hint ("msg") test false end|},
      [(TestStatus.Fail, Some("msg"))],
    ),
    check_tests(
      "projector-wrapped string literal hint",
      {|hint ^^fold("msg") test false end|},
      [(TestStatus.Fail, Some("msg"))],
    ),
    check_tests(
      "empty hole hint",
      {|hint ? test false end|},
      [(TestStatus.Fail, None)],
    ),
    check_tests(
      "non-literal string expression hint produces None",
      {|hint ("a" ++ "b") test false end|},
      [(TestStatus.Fail, None)],
    ),
    check_tests(
      "plain test produces None hint",
      {|test false end|},
      [(TestStatus.Fail, None)],
    ),
    test_case(
      "test inside hint does not run",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let exp =
          Exp.hinted_test(Exp.bool(true), Exp.test(Exp.bool(false)));
        let (_, elab) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        let (_, state) = Evaluator.evaluate(~env=Builtins.env_init, elab);
        let recorded =
          EvaluatorState.get_tests(state)
          |> List.concat_map(~f=((_, reports)) =>
               List.map(reports, ~f=(r: TestMap.instance_report) =>
                 (r.status, r.hint)
               )
             );
        check(
          list(pair(status_testable, option(string))),
          "only outer test runs",
          [(TestStatus.Pass, None)],
          recorded,
        );
      },
    ),
    check_tests(
      "literal No hint available. is preserved as Some",
      {|hint "No hint available." test false end|},
      [(TestStatus.Fail, Some("No hint available."))],
    ),
  ],
);
