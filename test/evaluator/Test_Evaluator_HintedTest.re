/* The hint a test reports. */

open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let elaborate = (code: string): Exp.t =>
  snd(
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Operators.default_mode)),
      parse_exp(code),
    ),
  );

/* Elaborated by statics first, as a program is before it runs. */
let hints = (code: string): list(option(string)) => {
  let (_, state) =
    Evaluator.evaluate(~env=Builtins.env_init, elaborate(code));
  TestMap.hints(TestMap.to_list(EvaluatorState.get_tests(state)));
};

let evaluation_elab = (code: string, expected: Exp.t) =>
  check(dhexp_typ, code, expected, elaborate(code));

let hint_case = (name, code, expected) =>
  test_case(name, `Quick, () =>
    check(list(option(string)), code, expected, hints(code))
  );

/* One call to f among independent tests, in any position. */
let test_series = {
  let draw = st => {
    let n = QCheck.Gen.int_range(2, 6, st);
    let at = QCheck.Gen.int_bound(n - 1, st);
    let tests =
      List.init(
        n,
        ~f=i => {
          let condition =
            i == at
              ? "f(1) == 1"
              : QCheck.Gen.oneof_list(["true", "false", "?"], st);
          Programs.gen_test(condition, st);
        },
      );
    (at, String.concat(~sep="; ", tests));
  };
  QCheck.make(~print=snd, draw);
};

let reports = (definition, series) => {
  let term = elaborate("let f = fun x -> " ++ definition ++ " in " ++ series);
  switch (
    Evaluator.evaluate_and_limit(
      ~step_limit=4000,
      ~env=Builtins.env_init,
      term,
    )
  ) {
  | StepLimitExceeded => fail("a test exhausted the program budget")
  | LimitedCompleted((_, state)) => TestResults.mk_results(state.tests)
  };
};

/* Making just one test loop changes only its status. */
let isolated_timeout = ((at, series)) => {
  let before = reports("x", series);
  let after = reports("f(x)", series);
  check(
    string,
    "the call passed",
    "Pass",
    TestStatus.to_string(List.nth_exn(before.statuses, at)),
  );
  let expected =
    List.mapi(before.statuses, ~f=(i, s) =>
      i == at ? "Timeout" : TestStatus.to_string(s)
    );
  check(
    list(string),
    "statuses in order",
    expected,
    List.map(after.statuses, ~f=TestStatus.to_string),
  );
  check(list(option(string)), "hints in order", before.hints, after.hints);
  true;
};

/* Every invocation gets an allowance, including calls inside a function. */
let repeated_test = () => {
  let results =
    reports(
      "if x == 0 then f(x) else x",
      "let _ = map([0,1,0], fun n -> test f(n) == n end) in test true end",
    );
  let statuses =
    List.map(results.test_map, ~f=((_, instances)) =>
      List.map(instances, ~f=(r: TestMap.instance_report) =>
        TestStatus.to_string(r.status)
      )
    );
  check(
    list(list(string)),
    "each invocation",
    [["Timeout", "Pass", "Timeout"], ["Pass"]],
    statuses,
  );
  check(int, "one timed out test site", 1, results.timed_out);
};

/* Expiring local budgets still spends the program budget. */
let total_limit = () => {
  let tests =
    List.init(10, ~f=_ => "test f(1) == 1 end") |> String.concat(~sep="; ");
  let term = elaborate("let f = fun x -> f(x) in " ++ tests);
  switch (
    Evaluator.evaluate_and_limit(
      ~step_limit=4000,
      ~env=Builtins.env_init,
      term,
    )
  ) {
  | StepLimitExceeded => ()
  | LimitedCompleted(_) => fail("the tests spent more than the global limit")
  };
};

let tests = (
  "Evaluator.HintedTest",
  [
    test_case("per invocation", `Quick, repeated_test),
    test_case("the whole program stays bounded", `Quick, total_limit),
    hint_case("a literal", {|hint "a" test false end|}, [Some("a")]),
    hint_case(
      "a parenthesized literal",
      {|hint (("a")) test false end|},
      [Some("a")],
    ),
    hint_case(
      "a projected literal",
      {|hint ^^text("a") test false end|},
      [Some("a")],
    ),
    hint_case("a test with no hint", "test false end", [None]),
    hint_case("an empty hole", "hint ? test false end", [None]),
    hint_case(
      "an expression of type String",
      {|hint "a" ++ "b" test false end|},
      [None],
    ),
    test_case("a hint that is not a literal elaborates to a hole", `Quick, () =>
      evaluation_elab(
        {|hint "a" ++ "b" test false end|},
        IdTagged.FreshGrammar.Exp.(hinted_test(bool(false), empty_hole())),
      )
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=8,
      ~count=64,
      "only the looping test changes status",
      test_series,
      isolated_timeout,
    ),
);
