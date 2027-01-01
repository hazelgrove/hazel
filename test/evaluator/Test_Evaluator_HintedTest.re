/* The hint a test reports. */

open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let elaborate_term = term =>
  snd(
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Operators.default_mode)),
      term,
    ),
  );

let elaborate = code => elaborate_term(parse_exp(code));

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

/* A nested test can come before or after the one call to f. */
let test_series = {
  let draw = st => {
    let n = QCheck.Gen.int_range(2, 6, st);
    let at = QCheck.Gen.int_bound(n - 1, st);
    let (nested, skipped) =
      QCheck.Gen.oneof_list(
        [(true, false), (true, true), (false, false)],
        st,
      );
    let tests =
      List.init(
        n,
        ~f=i => {
          let condition =
            if (i != at) {
              QCheck.Gen.oneof_list(["true", "false", "?"], st);
            } else if (!nested) {
              "f(1) == 1";
            } else {
              let inner =
                Programs.gen_test(
                  QCheck.Gen.oneof_list(["true", "false"], st),
                  st,
                );
              !skipped
                ? "let _ = " ++ inner ++ " in f(1) == 1"
                : "let _ = f(1) in let _ = " ++ inner ++ " in true";
            };
          Programs.gen_test(condition, st);
        },
      );
    ((nested ? at + 1 : at, skipped), String.concat(~sep="; ", tests));
  };
  QCheck.make(~print=snd, draw);
};

let reports = (definition, tests) => {
  let (state, _) =
    Web.EditorUtil.append_exp(
      parse_exp("let f = fun x -> " ++ definition ++ " in ()"),
      tests,
    )
    |> Test_TypeSafety.checked_reports;
  TestResults.mk_results(state.tests);
};

let grade = (before: TestResults.t, after, hints) =>
  Web.CodeGrading.ImplGradingReport.mk(
    ~hidden_sites=() => List.map(before.test_map, ~f=fst),
    ~hints,
    ~test_results=Some(after),
  );

/* A timeout preserves the hint slots, including an unexecuted inner test. */
let isolated_timeout = (((at, skipped), series)) => {
  let tests = parse_exp(series);
  let before = reports("x", tests);
  let after = reports("f(x)", tests);
  let hints = List.init(before.total, ~f=Int.to_string);
  let report = grade(before, after, hints);
  check(
    string,
    "the call passed",
    "Pass",
    TestStatus.to_string(List.nth_exn(before.statuses, at)),
  );
  let expected =
    List.mapi(before.statuses, ~f=(i, s) =>
      i == at
        ? "Timeout"
        : skipped && i == at - 1 ? "Indet" : TestStatus.to_string(s)
    );
  check(
    list(pair(string, string)),
    "status for each exercise hint",
    List.zip_exn(expected, hints),
    List.map(report.hinted_results, ~f=((s, h)) =>
      (TestStatus.to_string(s), h)
    ),
  );
  check(
    int,
    "omitting hints preserves the denominator",
    before.total,
    List.length(grade(before, after, []).hinted_results),
  );
  let executed = xs => List.filteri(xs, ~f=(i, _) => !skipped || i != at - 1);
  check(
    list(string),
    "statuses of executed tests",
    executed(expected),
    List.map(after.statuses, ~f=TestStatus.to_string),
  );
  check(
    list(option(string)),
    "literal hints of executed tests",
    executed(before.hints),
    after.hints,
  );
  true;
};

/* Skipping the last call to g must not move its hint past other tests. */
let reordered_calls = n => {
  let between = List.init(n, ~f=_ => "test true end; ") |> String.concat;
  let tests =
    parse_exp(
      "let g = fun b -> test b end in let _ = g(false) in "
      ++ between
      ++ "test let _ = f(1) in let _ = g(true) in true end",
    );
  let before = reports("x", tests);
  let after = reports("f(x)", tests);
  let hints = List.init(n, ~f=Int.to_string);
  let report = grade(before, after, hints @ ["g", "outer"]);
  check(
    list(pair(string, string)),
    "reference order after a skipped call",
    List.map(hints, ~f=h => ("Pass", h))
    @ [("Fail", "g"), ("Timeout", "outer")],
    List.map(report.hinted_results, ~f=((s, h)) =>
      (TestStatus.to_string(s), h)
    ),
  );
  let aligned = Option.value_exn(report.test_results);
  check(
    bool,
    "each hint still links to the reference site",
    true,
    List.equal(
      Id.equal,
      List.map(before.test_map, ~f=fst),
      List.map(aligned.test_map, ~f=fst),
    ),
  );
  true;
};

/* A failure at the same site can mask the timeout in the site counts. */
let mixed_calls = () => {
  let tests =
    parse_exp(
      "let _ = map([0,1], fun n -> test if n == 0 then false else let _ = f(n) in let _ = test true end in true end) in test true end",
    );
  let before = reports("x", tests);
  let after = reports("f(x)", tests);
  let report = grade(before, after, ["inner", "outer", "later"]);
  check(
    list(string),
    "skipped before a failing site",
    ["Indet", "Fail", "Pass"],
    List.map(report.hinted_results, ~f=((status, _)) =>
      TestStatus.to_string(status)
    ),
  );
};

/* Every invocation gets an allowance, including calls inside a function. */
let repeated_test = () => {
  let results =
    reports(
      "if x == 0 then f(x) else x",
      parse_exp(
        "let _ = map([0,1,0], fun n -> test f(n) == n end) in test true end",
      ),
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

/* Entering a nested scope spends the rest of the same allowance. */
let scope_boundary = () => {
  open Trampoline;
  let timeout = () => Done("expired");
  let last = Next(() => Done("finished"));
  let scoped = (scope_limit, body) =>
    run(~scope_limit, Scope(body, timeout));
  check(string, "the last step counts", "finished", scoped(1, last));
  check(
    string,
    "the outer deadline wins",
    "expired",
    scoped(2, Next(() => Scope(Next(() => last), () => Done("inner")))),
  );
};

/* Expired calls must not leave partial work on the probe timeline. */
let rollback = () => {
  let term =
    elaborate(
      "let f = fun x -> f(x) in let g = fun x -> test f(x) end in g(0)",
    );
  let steps = test_step_limit => {
    let evaluation =
      Evaluator.start_yielding_evaluation(
        ~test_step_limit,
        ~env=Builtins.env_init,
        term,
      );
    switch (Evaluator.run_yielding_slice(~step_budget=4000, evaluation)) {
    | EvaluationCompleted((_, state)) =>
      check(
        int,
        "one expired call",
        1,
        TestResults.mk_results(state.tests).timed_out,
      );
      state.step_count;
    | EvaluationYielded(_) => fail("the call exhausted the whole run")
    };
  };
  check(int, "discarded work", steps(100), steps(500));
};

/* A terminating test can take over ten thousand steps in the grader. */
let countdown = () => {
  let term =
    elaborate(
      "let f = fun (n : Int) -> if n == 0 then 0 else f(n - 1) in test f(300) == 0 end",
    );
  let ((_, state), work) =
    Option.value_exn(
      Evaluator.evaluate_counting_work_limited(
        ~step_limit=1_000_000,
        ~env=Builtins.env_init,
        term,
      ),
    );
  check(bool, "substantial work", true, work > 10_000);
  check(int, "finished", 1, TestResults.mk_results(state.tests).passing);
};

let tests = (
  "Evaluator.HintedTest",
  [
    test_case("expired work is rolled back", `Quick, rollback),
    test_case("a long terminating test", `Quick, countdown),
    test_case("timeout and failure at one site", `Quick, mixed_calls),
    test_case("per invocation", `Quick, repeated_test),
    test_case("scope boundary", `Quick, scope_boundary),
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
      ~quick=2,
      ~count=8,
      "a timeout preserves hint order at a repeated site",
      QCheck.int_range(1, 6),
      reordered_calls,
    )
  @ QuickAndSlow.law(
      ~quick=8,
      ~count=64,
      "a timeout preserves exercise hint positions",
      test_series,
      isolated_timeout,
    ),
);
