open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let matches_term = (pattern, program) =>
  FilterMatcher.matches_exp(
    ~denv=Environment.empty,
    program,
    ~fenv=Environment.empty,
    parse_exp(pattern),
  );

let filter_test = (pattern, program, expected) =>
  test_case("filter " ++ pattern ++ " on " ++ program, `Quick, () =>
    check(
      bool,
      "matches",
      expected,
      matches_term(pattern, parse_exp(program)),
    )
  );

let persisted_filter = program =>
  test_case(
    "persist and refresh " ++ program,
    `Quick,
    () => {
      let settings = CoreSettings.on;
      let env = Environment.empty;
      let rec check_step = (exp, remaining) =>
        switch (EvaluatorStep.get_status(~settings, exp, env)) {
        | AutoStep(step) =>
          switch (EvaluatorStep.get_step_kind(step)) {
          | BinOp(_)
          | FunAp =>
            let saved = EvaluatorStep.persist(step);
            let fresh = Exp.replace_all_ids(exp);
            switch (EvaluatorStep.refresh_step(~settings, fresh, env, saved)) {
            | Some((Eval, restored)) =>
              check(
                option(dhexp_typ),
                "same reduction",
                EvaluatorStep.take_step(step),
                EvaluatorStep.take_step(restored),
              )
            | _ => fail("could not refresh hidden step")
            };
          | _ when remaining > 0 =>
            check_step(
              Option.value_exn(EvaluatorStep.take_step(step)),
              remaining - 1,
            )
          | _ => fail("expected arithmetic or function application")
          }
        | AvailableSteps(_) => fail("expected hidden step")
        };
      check_step(elaborate(parse_exp(program)), 5);
    },
  );

let nested_filter = (keyword, expected) =>
  test_case(
    keyword ++ " on enclosing addition",
    `Quick,
    () => {
      let exp = elaborate(parse_exp(keyword ++ " $e + $e in 1 + 2 * 3"));
      let automatic =
        switch (
          EvaluatorStep.get_status(
            ~settings=CoreSettings.on,
            exp,
            Environment.empty,
          )
        ) {
        | AutoStep(_) => true
        | AvailableSteps([]) => fail("expected multiplication")
        | AvailableSteps(_) => false
        };
      check(bool, "multiplication is automatic", expected, automatic);
    },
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
    test_case(
      "a theorem doesn't hide a variable of its name",
      `Quick,
      () => {
        let program = "let t = 5 in theorem t = 1 == 1 proof step in t + 1";
        check(
          step_limited,
          program,
          LimitedCompleted((
            IdTagged.FreshGrammar.Exp.int(6),
            EvaluatorState.empty,
          )),
          full_small_step_reduction(elaborate(parse_exp(program))),
        );
      },
    ),
    persisted_filter("hide $e in 1 + 2"),
    persisted_filter("hide $v($e) in (fun x -> x)(1)"),
    nested_filter("hide", false),
    nested_filter("eval", true),
    filter_test("$v", "fun x -> x", true),
    filter_test("$v", "typfun T -> fun x : T -> x", true),
    filter_test("$v", "(1, fun x -> x)", true),
    filter_test("$v", "[1, 2]", true),
    filter_test("$v", "Some(1)", true),
    filter_test("$v", "?", false),
    filter_test("$v", "undefined", false),
    filter_test("$v", "(1, ?)", false),
    filter_test("$v", "[?]", false),
    filter_test("$v", "Some(?)", false),
    filter_test("$v", "(fun (x, y) -> x)(_, 1 + 2)", false),
    filter_test("$v", "(fun (x, y) -> x)(_, 3)", true),
    filter_test("$v", "1 : Int", true),
    filter_test("$v", "[1 : Int]", true),
    filter_test("[$v]", "[1 : Int]", true),
    filter_test("$v", "[? : Int]", false),
    filter_test("$v", "[1 + 2 : Int]", false),
    test_case(
      "closure and dynamic error",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        check(
          Alcotest.bool,
          "closure",
          true,
          matches_term(
            "$v",
            closure(Environment.empty, parse_exp("fun x -> x")),
          ),
        );
        check(
          Alcotest.bool,
          "dynamic error",
          false,
          matches_term("$v", dynamic_error_hole(int(1), DivideByZero)),
        );
      },
    ),
    filter_test("$e + $e", "1 + (2 + 3)", true),
    filter_test("$v + $v", "1 + 2", true),
    filter_test("$v + $v", "1 + (2 + 3)", false),
    filter_test("$x + 1", "2 + 1", false),
  ],
);
