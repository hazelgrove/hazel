open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* Evaluation at a pattern hole, by the rules of "Live Pattern Matching with
   Typed Holes" (Yuan et al., OOPSLA 2023): "all expressions indeterminately
   match" a pattern hole, a pair does not match if either side does not, and an
   undecided match is final (rule IMatch), so no later branch is tried and no
   body is evaluated. The paper has no `let` and no patterns as parameters; they
   follow the same rule, as a body evaluated under a hole need not be what one
   gets by filling the hole and going on. */

/* A program and its result, or None if it is final as it is */
let programs: list((string, string, option(string))) = [
  /* case */
  ("hole first", "case 5 | ? => 1 | _ => 2 end", None),
  ("hole between", "case 5 | 6 => 0 | ? => 1 | 5 => 2 end", None),
  ("branch before", "case 5 | 5 => 0 | ? => 1 end", Some("0")),
  ("mismatch right", "case (6, 6) | (5, ?) => 1 | _ => 2 end", Some("2")),
  ("mismatch left", "case (6, 6) | (?, 5) => 1 | _ => 2 end", Some("2")),
  ("rest matches", "case (5, 6) | (5, ?) => 1 | _ => 2 end", None),
  (
    "mismatch in the tail",
    "case [1, 2] | ?::[] => 1 | _ => 2 end",
    Some("2"),
  ),
  ("tail matches", "case [1, 2] | ?::[2] => 1 | _ => 2 end", None),
  (
    "mismatch in a list",
    "case [1, 2] | [?, 3] => 1 | _ => 2 end",
    Some("2"),
  ),
  ("broken pattern", "case 5 | 3 4 => 1 | _ => 2 end", None),
  ("ascribed hole", "case 5 | (? : Int) => 1 | _ => 2 end", None),
  ("hole against a hole", "case ? | ? => 1 end", None),
  (
    "constructor argument",
    "type T = A + B(Int) in case B(3) | A => 0 | B(?) => 1 end",
    Some("case B(3) | A => 0 | B(?) => 1 end"),
  ),
  (
    "other constructor",
    "type T = A + B(Int) in case A | B(?) => 1 | _ => 2 end",
    Some("2"),
  ),
  (
    "case evaluates the scrutinee only",
    "case 1 + 1 | ? => 5 * 6 end",
    Some("case 2 | ? => 5 * 6 end"),
  ),
  /* The paper's Fig. 4a (one recursive call unfolded) and 4b, and the fillings
     of 4b that Sec. 3.3 gives. The PDF does not have the text of 4b's last
     branch. */
  (
    "Fig. 4a",
    "case 1::2::? | [] => false | [x] => true | x::y::tl => case tl | [] => false | [z] => true | _ => false end end",
    Some("case (? : [Int]) | [] => false | [z] => true | _ => false end"),
  ),
  (
    "Fig. 4b",
    "case 1::[] | [] => false | ?::?::[] => false | ?::[] => true | _ => false end",
    Some(
      "case [1] | [] => false | ?::?::[] => false | ?::[] => true | _ => false end",
    ),
  ),
  (
    "Fig. 4b, filled with 2",
    "case 1::[] | [] => false | ?::?::[] => false | 2::[] => true | _ => false end",
    Some("false"),
  ),
  (
    "Fig. 4b, filled with x",
    "case 1::[] | [] => false | ?::?::[] => false | x::[] => true | _ => false end",
    Some("true"),
  ),
  /* A hole in the place of a label (3419/F1) */
  (
    "label hole",
    "let f : ? -> Int = fun t -> case t | (?=x, b=y) => 1 | _ => 2 end in f((a=1, b=2))",
    Some("case (a=1, b=2) | (?=x, b=y) => (1 : Int) | _ => (2 : Int) end"),
  ),
  (
    "label hole, filled with a",
    "let f : ? -> Int = fun t -> case t | (a=x, b=y) => 1 | _ => 2 end in f((a=1, b=2))",
    Some("1"),
  ),
  (
    "label hole, filled with c",
    "let f : ? -> Int = fun t -> case t | (c=x, b=y) => 1 | _ => 2 end in f((a=1, b=2))",
    Some("2"),
  ),
  (
    "label hole beside a mismatch",
    "let f : ? -> Int = fun t -> case t | (?=x, b=5) => 1 | _ => 2 end in f((a=1, b=2))",
    Some("2"),
  ),
  (
    "label hole of an entry that matches no other",
    "let f : ? -> Int = fun t -> case t | (?=5, b=y) => 1 | _ => 2 end in f((a=1, b=2))",
    Some("2"),
  ),
  (
    "label holes that may be filled to match in another order",
    "let f : ? -> Int = fun t -> case t | (?=2, ?=1) => 1 | _ => 2 end in f((a=1, b=2))",
    Some("case (a=1, b=2) | (?=2, ?=1) => (1 : Int) | _ => (2 : Int) end"),
  ),
  (
    "label holes, filled so",
    "let f : ? -> Int = fun t -> case t | (b=2, a=1) => 1 | _ => 2 end in f((a=1, b=2))",
    Some("1"),
  ),
  (
    "label hole at a known type",
    "case (a=1, b=2) | (?=x, b=y) => 1 | _ => 2 end",
    None,
  ),
  (
    "label hole in the value, beside a mismatch",
    "let f : ? -> Int = fun t -> case t | (a=x, b=5) => 1 | _ => 2 end in f((?=1, b=2))",
    Some("2"),
  ),
  /* let */
  ("let", "let ? = 5 in 1", None),
  (
    "let evaluates the definition only",
    "let ? = 2 * 3 in 5 * 6",
    Some("let ? = 6 in 5 * 6"),
  ),
  ("let binds nothing beside a hole", "let (x, ?) = (1, 2) in x", None),
  ("labels", "let (a=x, b=?) = (a=1, b=2) in x", None),
  ("let of a function", "let ? = fun x -> x in 3", None),
  (
    "undecided operand",
    "(let ? = 5 in 1) + (1 + 1)",
    Some("(let ? = 5 in 1) + 2"),
  ),
  /* functions */
  ("function", "(fun ? -> 1)(5)", None),
  (
    "function evaluates the argument only",
    "(fun ? -> 5 * 6)(2 * 3)",
    Some("(fun ? -> 5 * 6)(6)"),
  ),
  ("several arguments", "(fun (?, y) -> y)(1, 2)", None),
  ("curried", "let f(x)(?) = x in f(4)(5)", Some("(fun ? -> 4)(5)")),
  (
    "polymorphic function",
    "(typfun A -> fun ? -> 1)@<Int>(5)",
    Some("(fun ? -> 1)(5)"),
  ),
  (
    "casts around a function",
    "let f : Int -> Int = fun ? -> 1 in f(5)",
    Some("(fun (? : Int) -> (1 : Int))(5)"),
  ),
  /* modules */
  (
    "module hole",
    "module ? = { let x = 2 } in 5 * 6",
    Some("let ? = { let x = 2 } in 5 * 6"),
  ),
  (
    "module hole beside shadowed module",
    "module m = { let x = 1 } in module ? = { let x = 2 } in m.x",
    Some("let ? = { let x = 2 } in { let x = 1 }.x"),
  ),
  (
    "module hole inside module",
    "{ module ? = { let x = 1 }; let y = 2 }",
    Some("{ let ? = { let x = 1 }; let y = 2 }"),
  ),
];

/* The evaluator and the stepper both give the result, and evaluating it again
   leaves it as it is. */
let result_tests =
  List.map(programs, ~f=((name, program, result)) =>
    test_case(
      name,
      `Quick,
      () => {
        let expected = parse_exp(Option.value(result, ~default=program));
        let elaborated = elaborate(parse_exp(program));
        let same = testable_exp(~ignore_constructor_types=true, ());
        let value = evaluate(elaborated);
        check(same, "evaluated", expected, value);
        check(same, "evaluated again", expected, evaluate(value));
        switch (full_small_step_reduction(elaborated)) {
        | LimitedCompleted((stepped, _)) =>
          check(same, "stepped", expected, stepped)
        | StepLimitExceeded => fail("the stepper does not stop")
        };
      },
    )
  );

/* Recursion stops at a hole. The results hold fixpoints, so only the end of
   evaluation is checked. */
let recursion_tests =
  [
    "let f : Int -> Int = fun ? -> f(1) in f(2)",
    "let f : Int -> Int = fun x -> case x | 0 => 0 | ? => f(x - 1) end in f(2)",
    "let ? : Int -> Int = fun x -> x in 3",
    "let (f, g) = (fun ? -> g(1), fun x -> f(x)) in g(3)",
    "let (f, g, ?) = (fun x -> g(x), fun x -> f(x), 1) in f(3)",
  ]
  |> List.map(~f=program =>
       test_case("recursion: " ++ program, `Quick, () =>
         switch (
           Evaluator.evaluate_and_limit(
             ~env=Builtins.env_for_evaluator(),
             ~step_limit=1000,
             elaborate(parse_exp(program)),
           ),
           full_small_step_reduction(elaborate(parse_exp(program))),
         ) {
         | (LimitedCompleted(_), LimitedCompleted(_)) => ()
         | (StepLimitExceeded, _)
         | (_, StepLimitExceeded) => fail("does not stop")
         }
       )
     );

/* The stepper has no builtins. */
let builtin_tests = [
  test_case("map", `Quick, () =>
    parse_and_evaluate_test(
      "[(fun ? -> 1)(1), (fun ? -> 1)(2)]",
      "map([1, 2], fun ? -> 1)",
    )
  ),
];

let test_status_tests =
  [
    "test (case 5 | ? => true end) end",
    "test let ? = 5 in true end",
    "test (fun ? -> true)(5) end",
  ]
  |> List.map(~f=program =>
       test_case(
         "undecided: " ++ program,
         `Quick,
         () => {
           let (_, state) =
             Evaluator.evaluate(
               ~env=Builtins.env_for_evaluator(),
               elaborate(parse_exp(program)),
             );
           let results =
             TestResults.mk_results(EvaluatorState.get_tests(state));
           check(
             list(int),
             "passing, failing, unfinished",
             [0, 0, 1],
             [results.passing, results.failing, results.unfinished],
           );
         },
       )
     );

/* What was not evaluated has no samples, and neither have the parts of an
   undecided pattern that match. */
let probe_tests =
  Test_Evaluator_Probes.[
    probe_line_test(
      "probe on the scrutinee",
      "case ^^probe(1 + 1) | ? => 1 end",
      [(0, ["2"])],
    ),
    probe_line_test(
      "probe inside the branch",
      "case 5 | ? => ^^probe(1 + 1) end",
      [(0, [])],
    ),
    probe_line_test(
      "probe inside the body",
      "let ? = 5 in ^^probe(1 + 1)",
      [(0, [])],
    ),
    probe_line_test(
      "probe on a variable beside the hole",
      "let (^^probe(x), ?) = (1, 2) in x",
      [(0, [])],
    ),
    probe_line_test(
      "probe on the same variable without the hole",
      "let (^^probe(x), _) = (1, 2) in x",
      [(0, ["1"])],
    ),
    probe_line_test(
      "probe on a variable beside a label hole",
      "case (a=1, b=2) | (?=x, b=^^probe(y)) => y end",
      [(0, [])],
    ),
    probe_line_test(
      "probe on the whole pattern",
      "case (1, 2) | ^^probe((x, ?)) => x end",
      [(0, [])],
    ),
    probe_line_test(
      "probe on the whole case",
      "^^probe(case 5 | ? => 1 end)",
      [(0, ["case 5 | ? => 1 end"])],
    ),
    probe_line_test(
      "probe below",
      "((let ? = 5 in 1),\n^^probe(1 + 1))",
      [(1, ["2"])],
    ),
  ];

let tests = (
  "Evaluator.PatternHoles",
  result_tests
  @ recursion_tests
  @ builtin_tests
  @ test_status_tests
  @ probe_tests,
);
