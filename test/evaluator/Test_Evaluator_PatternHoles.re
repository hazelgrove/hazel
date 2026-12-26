open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* Evaluation at a pattern hole: it acts as `_`, unless a later branch may match
   too, and then the `case` waits (PatternMatch.take_branch). An undecided match
   is final: no later branch is tried and no body is evaluated. */

/* A program and its result, or None if it is final as it is */
let programs: list((string, string, option(string))) = [
  /* case */
  ("hole first", "case 5 | ? => 7 | _ => 8 end", None),
  ("hole last", "case 5 | 0 => 1 | ? => 2 end", Some("2")),
  ("only a hole", "case 5 | ? => 1 end", Some("1")),
  (
    "no later branch matches",
    "case 5 | ? => 1 | 6 => 2 | 7 => 3 end",
    Some("1"),
  ),
  ("two holes", "case 5 | ? => 1 | ? => 2 end", None),
  (
    "hole for the head",
    "case [1, 2] | ?::rest => 7 | [] => 0 end",
    Some("7"),
  ),
  (
    "hole for the head, last",
    "case [1, 2] | [] => 0 | ?::rest => 7 end",
    Some("7"),
  ),
  (
    "hole for the head, before a wildcard",
    "case [1, 2] | ?::rest => 7 | _ => 0 end",
    None,
  ),
  (
    "names beside the hole",
    "case [1, 2] | ?::rest => rest | [] => [] end",
    Some("[2]"),
  ),
  (
    "undecided value beside a hole",
    "case (1, (? : Int)) | (?, 2) => 1 end",
    None,
  ),
  (
    "later branch undecided for its value",
    "case (1, (? : Int)) | (?, _) => 1 | (1, 2) => 2 end",
    None,
  ),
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
  ("hole against a hole", "case ? | ? => 1 end", Some("1")),
  (
    "constructor argument",
    "type T = A + B(Int) in case B(3) | A => 0 | B(?) => 1 end",
    Some("1"),
  ),
  (
    "other constructor",
    "type T = A + B(Int) in case A | B(?) => 1 | _ => 2 end",
    Some("2"),
  ),
  (
    "case evaluates the scrutinee only",
    "case 1 + 1 | ? => 5 * 6 | _ => 7 * 8 end",
    Some("case 2 | ? => 5 * 6 | _ => 7 * 8 end"),
  ),
  /* "Live Pattern Matching with Typed Holes" (Yuan et al., OOPSLA 2023),
     Fig. 4a (one recursive call unfolded) and 4b, and the fillings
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
  ("let", "let ? = 5 in let y = 6 in y * 2", Some("12")),
  /* The name that the hole is filled with may hide this one. */
  (
    "let reads an outer name",
    "let x = 1 in let ? = 2 in x + 10",
    Some("11"),
  ),
  ("let beside a hole", "let (x, ?) = (1, 2) in x", Some("1")),
  ("let that does not match", "let (1, ?) = (2, 3) in 4", None),
  ("labels", "let (a=x, b=?) = (a=1, b=2) in x", Some("1")),
  ("let of a function", "let ? = fun x -> x in 3", Some("3")),
  (
    "let of a recursive function",
    "let ? : Int -> Int = fun x -> x in 3",
    Some("3"),
  ),
  (
    "undecided operand",
    "(case 5 | ? => 1 | _ => 2 end) + (1 + 1)",
    Some("(case 5 | ? => 1 | _ => 2 end) + 2"),
  ),
  /* functions */
  ("function", "(fun ? -> 3)(4)", Some("3")),
  ("several arguments", "(fun (?, y) -> y)(1, 2)", Some("2")),
  ("curried", "let f(x)(?) = x in f(4)(5)", Some("4")),
  ("polymorphic function", "(typfun A -> fun ? -> 1)@<Int>(5)", Some("1")),
  (
    "casts around a function",
    "let f : Int -> Int = fun ? -> 1 in f(5)",
    Some("1"),
  ),
  (
    "recursion that a hole ends",
    "let f : Int -> Int = fun x -> case x | 0 => 0 | ? => f(x - 1) end in f(2)",
    Some("0"),
  ),
  /* modules */
  ("module hole", "module ? = { let x = 2 } in 5 * 6", Some("30")),
  (
    "module hole beside shadowed module",
    "module m = { let x = 1 } in module ? = { let x = 2 } in m.x",
    Some("1"),
  ),
  (
    "module hole inside module",
    "{ module ? = { let x = 1 }; let y = 2 }",
    Some("(y=2)"),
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

/* A recursive function while its base case is being written. With the hole as
   `_` it would give 1. The result holds a fixpoint, so only its form is
   checked. */
let recursion_test =
  test_case(
    "recursion waits while a hole decides whether it ends",
    `Quick,
    () => {
      let exp =
        elaborate(
          parse_exp(
            "let fact = fun n -> case n | ? => 1 | _ => n * fact(n - 1) end in fact(5)",
          ),
        );
      let waits_at_5 = (d: Exp.t) =>
        switch (Exp.strip_wrappers(d).term) {
        | Match({ term: Atom(Int(n)), _ }, [_, _]) =>
          Bigint.equal(n, Bigint.of_int(5))
        /* Any other form is no waiting case. */
        | _ => false
        };
      check(bool, "evaluated", true, waits_at_5(evaluate(exp)));
      switch (full_small_step_reduction(exp)) {
      | LimitedCompleted((stepped, _)) =>
        check(bool, "stepped", true, waits_at_5(stepped))
      | StepLimitExceeded => fail("the stepper does not stop")
      };
    },
  );

/* The stepper has no builtins. */
let builtin_tests = [
  test_case("map", `Quick, () =>
    parse_and_evaluate_test("[1, 1]", "map([1, 2], fun ? -> 1)")
  ),
];

let test_status_tests =
  [
    ("test (case 5 | ? => true | _ => false end) end", [0, 0, 1]),
    ("test (case 5 | ? => true end) end", [1, 0, 0]),
    ("test let ? = 5 in false end", [0, 1, 0]),
  ]
  |> List.map(~f=((program, expected)) =>
       test_case(
         "status of " ++ program,
         `Quick,
         () => {
           let (_, state) =
             Evaluator.evaluate(
               ~env=Builtins.env_init,
               elaborate(parse_exp(program)),
             );
           let results =
             TestResults.mk_results(EvaluatorState.get_tests(state));
           check(
             list(int),
             "passing, failing, unfinished",
             expected,
             [results.passing, results.failing, results.unfinished],
           );
         },
       )
     );

/* The body of a `let` with a hole has samples. What was not evaluated has none,
   and neither have the parts that match of a pattern that is not taken. */
let probe_tests =
  Test_Evaluator_Probes.[
    probe_line_test(
      "probe inside the body",
      "let ? = 5 in ^^probe(1 + 1)",
      [(0, ["2"])],
    ),
    probe_line_test(
      "probe inside the body of a function",
      "(fun ? -> ^^probe(1 + 1))(5)",
      [(0, ["2"])],
    ),
    probe_line_test(
      "probe inside the branch",
      "case 5 | ? => ^^probe(1 + 1) end",
      [(0, ["2"])],
    ),
    probe_line_test(
      "probe on a variable beside the hole",
      "let (^^probe(x), ?) = (1, 2) in x",
      [(0, ["1"])],
    ),
    probe_line_test(
      "probe on the whole pattern",
      "case (1, 2) | ^^probe((x, ?)) => x end",
      [(0, ["(1, 2)"])],
    ),
    probe_line_test(
      "probe on the scrutinee of a case that waits",
      "case ^^probe(1 + 1) | ? => 1 | _ => 2 end",
      [(0, ["2"])],
    ),
    probe_line_test(
      "probe inside a branch that waits",
      "case 5 | ? => ^^probe(1 + 1) | _ => 2 end",
      [(0, [])],
    ),
    probe_line_test(
      "probe on a variable of a branch that waits",
      "case (1, 2) | (^^probe(x), ?) => x | _ => 0 end",
      [(0, [])],
    ),
    probe_line_test(
      "probe on a variable of the later branch",
      "case (1, 2) | (?, x) => x | (^^probe(y), _) => y end",
      [(0, [])],
    ),
    probe_line_test(
      "probe on a variable beside a label hole",
      "case (a=1, b=2) | (?=x, b=^^probe(y)) => y end",
      [(0, [])],
    ),
    probe_line_test(
      "probe on a case that waits",
      "^^probe(case 5 | ? => 1 | _ => 2 end)",
      [(0, ["case 5 | ? => 1| _ => 2 end"])],
    ),
  ];

/* Random programs with holes in their patterns */

let with_wilds: Exp.t => Exp.t =
  Exp.map_term(~f_pat=(continue, p: Pat.t) =>
    switch (p.term) {
    | EmptyHole => {
        ...p,
        term: Wild,
      }
    /* The programs have no other holes in patterns. */
    | _ => continue(p)
    }
  );

/* Whether a match in the result waits, outside of functions: these have not
   been evaluated. */
let has_case = (d: Exp.t): bool => {
  let found = ref(false);
  let f_exp = (continue, e: Exp.t) =>
    switch (e.term) {
    | Fun(_)
    | TypFun(_)
    | FixF(_) => e
    | Match(_) =>
      found := true;
      e;
    /* Any other form waits only if a part of it does. */
    | _ => continue(e)
    };
  ignore(Exp.map_term(~f_exp, d));
  found^;
};

let arb_program =
  QCheck.make(~print=Fn.id, Test_Evaluator_IncrTypes.gen_program);
let run = exp =>
  switch (
    Evaluator.evaluate_and_limit(
      ~env=Builtins.env_init,
      ~step_limit=100_000,
      elaborate(exp),
    )
  ) {
  | LimitedCompleted((d, _)) => Some(d)
  | StepLimitExceeded => None
  };

let laws =
  List.concat([
    QuickAndSlow.law(
      ~quick=10,
      ~count=400,
      "A program that gives a value gives it with wildcards for its holes",
      arb_program,
      src => {
        let exp = Test_Evaluator_IncrTypes.parse(src);
        switch (run(exp)) {
        | Some(d) when !has_case(d) =>
          switch (run(with_wilds(exp))) {
          | Some(d') =>
            check(
              Test_Evaluator_IncrTypes.testable_as_shown,
              src,
              with_wilds(d),
              with_wilds(d'),
            );
            true;
          | None => false
          }
        | Some(_)
        | None => QCheck.assume_fail()
        };
      },
    ),
    /* Only in a full run: the quick one compares the two on `programs`. */
    [
      QCheck_alcotest.to_alcotest(
        ~speed_level=`Slow,
        QCheck.Test.make(
          ~name=
            "The stepper and the evaluator agree on programs with pattern holes",
          ~count=200,
          ~max_gen=2000,
          arb_program,
          src
          /* The stepper has no builtins, and fills in the variables that a
             derivation term quotes at another time than the evaluator. */
          =>
            if (List.exists(["map(", "$"], ~f=substring =>
                  String.is_substring(src, ~substring)
                )) {
              QCheck.assume_fail();
            } else {
              check_evaluator_stepper_consistent(
                ~step_limit=1000,
                ~testable=
                  testable(
                    Fmt.using(QCheck_Util.show_core_exp, Fmt.string),
                    Equality.ignoring_ascriptions.exp,
                  ),
                ~msg=src,
                ~require_comparison=false,
                Test_Evaluator_IncrTypes.parse(src),
              );
              true;
            }
          ),
      ),
    ],
  ]);

let tests = (
  "Evaluator.PatternHoles",
  result_tests
  @ [recursion_test]
  @ builtin_tests
  @ test_status_tests
  @ probe_tests
  @ laws,
);
