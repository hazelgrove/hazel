open Alcotest;
open Test_Evaluator_Prelude;

/* Module dynamics tests - Phase 1 implementation */

/* Test empty module evaluates to empty tuple */
let test_empty_module =
  test_case("Empty module evaluates to unit", `Quick, () => {
    parse_and_evaluate_test("()", {|{}|})
  });

/* Test single binding module */
let test_single_binding =
  test_case("Single binding module", `Quick, () => {
    parse_and_evaluate_test("(x=1)", {|{ let x = 1 }|})
  });

/* Test multiple bindings module */
let test_multiple_bindings =
  test_case("Multiple bindings module", `Quick, () => {
    parse_and_evaluate_test(
      {|(x=1, y="hello")|},
      {|{ let x = 1; let y = "hello" }|},
    )
  });

/* Test shadowing - only last value exported */
let test_shadowing =
  test_case("Shadowed binding exports last value", `Quick, () => {
    parse_and_evaluate_test(
      {|(x="hello")|},
      {|{ let x = 1; let x = "hello" }|},
    )
  });

/* Test accessing module binding via dot */
let test_module_access =
  test_case("Access module binding", `Quick, () => {
    parse_and_evaluate_test("1", {|{ let x = 1 }.x|})
  });

/* Test module used as labeled tuple */
let test_module_as_tuple =
  test_case("Module as labeled tuple", `Quick, () => {
    parse_and_evaluate_test(
      "3",
      {|let point = { let x = 1; let y = 2 } in point.x + point.y|},
    )
  });

/* Test bare expression side effect */
let test_bare_expression =
  test_case("Bare expression evaluated", `Quick, () => {
    parse_and_evaluate_test("(x=2)", {|{ 1 + 1; let x = 2 }|})
  });

/* Test module with function binding */
let test_module_with_function =
  test_case("Module with function binding", `Quick, () => {
    parse_and_evaluate_test(
      "11",
      {|{ let f = fun x -> x + 1; let result = f(10) }.result|},
    )
  });

/* Test module bindings can refer to earlier bindings */
let test_sequential_bindings =
  test_case("Sequential bindings can refer to earlier ones", `Quick, () => {
    parse_and_evaluate_test("(x=1, y=2)", {|{ let x = 1; let y = x + 1 }|})
  });

/* Test type alias in module */
let test_type_alias =
  test_case("Type alias in module", `Quick, () => {
    parse_and_evaluate_test("(x=42)", {|{ type T = Int; let x = 42 : T }|})
  });

/* ===== MODULE KEYWORD TESTS ===== */

/* Test module keyword with lowercase name in exp context */
let test_module_keyword_lowercase =
  test_case("Module keyword with lowercase name", `Quick, () => {
    parse_and_evaluate_test("1", {|module m = { let x = 1 } in m.x|})
  });

/* Test module keyword with capitalized name in exp context */
let test_module_keyword_capitalized =
  test_case("Module keyword with capitalized name", `Quick, () => {
    parse_and_evaluate_test(
      "3",
      {|module M = { let x = 1; let y = 2 } in M.x + M.y|},
    )
  });

/* Test module keyword inside module body */
let test_module_keyword_in_mod =
  test_case("Module keyword inside module body", `Quick, () => {
    parse_and_evaluate_test(
      "42",
      {|{ module Inner = { let z = 42 }; let r = Inner.z }.r|},
    )
  });

/* Test nested module keyword with capitalized inner name */
let test_nested_module_keyword =
  test_case("Nested module keyword", `Quick, () => {
    parse_and_evaluate_test(
      "10",
      {|module Outer = { module Inner = { let x = 10 } } in Outer.Inner.x|},
    )
  });

/* Test module keyword with type annotation */
let test_module_keyword_annotated =
  test_case("Module keyword with annotation", `Quick, () => {
    parse_and_evaluate_test(
      "1",
      {|module M : (x=Int) = { let x = 1 } in M.x|},
    )
  });

/* Test module keyword with sig annotation */
let test_module_keyword_sig_annotated =
  test_case("Module keyword with sig annotation", `Quick, () => {
    parse_and_evaluate_test(
      "42",
      {|module M : { let x : Int } = { let x = 42 } in M.x|},
    )
  });

let test_module_in_sig =
  test_case("Module in a signature", `Quick, () => {
    parse_and_evaluate_test(
      "42",
      {|module M : { module N : { let x : Int } } = { module N = { let x = 42 } } in M.N.x|},
    )
  });

/* Its one value is `x`, not a tuple to be labeled `x`. */
let test_module_of_one_value =
  test_case(
    "Module of one value, bound with its signature",
    `Quick,
    () => {
      parse_and_evaluate_test(
        "42",
        {|let m : { let x : Int } = { let x = 42 } in m.x|},
      );
      parse_and_evaluate_test(
        "42",
        {|let m : { let n : { let x : Int }; let y : Int } = { let n = { let x = 42 }; let y = 1 } in m.n.x|},
      );
      parse_and_evaluate_test(
        "42",
        {|let m = { let x = 42 } in let n : { let x : Int } = m in n.x|},
      );
      parse_and_evaluate_test(
        "42",
        {|let n : { let x : Int } = if true then { let x = 42 } else { let x = 0 } in n.x|},
      );
      parse_and_evaluate_test(
        "1",
        {|let x : (a=(y=Int)) = (a={ let y = 1 }) in x.a.y|},
      );
      parse_and_evaluate_test(
        "1",
        {|let x : (a=(y=Int), b=Int) = ({ let y = 1 }, 2) in x.a.y|},
      );
    },
  );

let tests = (
  "Evaluator.Modules",
  [
    test_empty_module,
    test_single_binding,
    test_multiple_bindings,
    test_shadowing,
    test_module_access,
    test_module_as_tuple,
    test_bare_expression,
    test_module_with_function,
    test_sequential_bindings,
    test_type_alias,
    /* Elaborated at the later `B`'s type, the value would be cast to it. */
    test_case(
      "Constructors of a sum named again after they are reused", `Quick, () =>
      parse_and_evaluate_test(
        "3",
        {|module M = { type T = + A + B(Int) } in type V = + B(Bool) in type U = M.T in case B(3) | A => 0 | B(n) => n end|},
      )
    ),
    test_case(
      "The definition of an item keeps the casts of its annotations",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "(true : Int)",
        {|module M = { let y = let x : Int = (true : ?) in x } in M.y|},
      )
    ),
    test_case("Nested modules", `Quick, () => {
      parse_and_evaluate_test("(m=(y=1))", {|{ let m = { let y = 1 } }|})
    }),
    /* Module keyword tests */
    test_module_keyword_lowercase,
    test_module_keyword_capitalized,
    test_module_keyword_in_mod,
    test_nested_module_keyword,
    test_module_keyword_annotated,
    test_module_keyword_sig_annotated,
    test_module_in_sig,
    test_module_of_one_value,
    test_case(
      "A module member names its whole value",
      `Quick,
      () => {
        parse_and_evaluate_test("3", "module M = { let a = (a=3) } in M.a.a");
        parse_and_evaluate_test(
          "3",
          "module M = { let (a) = (a=3) } in M.a.a",
        );
        parse_and_evaluate_test(
          "1",
          "module M = { module M = { let a = 1 } } in M.M.a",
        );
      },
    ),
    /* Evaluation gives copies new ids. */
    test_case(
      "A copy keeps what marks a module's name and a member",
      `Quick,
      () => {
        open Language;
        let marks = p => (MPat.names_module(p), MPat.binds_whole(p));
        let copied = (p: Pat.t) =>
          switch (
            Exp.replace_all_ids(
              Exp.fresh(
                Let(p, Exp.fresh(EmptyHole), Exp.fresh(EmptyHole)),
              ),
            ).
              term
          ) {
          | Let(copy, _, _) =>
            check(
              bool,
              "another id",
              false,
              Id.equal(Pat.rep_id(p), Pat.rep_id(copy)),
            );
            copy;
          | _ => fail("no let")
          };
        let name = Pat.fresh(Var("x"));
        List.iter(
          [
            (
              "a module's name",
              (true, true),
              MPat.to_pat(MPat.temp(Var("x"))),
            ),
            ("a member", (false, true), MPat.mark_member(name)),
            ("any other name", (false, false), name),
          ],
          ~f=((what, expected, p)) => {
            check(pair(bool, bool), what, expected, marks(p));
            check(
              pair(bool, bool),
              what ++ ", copied twice",
              expected,
              marks(copied(copied(p))),
            );
          },
        );
      },
    ),
  ],
);
