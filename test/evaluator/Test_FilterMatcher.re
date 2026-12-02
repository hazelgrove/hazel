open Alcotest;
open Language;

let elaborate = (code: string): Exp.t =>
  Test_Evaluator_Prelude.(elaborate(parse_exp(code)));

/* The pattern of the filter [code] starts with */
let filter_pattern = (code: string): Exp.t =>
  switch (elaborate(code).term) {
  | Filter(Filter({pat, _}), _) => pat
  | _ => failf("not a filter: %s", code)
  };

let matches = (pattern: string, exp: string): bool =>
  FilterMatcher.matches_exp(
    ~denv=Environment.empty,
    elaborate(exp),
    ~fenv=Environment.empty,
    filter_pattern(pattern ++ " in 0"),
  );

let check_matches = (name, expected, pattern, exp) =>
  test_case(name, `Quick, () =>
    check(
      bool,
      pattern ++ " against " ++ exp,
      expected,
      matches(pattern, exp),
    )
  );

let tests = (
  "FilterMatcher",
  [
    check_matches("$e matches any expression", true, "pause $e", "1 + 2"),
    check_matches(
      "$e matches an unevaluated operand",
      true,
      "pause $e + $e",
      "(1 + 2) + 3",
    ),
    check_matches("$v matches a value", true, "pause $v + $v", "1 + 2"),
    check_matches(
      "$v does not match an unevaluated operand",
      false,
      "pause $v + $v",
      "(1 + 2) + 3",
    ),
  ],
);
