open Alcotest;

let parse_exp = (s: string) => {
  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
  | Some(e) => e
  | None => Alcotest.fail("Failed to parse expression: " ++ s)
  };
};

let match_check_terms =
    (
      ~info_map=Language.Statics.Map.empty,
      ~ctx_in=[],
      ~name,
      exp_r',
      exp',
      expected,
      (),
    ) =>
  check(
    testable(
      Fmt.using(
        fun
        | None => "None"
        | Some(x) => Language.MatchExp.show_match_ctx(x),
        Fmt.string,
      ),
      Option.equal((l1, l2) =>
        List.for_all2_exn(
          l1, l2, ~f=((str1, (typ1, opt1)), (str2, (typ2, opt2))) =>
          String.equal(str1, str2)
          && Language.Typ.fast_equal(typ1, typ2)
          && Option.equal(Language.Exp.fast_equal, opt1, opt2)
        )
      ),
    ),
    name,
    expected,
    Language.MatchExp.match_exp(
      ~info_map,
      ~exp_env=Language.Environment.empty,
      ~exp_r_ctx=ctx_in,
      exp_r',
      exp',
    ),
  );

let match_check = (~info_map=?, ~ctx_in=?, exp_r, exp, expected, ()) =>
  match_check_terms(
    ~info_map?,
    ~ctx_in?,
    ~name=exp_r ++ " against " ++ exp,
    parse_exp(exp_r),
    parse_exp(exp),
    expected,
    (),
  );

open Language.IdTagged.FreshGrammar;
open Exp;

let hole_typ = Typ.unknown(Internal);

let tests = [
  (
    "MatchExp",
    [
      test_case(
        "Match a variable",
        `Quick,
        match_check(
          ~ctx_in=[("x", (hole_typ, None))],
          "x",
          "y",
          Some([("x", (hole_typ, Some(var("y"))))]),
        ),
      ),
      test_case(
        "Doesn't resolve if different",
        `Quick,
        match_check(
          ~ctx_in=[("x", (hole_typ, None))],
          "(x, x)",
          "(y, z)",
          None,
        ),
      ),
      test_case(
        "Does resolve if same",
        `Quick,
        match_check(
          ~ctx_in=[("x", (hole_typ, None))],
          "(x, x)",
          "(y, y)",
          Some([("x", (hole_typ, Some(var("y"))))]),
        ),
      ),
      test_case(
        "alpha equivalence",
        `Quick,
        match_check(
          ~ctx_in=[("x", (hole_typ, None))],
          "fun u -> (x, u)",
          "fun v -> (y, v)",
          Some([("x", (hole_typ, Some(var("y"))))]),
        ),
      ),
      test_case(
        "A rule variable doesn't capture a variable the rule binds",
        `Quick,
        match_check(
          ~ctx_in=[("x", (hole_typ, None))],
          "fun u -> x",
          "fun v -> v + 1",
          None,
        ),
      ),
      test_case(
        "_ is alpha-equivalent to an unused variable",
        `Quick,
        () => {
          match_check("fun _ -> 1", "fun x -> 1", Some([]), ());
          match_check("fun x -> 1", "fun _ -> 1", Some([]), ());
        },
      ),
      test_case(
        "_ isn't alpha-equivalent to a used variable",
        `Quick,
        () => {
          match_check("fun _ -> 1", "fun x -> x", None, ());
          match_check("fun x -> x", "fun _ -> 1", None, ());
        },
      ),
      test_case(
        "A free name doesn't equal the variable opposite _",
        `Quick,
        () => {
          match_check("fun _ -> x", "fun x -> x", None, ());
          match_check("fun x -> x", "fun _ -> x", None, ());
          match_check(
            ~ctx_in=[("x", (hole_typ, None))],
            "fun _ -> x",
            "fun x -> x",
            None,
            (),
          );
        },
      ),
      test_case(
        "Let alpha equivalence",
        `Quick,
        match_check(
          ~ctx_in=[("x", (hole_typ, None))],
          "let u = 1 in x",
          "let v = 1 in 5",
          Some([("x", (hole_typ, Some(int(5))))]),
        ),
      ),
      test_case(
        "Shadowing",
        `Quick,
        match_check(
          ~ctx_in=[("x", (hole_typ, None))],
          "let x = 1 in x",
          "let x = 1 in x",
          Some([("x", (hole_typ, None))]),
        ),
      ),
      test_case(
        "Shadow alpha equivalence",
        `Quick,
        match_check(
          ~ctx_in=[("x", (hole_typ, None))],
          "let x = 1 in x",
          "let y = 1 in y",
          Some([("x", (hole_typ, None))]),
        ),
      ),
      test_case(
        "deep alpha equivalence",
        `Quick,
        match_check(
          ~ctx_in=[("x", (hole_typ, None))],
          "fun (x,y,(z,w)) -> (x,y,z,w)",
          "fun (a,b,(c,d)) -> (a,b,c,d)",
          Some([("x", (hole_typ, None))]),
        ),
      ),
      test_case(
        "ignores casts",
        `Quick,
        match_check("x", "x: Int", Some([])),
      ),
      test_case(
        "Nested function alpha equivalence",
        `Quick,
        match_check(
          ~ctx_in=[("x", (hole_typ, None))],
          "fun u -> fun v -> (x, u, v)",
          "fun a -> fun b -> (y, a, b)",
          Some([("x", (hole_typ, Some(var("y"))))]),
        ),
      ),
      test_case(
        "FixF alpha equivalence",
        `Quick,
        match_check(
          ~ctx_in=[("x", (hole_typ, None))],
          "fix f -> fun n -> x",
          "fix g -> fun m -> y",
          Some([("x", (hole_typ, Some(var("y"))))]),
        ),
      ),
      test_case(
        "Match expression alpha equivalence",
        `Quick,
        match_check(
          ~ctx_in=[("x", (hole_typ, None))],
          "case z | u => (x, u) end",
          "case z | v => (y, v) end",
          Some([("x", (hole_typ, Some(var("y"))))]),
        ),
      ),
      test_case(
        "Match equality with shadowing 1",
        `Quick,
        match_check(
          ~ctx_in=[("x", (hole_typ, None))],
          "x == x",
          "[x] == [x]",
          Some([("x", (hole_typ, Some(list_lit([var("x")]))))]),
        ),
      ),
      test_case(
        "Match equality with shadowing 2",
        `Quick,
        match_check(
          ~ctx_in=[("x", (hole_typ, None))],
          "x == x",
          "x == x",
          Some([("x", (hole_typ, Some(var("x"))))]),
        ),
      ),
      /* Float literals match by bits (`Atom.same`), as `==` compares them.
         In an expression `-0.0` is a negation, so build the literals. */
      test_case(
        "Float literals match by bits",
        `Quick,
        () => {
          match_check_terms(
            ~name="0.0 against 0.0",
            float(0.0),
            float(0.0),
            Some([]),
            (),
          );
          match_check_terms(
            ~name="0.0 against -0.0",
            float(0.0),
            float(-0.0),
            None,
            (),
          );
          match_check_terms(
            ~name="nan against nan",
            float(Float.nan),
            float(Float.nan),
            Some([]),
            (),
          );
        },
      ),
      /* In a pattern `-0.0` is a literal. */
      test_case(
        "Float patterns match by bits",
        `Quick,
        () => {
          match_check(
            ~ctx_in=[("x", (hole_typ, None))],
            "case z | -0.0 => x | _ => 0 end",
            "case z | -0.0 => y | _ => 0 end",
            Some([("x", (hole_typ, Some(var("y"))))]),
            (),
          );
          match_check(
            ~ctx_in=[("x", (hole_typ, None))],
            "case z | 0.0 => x | _ => 0 end",
            "case z | -0.0 => y | _ => 0 end",
            None,
            (),
          );
        },
      ),
    ],
  ),
];

/* ---- Wildcards in selectors ------------------------------------------
 *
 * `$e` matches any expression and `$v` any value, and occurrences are
 * independent, exactly as in stepper filters.
 */

let pattern_check = (~env=Language.Environment.empty, pat, exp, expected, ()) =>
  check(
    Alcotest.bool,
    pat ++ " matches " ++ exp,
    expected,
    Language.MatchExp.matches_pattern(~env, parse_exp(pat), parse_exp(exp)),
  );

/* `Occurrence.nth_pattern` indexes among pattern matches. Returns the
 * matched subterm rendered back to a string for easy comparison. */
let nth_pat_check = (pat, n, target, expected: option(string), ()) => {
  let matched =
    Language.Occurrence.nth_pattern(parse_exp(pat), n, parse_exp(target));
  switch (expected, matched) {
  | (None, None) =>
    check(
      Alcotest.bool,
      pat ++ " has no match #" ++ string_of_int(n),
      true,
      true,
    )
  | (Some(exp), Some(got)) =>
    if (!Language.Exp.fast_equal(got, parse_exp(exp))) {
      Alcotest.fail(
        pat
        ++ " match #"
        ++ string_of_int(n)
        ++ ": expected "
        ++ exp
        ++ " but got "
        ++ Language.Exp.show(got),
      );
    }
  | (Some(exp), None) =>
    Alcotest.fail("expected match " ++ exp ++ " for " ++ pat)
  | (None, Some(_)) => Alcotest.fail("expected no match for " ++ pat)
  };
};

/* For a metavariable-free target, the dispatcher the checker uses has to
 * agree with the exact-match `Occurrence.nth` lookup. */
let ground_regression_check = (target, n, goal, ()) => {
  let target' = parse_exp(target);
  let goal' = parse_exp(goal);
  let old = Language.Occurrence.nth(target', n, goal');
  let new_ = Language.Occurrence.nth_target(target', n, goal');
  check(
    Alcotest.bool,
    "ground target `" ++ target ++ "` #" ++ string_of_int(n) ++ " unchanged",
    true,
    Option.equal(Language.Exp.fast_equal, old, new_),
  );
};

let pattern_tests = [
  (
    "Selector wildcards",
    [
      /* $e: any expression, and non-linear. */
      test_case(
        "$e matches a literal",
        `Quick,
        pattern_check("$e", "1", true),
      ),
      test_case(
        "$e matches a compound expression",
        `Quick,
        pattern_check("$e", "1 + 2", true),
      ),
      test_case(
        "$e == $e matches a reflexive equation",
        `Quick,
        pattern_check("$e == $e", "1 == 1", true),
      ),
      test_case(
        "$e is non-linear: sides need not agree",
        `Quick,
        pattern_check("$e == $e", "1 == 2", true),
      ),
      test_case(
        "$e still respects the surrounding structure",
        `Quick,
        pattern_check("$e == $e", "1 + 2", false),
      ),
      /* $v: any value. */
      test_case(
        "$v matches a value",
        `Quick,
        pattern_check("$v + $v", "1 + 2", true),
      ),
      test_case(
        "$v rejects a non-value operand",
        `Quick,
        pattern_check("$v + $v", "(1 + 2) + 4", false),
      ),
      test_case(
        "$e accepts where $v rejects",
        `Quick,
        pattern_check("$e + $e", "(1 + 2) + 4", true),
      ),
      /* Ground patterns are the degenerate case. */
      test_case(
        "a ground pattern matches only itself",
        `Quick,
        pattern_check("1 + 2", "1 + 2", true),
      ),
      test_case(
        "a ground pattern rejects a different term",
        `Quick,
        pattern_check("1 + 2", "1 + 3", false),
      ),
      /* A focus's `at n` indexes among pattern matches.
       * 1. The match is the parenthesized node: pattern matching
       *    ignores parens, so the outermost matching node is `(1 + 2)`
       *    itself, which is also the node the exact-match lookup
       *    returns.
       * 2. Matches count left to right in the source. `nth_pattern` uses
       *    the same traversal as `Occurrence.nth`, so `at n` counts
       *    pattern matches in the order it counts exact occurrences. */
      test_case(
        "nth_exp_pat: first $v + $v match",
        `Quick,
        nth_pat_check("$v + $v", 0, "(1 + 2) + (3 + 4)", Some("(1 + 2)")),
      ),
      test_case(
        "nth_exp_pat: second $v + $v match",
        `Quick,
        nth_pat_check("$v + $v", 1, "(1 + 2) + (3 + 4)", Some("(3 + 4)")),
      ),
      test_case(
        "nth_exp_pat: no third match",
        `Quick,
        nth_pat_check("$v + $v", 2, "(1 + 2) + (3 + 4)", None),
      ),
      test_case(
        "nth_exp_pat: $e + $e takes the outermost sum first",
        `Quick,
        nth_pat_check(
          "$e + $e",
          0,
          "(1 + 2) + (3 + 4)",
          Some("(1 + 2) + (3 + 4)"),
        ),
      ),
      /* Ground targets against the exact-match lookup. */
      test_case(
        "ground regression: occurrence 0",
        `Quick,
        ground_regression_check("1 + 2", 0, "(1 + 2) + (1 + 2) == 6"),
      ),
      test_case(
        "ground regression: occurrence 1",
        `Quick,
        ground_regression_check("1 + 2", 1, "(1 + 2) + (1 + 2) == 6"),
      ),
      test_case(
        "ground regression: missing occurrence",
        `Quick,
        ground_regression_check("9 + 9", 0, "(1 + 2) + (1 + 2) == 6"),
      ),
    ],
  ),
];
