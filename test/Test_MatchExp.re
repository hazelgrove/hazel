open Alcotest;

let parse_exp = (s: string) => {
  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
  | Some(e) => e
  | None => Alcotest.fail("Failed to parse expression: " ++ s)
  };
};

let match_check_terms =
    (
      ~statics=Language.ProofStatics.empty,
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
      ~statics,
      ~defs=Language.Environment.empty,
      ~exp_r_ctx=ctx_in,
      exp_r',
      exp',
    ),
  );

let match_check = (~statics=?, ~ctx_in=?, exp_r, exp, expected, ()) =>
  match_check_terms(
    ~statics?,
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
        "A term matches a variable only if what it is expected to be fits too",
        `Quick,
        () => {
          let program = parse_exp("fun f -> (f : Int)");
          let info_map = Test_Statics_Prelude.statics(program);
          /* `f` is a ?, expected to be an Int. */
          let f =
            Test_Statics_Prelude.info_where(
              info_map,
              fun
              | Var("f") => true
              | _ => false,
            ).
              user_term;
          let matches = typ =>
            Language.MatchExp.match_exp(
              ~statics=Language.ProofStatics.of_info_map(info_map),
              ~defs=Language.Environment.empty,
              ~exp_r_ctx=[("x", (typ, None))],
              var("x"),
              f,
            )
            |> Option.is_some;
          check(
            Alcotest.bool,
            "matches an Int variable",
            true,
            matches(Typ.int()),
          );
          check(
            Alcotest.bool,
            "matches a Bool variable",
            false,
            matches(Typ.bool()),
          );
        },
      ),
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

/* `$e` matches any expression and `$v` any value, and occurrences are
 * independent, as in stepper filters. */
let pattern_check = (~env=Language.Environment.empty, pat, exp, expected, ()) =>
  check(
    Alcotest.bool,
    pat ++ " matches " ++ exp,
    expected,
    Language.MatchExp.matches_pattern(~env, parse_exp(pat), parse_exp(exp)),
  );

let nth_pattern_check = (pat, n, goal, expected: option(string), ()) =>
  check(
    Alcotest.bool,
    pat ++ " #" ++ string_of_int(n) ++ " in " ++ goal,
    true,
    Option.equal(
      Language.Exp.fast_equal,
      Language.Occurrence.nth_pattern(parse_exp(pat), n, parse_exp(goal)),
      Option.map(~f=parse_exp, expected),
    ),
  );

let pattern_tests = [
  (
    "Selector wildcards",
    [
      test_case(
        "$e matches a literal",
        `Quick,
        pattern_check("$e", "1", true),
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
      test_case(
        "A ground pattern matches only itself",
        `Quick,
        () => {
          pattern_check("1 + 2", "1 + 2", true, ());
          pattern_check("1 + 2", "1 + 3", false, ());
        },
      ),
      /* Matching ignores parentheses, so the outermost matching node is
       * the parenthesized one, as for `Occurrence.nth`. */
      test_case(
        "nth_pattern counts matches left to right",
        `Quick,
        () => {
          let goal = "(1 + 2) + (3 + 4)";
          nth_pattern_check("$v + $v", 0, goal, Some("(1 + 2)"), ());
          nth_pattern_check("$v + $v", 1, goal, Some("(3 + 4)"), ());
          nth_pattern_check("$v + $v", 2, goal, None, ());
        },
      ),
      test_case(
        "nth_pattern takes the outermost match first",
        `Quick,
        nth_pattern_check(
          "$e + $e",
          0,
          "(1 + 2) + (3 + 4)",
          Some("(1 + 2) + (3 + 4)"),
        ),
      ),
      test_case(
        "nth_target agrees with nth on a wildcard-free selector",
        `Quick,
        () => {
          let goal = parse_exp("(1 + 2) + (1 + 2) == 6");
          List.iter(
            ~f=
              ((selector, n)) =>
                check(
                  Alcotest.bool,
                  selector ++ " #" ++ string_of_int(n),
                  true,
                  Option.equal(
                    Language.Exp.fast_equal,
                    Language.Occurrence.nth(parse_exp(selector), n, goal),
                    Language.Occurrence.nth_target(
                      parse_exp(selector),
                      n,
                      goal,
                    ),
                  ),
                ),
            [("1 + 2", 0), ("1 + 2", 1), ("9 + 9", 0)],
          );
        },
      ),
    ],
  ),
];
