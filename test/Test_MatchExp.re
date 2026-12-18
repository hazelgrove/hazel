open Alcotest;

let parse_exp = (s: string) => {
  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
  | Some(e) => e
  | None => Alcotest.fail("Failed to parse expression: " ++ s)
  };
};

let match_check =
    (
      ~info_map=Language.Statics.Map.empty,
      ~alphas=[],
      ~ctx_in=[],
      exp_r,
      exp,
      expected,
      (),
    ) => {
  let exp_r' = parse_exp(exp_r);
  let exp' = parse_exp(exp);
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
    exp_r ++ " against " ++ exp,
    expected,
    Language.MatchExp.match_exp(
      ~info_map,
      ~alphas,
      ~exp_env=Language.Environment.empty,
      ~exp_r_ctx=ctx_in,
      exp_r',
      exp',
    ),
  );
};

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
              ~info_map,
              ~exp_env=Language.Environment.empty,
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
        "Filter selector matches same selector",
        `Quick,
        match_check("$e", "$e", Some([])),
      ),
      test_case(
        "Filter selector matches same val selector",
        `Quick,
        match_check("$v", "$v", Some([])),
      ),
      test_case(
        "Filter selector does not match different selector",
        `Quick,
        match_check("$e", "$v", None),
      ),
      test_case(
        "Separately parsed identical filters match (ignoring ids)",
        `Quick,
        match_check(
          "debug stop($v) in 1 + 2",
          "debug stop($v) in 1 + 2",
          Some([]),
        ),
      ),
      test_case(
        "Separately elaborated identical filters match (ignoring ids)",
        `Quick,
        () => {
          let elab = s => {
            let e = parse_exp(s);
            let (_, elab) =
              Language.Statics.mk(
                Language.CoreSettings.on,
                Language.Builtins.ctx_init(Some(Int)),
                e,
              );
            elab;
          };
          let e1 = elab("debug stop($v) in 1 + 2");
          let e2 = elab("debug stop($v) in 1 + 2");
          check(
            Alcotest.bool,
            "elaborated filters with different ids match",
            true,
            Language.MatchExp.match_exp(
              ~info_map=Language.Statics.Map.empty,
              ~exp_env=Language.Environment.empty,
              ~exp_r_ctx=[],
              e1,
              e2,
            )
            |> Option.is_some,
          );
        },
      ),
      test_case(
        "Different filter actions do not match",
        `Quick,
        match_check("debug stop($v) in 1", "debug hide($v) in 1", None),
      ),
      test_case(
        "Filter pattern respects enclosing alpha renaming",
        `Quick,
        match_check(
          "fun x -> debug stop(x) in x",
          "fun y -> debug stop(y) in y",
          Some([]),
        ),
      ),
      test_case(
        "Filter pattern rejects free variable colliding with renamed binder",
        `Quick,
        match_check(
          "fun x -> debug stop(x) in x",
          "fun y -> debug stop(x) in y",
          None,
        ),
      ),
      test_case(
        "Nested filter inside filter condition distinguishes actions",
        `Quick,
        match_check(
          "debug stop(debug hide($e) in 1) in 2",
          "debug stop(debug step($e) in 1) in 2",
          None,
        ),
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
    ],
  ),
];
