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
      ~alphas=[],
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
      ~alphas,
      ~exp_env=Language.Environment.empty,
      ~exp_r_ctx=ctx_in,
      exp_r',
      exp',
    ),
  );

let match_check =
    (~info_map=?, ~alphas=?, ~ctx_in=?, exp_r, exp, expected, ()) =>
  match_check_terms(
    ~info_map?,
    ~alphas?,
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
        "Dot with the same known label",
        `Quick,
        match_check("(a=1).a", "(a=1).a", Some([])),
      ),
      test_case(
        "Dot with different labels",
        `Quick,
        match_check("(a=1).a", "(a=1).b", None),
      ),
      test_case(
        "Dot with an unknown label against _",
        `Quick,
        match_check("(a=1).?", "(a=1)._", None),
      ),
      test_case(
        "Dot with _ on both sides projects nothing",
        `Quick,
        match_check("(a=1)._", "(a=1)._", None),
      ),
      test_case(
        "Dot with unknown labels on both sides",
        `Quick,
        match_check("(a=1).?", "(a=1).?", None),
      ),
      test_case(
        "Dot with matching member lists",
        `Quick,
        match_check("M.(a, b)", "M.(a, b)", Some([])),
      ),
      test_case(
        "Dot with different or incomplete member lists",
        `Quick,
        () => {
          match_check("M.(a, b)", "M.(a, c)", None, ());
          match_check("M.(a, ?)", "M.(a, ?)", None, ());
        },
      ),
      test_case(
        "Import matches the same import and rejects other forms",
        `Quick,
        () => {
          match_check(
            "import M.(a) in a",
            "import M.(a) in a",
            Some([]),
            (),
          );
          match_check(
            ~ctx_in=[("x", (hole_typ, None))],
            "import M.(a) in (a, x)",
            "import M.(a) in (a, 5)",
            None,
            (),
          );
          match_check("import M.(a) in a", "M.a", None, ());
        },
      ),
      test_case(
        "A label hole is not an absent label",
        `Quick,
        match_check("(?=1, b=2)", "(1, b=2)", None),
      ),
      test_case(
        "Two unknown labels do not establish a rule match",
        `Quick,
        match_check("(?=1)", "(?=1)", None),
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
        "Function sugar's parameter is matched in the definition",
        `Quick,
        match_check(
          ~ctx_in=[("x", (hole_typ, None))],
          "let g(u) = (u, x) in g",
          "let h(v) = (v, 5) in h",
          Some([("x", (hole_typ, Some(int(5))))]),
        ),
      ),
      test_case(
        "Function sugar's parameter is not matched in the body",
        `Quick,
        match_check("let g(u) = 1 in u", "let g(v) = 1 in v", None),
      ),
      test_case(
        "Function sugar matches the function it stands for",
        `Quick,
        match_check(
          "let g(u : Int) : Int = u in g",
          "let h = fun v -> v in h",
          Some([]),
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
          Some([
            (
              "x",
              (
                hole_typ,
                Some(list_lit(~ty=Language.Typ.unsettled, [var("x")])),
              ),
            ),
          ]),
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
      /* Float literals match by bits (`Atom.equal`), as `==` compares them.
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
