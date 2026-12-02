open Alcotest;

/* Matching is of step expressions, which are elaborated; the tests write
   them as source */
let parse_exp = (s: string) => {
  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
  | Some(e) => e
  | None => Alcotest.fail("Failed to parse expression: " ++ s)
  };
};

let match_check =
    (
      ~info_map: Language.InternalTyping.t=Language.Id.Map.empty,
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
          Language.Var.equal(str1, str2)
          && Language.Ty.fast_equal(typ1, typ2)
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
      Test_Evaluator_Prelude.elaborate(exp_r'),
      Test_Evaluator_Prelude.elaborate(exp'),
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
        "Match a variable",
        `Quick,
        match_check(
          ~ctx_in=[
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ],
          "x",
          "y",
          Some([
            (
              Language.Var.of_literal("x"),
              (
                Language.Typ.compute(Language.Ctx.empty, hole_typ),
                Some(var(Language.Var.of_literal("y"))),
              ),
            ),
          ]),
        ),
      ),
      test_case(
        "Doesn't resolve if different",
        `Quick,
        match_check(
          ~ctx_in=[
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ],
          "(x, x)",
          "(y, z)",
          None,
        ),
      ),
      test_case(
        "Does resolve if same",
        `Quick,
        match_check(
          ~ctx_in=[
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ],
          "(x, x)",
          "(y, y)",
          Some([
            (
              Language.Var.of_literal("x"),
              (
                Language.Typ.compute(Language.Ctx.empty, hole_typ),
                Some(var(Language.Var.of_literal("y"))),
              ),
            ),
          ]),
        ),
      ),
      test_case(
        "alpha equivalence",
        `Quick,
        match_check(
          ~ctx_in=[
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ],
          "fun u -> (x, u)",
          "fun v -> (y, v)",
          Some([
            (
              Language.Var.of_literal("x"),
              (
                Language.Typ.compute(Language.Ctx.empty, hole_typ),
                Some(var(Language.Var.of_literal("y"))),
              ),
            ),
          ]),
        ),
      ),
      test_case(
        "Let alpha equivalence",
        `Quick,
        match_check(
          ~ctx_in=[
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ],
          "let u = 1 in x",
          "let v = 1 in 5",
          Some([
            (
              Language.Var.of_literal("x"),
              (
                Language.Typ.compute(Language.Ctx.empty, hole_typ),
                Some(int(5)),
              ),
            ),
          ]),
        ),
      ),
      test_case(
        "Shadowing",
        `Quick,
        match_check(
          ~ctx_in=[
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ],
          "let x = 1 in x",
          "let x = 1 in x",
          Some([
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ]),
        ),
      ),
      test_case(
        "Shadow alpha equivalence",
        `Quick,
        match_check(
          ~ctx_in=[
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ],
          "let x = 1 in x",
          "let y = 1 in y",
          Some([
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ]),
        ),
      ),
      test_case(
        "deep alpha equivalence",
        `Quick,
        match_check(
          ~ctx_in=[
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ],
          "fun (x,y,(z,w)) -> (x,y,z,w)",
          "fun (a,b,(c,d)) -> (a,b,c,d)",
          Some([
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ]),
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
          ~ctx_in=[
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ],
          "fun u -> fun v -> (x, u, v)",
          "fun a -> fun b -> (y, a, b)",
          Some([
            (
              Language.Var.of_literal("x"),
              (
                Language.Typ.compute(Language.Ctx.empty, hole_typ),
                Some(var(Language.Var.of_literal("y"))),
              ),
            ),
          ]),
        ),
      ),
      test_case(
        "FixF alpha equivalence",
        `Quick,
        match_check(
          ~ctx_in=[
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ],
          "fix f -> fun n -> x",
          "fix g -> fun m -> y",
          Some([
            (
              Language.Var.of_literal("x"),
              (
                Language.Typ.compute(Language.Ctx.empty, hole_typ),
                Some(var(Language.Var.of_literal("y"))),
              ),
            ),
          ]),
        ),
      ),
      test_case(
        "Match expression alpha equivalence",
        `Quick,
        match_check(
          ~ctx_in=[
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ],
          "case z | u => (x, u) end",
          "case z | v => (y, v) end",
          Some([
            (
              Language.Var.of_literal("x"),
              (
                Language.Typ.compute(Language.Ctx.empty, hole_typ),
                Some(var(Language.Var.of_literal("y"))),
              ),
            ),
          ]),
        ),
      ),
      test_case(
        "Match equality with shadowing 1",
        `Quick,
        match_check(
          ~ctx_in=[
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ],
          "x == x",
          "[x] == [x]",
          Some([
            (
              Language.Var.of_literal("x"),
              (
                Language.Typ.compute(Language.Ctx.empty, hole_typ),
                Some(list_lit([var(Language.Var.of_literal("x"))])),
              ),
            ),
          ]),
        ),
      ),
      test_case(
        "Match equality with shadowing 2",
        `Quick,
        match_check(
          ~ctx_in=[
            (
              Language.Var.of_literal("x"),
              (Language.Typ.compute(Language.Ctx.empty, hole_typ), None),
            ),
          ],
          "x == x",
          "x == x",
          Some([
            (
              Language.Var.of_literal("x"),
              (
                Language.Typ.compute(Language.Ctx.empty, hole_typ),
                Some(var(Language.Var.of_literal("x"))),
              ),
            ),
          ]),
        ),
      ),
    ],
  ),
];
