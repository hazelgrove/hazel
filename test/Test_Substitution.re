open Alcotest;
open Language;

let exp = testable(Fmt.using(Exp.show, Fmt.string), Equality.semantic.exp);

open IdTagged.FreshGrammar;

let tests = (
  "Substitution",
  [
    // Basic variable substitution
    test_case(
      "substitute variable with integer",
      `Quick,
      () => {
        let env =
          Environment.of_list([(Var.of_literal("x"), Exp.int(42))]);
        let expr =
          Exp.tuple([
            Exp.var(Var.of_literal("x")),
            Exp.var(Var.of_literal("x")),
          ]);
        let result = Substitution.in_exp(env, expr);
        check(
          exp,
          "x -> 42",
          Exp.tuple([Exp.int(42), Exp.int(42)]),
          result,
        );
      },
    ),
    // Capture avoidance
    test_case(
      "capture avoidance",
      `Quick,
      () => {
        let env =
          Environment.of_list([
            (Var.of_literal("x"), Exp.var(Var.of_literal("x"))),
            (Var.of_literal("y"), Exp.var(Var.of_literal("x"))),
          ]);
        let expr =
          Exp.fun_(
            Pat.var(Var.of_literal("x")),
            Exp.var(Var.of_literal("y")),
            None,
            None,
          );
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.fun_(
            Pat.var(Var.of_literal("x'")),
            Exp.var(Var.of_literal("x")),
            None,
            None,
          );
        check(exp, "x -> x in fn x. x", expected, result);
      },
    ),
    // Shadowing
    test_case(
      "shadowing",
      `Quick,
      () => {
        let env =
          Environment.of_list([
            (Var.of_literal("x"), Exp.int(1)),
            (Var.of_literal("y"), Exp.int(2)),
          ]);
        let expr =
          Exp.let_(
            Pat.var(Var.of_literal("x")),
            Exp.int(3),
            Exp.tuple([
              Exp.var(Var.of_literal("x")),
              Exp.var(Var.of_literal("y")),
            ]),
          );
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.let_(
            Pat.var(Var.of_literal("x")),
            Exp.int(3),
            Exp.tuple([Exp.var(Var.of_literal("x")), Exp.int(2)]),
          );
        check(exp, "x -> 1, y -> 2 in let x = 3 in (x, y)", expected, result);
      },
    ),
    // Fixpoints
    test_case(
      "substitute in fixpoint",
      `Quick,
      () => {
        let env =
          Environment.of_list([
            (Var.of_literal("f"), Exp.var(Var.of_literal("g"))),
            (Var.of_literal("g"), Exp.var(Var.of_literal("h"))),
          ]);
        let expr =
          Exp.fix_f(
            Pat.var(Var.of_literal("f")),
            Exp.var(Var.of_literal("f")),
            None,
          );
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.fix_f(
            Pat.var(Var.of_literal("f")),
            Exp.var(Var.of_literal("f")),
            None,
          );
        check(exp, "f -> g, g -> h in fix f. f", expected, result);
      },
    ),
    /* A let's binder scopes over its body, not its definition: in
       `let x = (x, 2) in x` the definition's x is the OUTER x. The binder
       is renamed away from capture (x is in env), and the definition once
       got that renaming too, `let x' = (x', 2) in x'`, which left it
       unbound. */
    test_case(
      "a let's definition sees the outer binding",
      `Quick,
      () => {
        let env = Environment.of_list([(Var.of_literal("x"), Exp.int(1))]);
        let expr =
          Exp.let_(
            Pat.var(Var.of_literal("x")),
            Exp.tuple([Exp.var(Var.of_literal("x")), Exp.int(2)]),
            Exp.var(Var.of_literal("x")),
          );
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.let_(
            Pat.var(Var.of_literal("x")),
            Exp.tuple([Exp.int(1), Exp.int(2)]),
            Exp.var(Var.of_literal("x")),
          );
        check(exp, "x -> 1 in let x = (x, 2) in x", expected, result);
      },
    ),
  ],
);
