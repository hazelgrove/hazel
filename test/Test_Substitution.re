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
        let env = Environment.of_list([("x", Exp.int(42))]);
        let expr = Exp.tuple([Exp.var("x"), Exp.var("x")]);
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
          Environment.of_list([("x", Exp.var("x")), ("y", Exp.var("x"))]);
        let expr = Exp.fn(Pat.var("x"), Exp.var("y"), None, None);
        let result = Substitution.in_exp(env, expr);
        let expected = Exp.fn(Pat.var("x'"), Exp.var("x"), None, None);
        check(exp, "x -> x in fn x. x", expected, result);
      },
    ),
    // Shadowing
    test_case(
      "shadowing",
      `Quick,
      () => {
        let env =
          Environment.of_list([("x", Exp.int(1)), ("y", Exp.int(2))]);
        let expr =
          Exp.let_(
            Pat.var("x"),
            Exp.int(3),
            Exp.tuple([Exp.var("x"), Exp.var("y")]),
          );
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.let_(
            Pat.var("x"),
            Exp.int(3),
            Exp.tuple([Exp.var("x"), Exp.int(2)]),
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
          Environment.of_list([("f", Exp.var("g")), ("g", Exp.var("h"))]);
        let expr = Exp.fix_f(Pat.var("f"), Exp.var("f"), None);
        let result = Substitution.in_exp(env, expr);
        let expected = Exp.fix_f(Pat.var("f"), Exp.var("f"), None);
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
        let env = Environment.of_list([("x", Exp.int(1))]);
        let expr =
          Exp.let_(
            Pat.var("x"),
            Exp.tuple([Exp.var("x"), Exp.int(2)]),
            Exp.var("x"),
          );
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.let_(
            Pat.var("x"),
            Exp.tuple([Exp.int(1), Exp.int(2)]),
            Exp.var("x"),
          );
        check(exp, "x -> 1 in let x = (x, 2) in x", expected, result);
      },
    ),
    /* A module elaborates to a let, so its capitalized name is a binder
       that capture avoidance may rename. `'` can't appear in a capitalized
       name, so the rename must not be `N'` (#2780). */
    test_case(
      "capture avoidance renames a capitalized binder to a valid name",
      `Quick,
      () => {
        let env =
          Environment.of_list([("N", Exp.var("N")), ("y", Exp.var("N"))]);
        let expr = Exp.let_(Pat.var("N"), Exp.tuple([]), Exp.var("y"));
        let result = Substitution.in_exp(env, expr);
        let expected =
          Exp.let_(Pat.var("N_"), Exp.tuple([]), Exp.var("N"));
        check(exp, "N -> N, y -> N in let N = () in y", expected, result);
        /* exp is alpha-equivalence, so check the binder's spelling too */
        let binder =
          switch (Language.Exp.term_of(result)) {
          | Let(p, _, _) =>
            switch (Language.Pat.term_of(p)) {
            | Var(x) => x
            | _ => fail("expected a variable binder")
            }
          | _ => fail("expected a let")
          };
        check(string, "renamed binder", "N_", binder);
        check(bool, "a valid capitalized name", true, Token.is_ctr(binder));
      },
    ),
    /* A second collision keeps appending `_`, never `'`. */
    test_case(
      "repeated capitalized collision yields N__",
      `Quick,
      () => {
        let env =
          Environment.of_list([
            ("N", Exp.var("N")),
            ("N_", Exp.var("N_")),
            ("y", Exp.var("N")),
          ]);
        let expr = Exp.let_(Pat.var("N"), Exp.tuple([]), Exp.var("y"));
        let result = Substitution.in_exp(env, expr);
        let binder =
          switch (Language.Exp.term_of(result)) {
          | Let(p, _, _) =>
            switch (Language.Pat.term_of(p)) {
            | Var(x) => x
            | _ => fail("expected a variable binder")
            }
          | _ => fail("expected a let")
          };
        check(string, "renamed binder", "N__", binder);
        check(bool, "a valid capitalized name", true, Token.is_ctr(binder));
      },
    ),
  ],
);
