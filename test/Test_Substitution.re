open Alcotest;
open Language;

let exp = testable(Fmt.using(Exp.show, Fmt.string), Equality.semantic.exp);

/* Binder names compared exactly, everything else as in `exp`. */
let named =
  testable(
    Fmt.using(Test_Menhir.print_exp, Fmt.string),
    Equality.equality({
      ...Equality.semantic_settings,
      exp_alpha: false,
    }).
      exp,
  );

open IdTagged.FreshGrammar;

let named_case = (name, bindings, into, expected) => {
  let parse = Test_Evaluator_Prelude.parse_exp;
  test_case(
    name,
    `Quick,
    () => {
      let env =
        Environment.of_bindings(
          List.map(~f=((x, v)) => (x, parse(v)), bindings),
        );
      check(
        named,
        into,
        parse(expected),
        Substitution.in_exp(env, parse(into)),
      );
    },
  );
};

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
    named_case(
      "a theorem's name binds no variable",
      [("t", "5")],
      "theorem t = 1 == 1 proof step in t + 1",
      "theorem t = 1 == 1 proof step in 5 + 1",
    ),
    /* Capture avoidance renames exactly the binders that would capture a
       free variable of a substituted value, and nothing else. `named`
       compares binder names exactly; `exp` above is alpha-blind, so it
       can't tell `fun x` from `fun x'`. */
    named_case(
      "an argument's free variable is not captured",
      [("x", "y")],
      "fun y -> x",
      "fun y' -> y",
    ),
    named_case(
      "a closed argument substitutes into a body with free variables",
      [("l", "[1, 2]")],
      "case l | [] => 0 | x :: xs => x + sum(xs) end",
      "case [1, 2] | [] => 0 | x :: xs => x + sum(xs) end",
    ),
    named_case(
      "a binder that shadows a substituted variable keeps its name",
      [("x", "1")],
      "let x = 3 in x",
      "let x = 3 in x",
    ),
    named_case(
      "nested shadowing keeps both names",
      [],
      "fun x -> fun x -> x",
      "fun x -> fun x -> x",
    ),
    named_case(
      "a pattern that binds a name twice keeps it",
      [],
      "fun x :: x -> x",
      "fun x :: x -> x",
    ),
    named_case(
      "a variable free only in the body doesn't rename a binder",
      [("x", "z")],
      "(x, y, fun y -> y)",
      "(z, y, fun y -> y)",
    ),
    named_case(
      "self-mappings in the environment don't rename binders",
      [("x", "z"), ("y", "y"), ("z", "z")],
      "(x, y, fun y -> y, fun z -> 1)",
      "(z, y, fun y -> y, fun z -> 1)",
    ),
    named_case(
      "a binder that would capture nothing under it keeps its name",
      [("y", "x")],
      "(fun x -> 1, y)",
      "(fun x -> 1, x)",
    ),
    named_case(
      "a renamed binder avoids names bound under it, so nothing else is renamed",
      [("y", "x")],
      "fun x -> fun x' -> (x, x', y)",
      "fun x'' -> fun x' -> (x'', x', x)",
    ),
    named_case(
      "a renamed binder avoids the body's own free variables",
      [("y", "x")],
      "fun x -> (x, x', y)",
      "fun x'' -> (x'', x', x)",
    ),
    named_case(
      "a binder under a renamed one doesn't take the renamed one's new name",
      [("a", "y"), ("b", "y'")],
      "fun y -> fun y' -> (a, b, y)",
      "fun y'' -> fun y''' -> (y, y', y'')",
    ),
    named_case(
      "every capturing binder of a pattern is renamed",
      [("z", "(x, y)")],
      "fun (x, y, w) -> (z, w)",
      "fun (x', y', w) -> ((x, y), w)",
    ),
    named_case(
      "a let's definition is outside its binder",
      [("y", "x")],
      "let x = y in (x, y)",
      "let x' = x in (x', x)",
    ),
    named_case(
      "a forall's binder is renamed like a function's",
      [("y", "x")],
      "forall x -> (x, y)",
      "forall x' -> (x', x)",
    ),
    named_case(
      "a case's scrutinee is outside its binders",
      [("y", "x")],
      "case y | x => (x, y) end",
      "case x | x' => (x', x) end",
    ),
  ],
);
