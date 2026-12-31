/* The syntax predicates exercises are graded with. */
open Alcotest;
open Test_Statics_Prelude;

let test_predicates = (name, code, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let term = parse_exp(code);
      List.iter(expected, ~f=((predicate, holds)) =>
        check(
          bool,
          Web.SyntaxTest.show_predicate(predicate),
          holds,
          Web.SyntaxTest.predicate_fn(predicate, term),
        )
      );
    },
  );

let tests = (
  "SyntaxTest",
  [
    test_predicates(
      "A function defined after a theorem is found",
      "theorem t = true in let f = fun x -> f(x) in f",
      [(IsRecursive("f"), true)],
    ),
    test_predicates(
      "The theorem name alone is no use of the function",
      "let f = fun x -> theorem f = true in x in f",
      [(IsRecursive("f"), false), (VarApplied("f"), false)],
    ),
    test_predicates(
      "A theorem does not shadow a tail call in its body",
      "let f = fun x -> theorem f = true in f(x) in f",
      [(IsTailRecursive("f"), true), (VarApplied("f"), true)],
    ),
    test_predicates(
      "A call in the statement counts but is not a tail call",
      "let f = fun x -> theorem t = f(x) in x in f",
      [
        (IsRecursive("f"), true),
        (VarApplied("f"), true),
        (IsTailRecursive("f"), false),
      ],
    ),
    test_predicates(
      "A bare mention in the statement is neither an application nor in tail position",
      "let f = fun x -> theorem t = f in x in f",
      [
        (IsRecursive("f"), true),
        (VarApplied("f"), false),
        (IsTailRecursive("f"), false),
      ],
    ),
    test_predicates(
      "A let's functions are found by label when the labels are reordered",
      "let (b=f, a=g) = (a=fun x -> x, b=fun x -> f(x)) in f",
      [
        (IsRecursive("f"), true),
        (IsNotRecursive("f"), false),
        (IsTailRecursive("f"), true),
        (IsRecursive("g"), false),
      ],
    ),
    test_predicates(
      "Another label's function does not make a name recursive",
      "let (b=f, a=g) = (a=fun x -> x, b=fun x -> g(x)) in g",
      [(IsRecursive("g"), false), (IsNotRecursive("g"), true)],
    ),
    test_predicates(
      "An unlabeled function goes to the name whose label is not given",
      "let (b=f, a=g) = (a=fun x -> x, fun x -> f(x)) in f",
      [(IsRecursive("f"), true), (IsRecursive("g"), false)],
    ),
    test_predicates(
      "Unlabeled functions are found in order",
      "let (b=f, a=g) = (fun x -> f(x), fun x -> x) in f",
      [(IsRecursive("f"), true), (IsRecursive("g"), false)],
    ),
    test_predicates(
      "A function without a one-entry pattern's label goes to that entry",
      "let (a=f) = fun x -> f(x) in f",
      [(IsRecursive("f"), true), (IsNotRecursive("f"), false)],
    ),
    test_predicates(
      "A tuple without a one-entry pattern's label goes to that entry",
      "let (a=(f, g)) = (fun x -> f(x), fun x -> x) in f",
      [(IsRecursive("f"), true), (IsRecursive("g"), false)],
    ),
    test_predicates(
      "A one-entry tuple with the pattern's label is matched by its entry",
      "let (a=f) = (a=fun x -> f(x)) in f",
      [(IsRecursive("f"), true)],
    ),
    test_predicates(
      "A one-entry tuple with another label goes whole to the pattern's entry",
      "let (a=f) = (b=fun x -> f(x)) in f",
      [(IsRecursive("f"), false)],
    ),
  ],
);
