open Alcotest;
open Test_Evaluator_Prelude;

let tests = (
  "Evaluator.List",
  [
    test_case("Ascription goes through cons", `Quick, () => {
      parse_and_evaluate_test(
        "? : [Int]",
        {|let x :: y = ((1 :: ?): [Int]) in y|},
      )
    }),
    test_case("Inconsistent list ascription", `Quick, () =>
      parse_and_evaluate_test(
        "[1 : String,2 : String,3 : String]",
        {|[1,2,3] : [String]|},
      )
    ),
    test_case("List ascription through indet cons", `Quick, () => {
      parse_and_evaluate_test(
        "(x : Int) :: (y : [Int])",
        {|(x :: y) : [Int]|},
      )
    }),
    test_case("Ascription through indet list concatenation", `Quick, () => {
      parse_and_evaluate_test(
        "(x : [Int]) @ (y : [Int])",
        {|(x @ y) : [Int]|},
      )
    }),
    test_case("Inconsistent list ascription with alias", `Quick, () => {
      parse_and_evaluate_test(
        "[1 : String,2 : String,3 : String]",
        {|type T = [String] in [1,2,3] : T|},
      )
    }),
    test_case("List cons passes type inside", `Quick, () => {
      parse_and_evaluate_test({|[1, "hello" : Int]|}, {|1 :: ["hello"]|})
    }),
    test_case(
      "Cons pattern with head-bound module after variable casts at binder",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "[true : Int, 1]",
        {|case ([(true, { type T = Int }), (2, { type T = Int })] : ?) | (x, (m : { type T = Int })) :: [((_ : m.T), _)] => [x, 1] | _ => [0] end|},
      )
    ),
    test_case(
      "Cons pattern with tail-bound module casts head variable at binder",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "[true : Int, 1]",
        {|case ([({ type T = Int }, true), ({ type T = Int }, 2)] : ?) | (a, b) :: [((m : { type T = Int }), (_ : m.T))] => [b, 1] | _ => [0] end|},
      )
    ),
    test_case(
      "Cons pattern with shadowed module resolves inner type member",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "[1 : Bool, true]",
        {|let m = { type T = Int } in case ([(1, { type T = Bool }), (false, { type T = Bool })] : ?) | (x, (m : { type T = Bool })) :: [((_ : m.T), _)] => [x, true] | _ => [false] end|},
      )
    ),
  ],
);

/* A runtime list keeps its element type through each step, and comparisons see it. */
module ElementTypes = {
  open Language;
  open Test_Evaluator_Prelude;
  open Alcotest;

  /* As `testable_core_exp`, but two lists of different element types
     differ. */
  let typed_lists =
    testable(
      Fmt.using(Exp.show, Fmt.string),
      Equality.(
        equality({
          ...semantic_settings,
          ignore_list_types: false,
        })
      ).
        exp,
    );
  let stepper_agrees = stepper_agrees(~testable=typed_lists);

  let tests = (
    "Evaluator.List: element types",
    [
      /* A list carries its element type, so a list left with no elements
         still has the type its program gave it. */
      test_case("[] : [Int] evaluates to a value of type [Int]", `Quick, () =>
        evaluates_to_type("[] : [Int]", List(Atom(Int) |> Typ.fresh))
      ),
      test_case(
        "Concatenating two typed empty lists keeps the type", `Quick, () =>
        evaluates_to_type(
          "([] : [Int]) @ ([] : [Int])",
          List(Atom(Int) |> Typ.fresh),
        )
      ),
      test_case("The tail of a one-element list keeps the type", `Quick, () =>
        evaluates_to_type(
          "case [1] | _ :: xs => xs | [] => [] end",
          List(Atom(Int) |> Typ.fresh),
        )
      ),
      test_case("Stepper agrees: consing onto a typed empty list", `Quick, () =>
        stepper_agrees("let xs : [Int] = [] in 1 :: xs")
      ),
      test_case("Stepper agrees: a typed empty list", `Quick, () =>
        stepper_agrees("[] : [Int]")
      ),
      test_case(
        "A projection from a typed empty list keeps its type", `Quick, () =>
        evaluates_to_type(
          "([] : [(a=Int)]).a",
          List(Atom(Int) |> Typ.fresh),
        )
      ),
      test_case(
        "A projection from the tail of a list keeps its type", `Quick, () =>
        evaluates_to_type(
          "(case [(a=1, b=2)] | _ :: xs => xs | [] => [] end).a",
          List(Atom(Int) |> Typ.fresh),
        )
      ),
      /* The tail of `[1]` carries `Int`; a `[]` checked against `[?]` does not.
         They are the same term, as induction joining the cases' results needs. */
      test_case(
        "Equal lists reached along different paths are the same term",
        `Quick,
        () => {
          let tail =
            parse_and_evaluate("case [1] | _ :: xs => xs | [] => [] end");
          let written = parse_and_evaluate("[] : [?]");
          check(
            bool,
            "same term",
            true,
            Exp.fast_equal_ignoring_list_types(tail, written),
          );
          check(
            bool,
            "but a changed elaboration",
            false,
            Exp.fast_equal(tail, written),
          );
        },
      ),
      test_case(
        "Stepper agrees: a projection from a typed empty list", `Quick, () =>
        stepper_agrees("([] : [(a=Int, b=Bool)]).a")
      ),
      test_case("Stepper agrees: a step inside a typed list", `Quick, () =>
        stepper_agrees("[1 + 1] : [Int]")
      ),
      test_case("Stepper agrees: a step beside a typed empty list", `Quick, () =>
        stepper_agrees("[[1 + 1], []] : [[Int]]")
      ),
      /* The name of an alias means nothing where the value ends up. */
      test_case("A list typed by a module's alias keeps its type", `Quick, () =>
        evaluates_to_type(
          "module M = { type T = Int; let e : [T] = [] } in M.e",
          List(Atom(Int) |> Typ.fresh),
        )
      ),
      test_case(
        "A projection from a list of an aliased record keeps its type",
        `Quick,
        () =>
        evaluates_to_type(
          "module M = { type R = (a=Int); let e : [R] = [] } in M.e.a",
          List(Atom(Int) |> Typ.fresh),
        )
      ),
      test_case(
        "A projection from a list of a recursive record keeps its type",
        `Quick,
        () =>
        evaluates_to_type(
          "type T = (a=Int, next=[T]) in ([] : [T]).a",
          List(Atom(Int) |> Typ.fresh),
        )
      ),
    ],
  );
};
