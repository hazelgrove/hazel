open Alcotest;
open Test_Evaluator_Prelude;

let tests = (
  "Evaluator.List",
  [
    /* Elaboration casts the tail to the head's type. Named by its alias,
       that type was unknown to evaluation, and the sum got stuck. */
    test_case(
      "A tail of unknown type is cast to what the head's alias stands for",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "3",
        "type T = Int in let l : ? = [1] in case (2 : T) :: l | [x, y] => x + y | _ => 0 end",
      )
    ),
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
      test_case("Consing onto a typed empty list", `Quick, () =>
        parse_and_evaluate_test("[1]", "let xs : [Int] = [] in 1 :: xs")
      ),
      test_case("Matching a typed empty list against []", `Quick, () =>
        parse_and_evaluate_test(
          "1",
          "case ([] : [Int]) | [] => 1 | _ => 2 end",
        )
      ),
      test_case("Matching a typed empty list against a cons", `Quick, () =>
        parse_and_evaluate_test(
          "2",
          "case ([] : [Int]) | x :: xs => 1 | _ => 2 end",
        )
      ),
      test_case("Concatenating onto a typed empty list", `Quick, () =>
        parse_and_evaluate_test("[1]", "([] : [Int]) @ [1]")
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
      test_case("A cast to [?] evaluates to the empty list", `Quick, () =>
        parse_and_evaluate_test("[]", "[] : [?]")
      ),
      test_case(
        "Matching a typed empty list of a recursive list type", `Quick, () =>
        parse_and_evaluate_test(
          "1",
          "type T = rec t -> [t] in let x : T = [] in case x | [] => 1 | _ => 2 end",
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
      /* A proof of `[1] == [1]` meets a `proof_of` quoting the user's `[1] == [1]`:
         the proof's lists carry types the quoted ones don't. */
      test_case("A proof matches its proposition up to list types", `Quick, () =>
        parse_and_evaluate_test(
          "true",
          "theorem t = [1] == [1] in (fun (h : proof_of [1] == [1] end) -> true)(t)",
        )
      ),
      /* Through `?`, the proof meets the `proof_of` cast at runtime: its
         proposition's lists carry types the quoted ones don't. */
      test_case(
        "A proof meets its proposition's cast up to list types", `Quick, () =>
        check(
          bool,
          "the cast is gone",
          true,
          switch (
            parse_and_evaluate(
              "theorem t = [1] == [1] in let u : ? = t in (fun (p : proof_of [1] == [1] end) -> p)(u)",
            ).
              term
          ) {
          | ProofObject(_) => true
          /* Intentionally a wildcard: only a bare proof will do, so any
             other form fails, a cast around the proof first of all. */
          | _ => false
          },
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
