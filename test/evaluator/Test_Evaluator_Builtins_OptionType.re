open Alcotest;
open Test_Evaluator_Prelude;

let tests = (
  "Evaluator.OptionType",
  [
    test_case("Option type is available in context", `Quick, () => {
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|None|},
        {|None|},
      )
    }),
    test_case("Option type Some constructor", `Quick, () => {
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|Some(42)|},
        {|Some(42)|},
      )
    }),
    test_case("Option type pattern matching", `Quick, () => {
      parse_and_evaluate_test(
        {|42|},
        {|case Some(42) | None => 0 | Some(x) => x end|},
      )
    }),
    test_case("option_map with Some value", `Quick, () => {
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|Some(84)|},
        {|option_map(Some(42), fun x -> x * 2)|},
      )
    }),
    test_case("option_map with None", `Quick, () => {
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|None|},
        {|option_map(None, fun x -> x * 2)|},
      )
    }),
    test_case("option_bind with Some value", `Quick, () => {
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|Some(84)|},
        {|option_bind(Some(42), fun x -> Some(x * 2))|},
      )
    }),
    test_case("option_bind with None", `Quick, () => {
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|None|},
        {|option_bind(None, fun x -> Some(x * 2))|},
      )
    }),
    test_case("option_bind with function returning None", `Quick, () => {
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|None|},
        {|option_bind(Some(42), fun x -> None)|},
      )
    }),
    test_case("option_to_list with Some value", `Quick, () => {
      parse_and_evaluate_test({|[42]|}, {|option_to_list(Some(42))|})
    }),
    test_case("option_to_list with None", `Quick, () => {
      parse_and_evaluate_test({|[]|}, {|option_to_list(None)|})
    }),
    /* A value of type `?` meeting `Option` gets a cast elaboration inserts.
       The runtime reads its type with no context, so it must be `Option`
       expanded: a bare `Option` would match no `Some(y)`. */
    test_case("A ? value cast to Option in a branch matches Some", `Quick, () => {
      parse_and_evaluate_test(
        {|1|},
        {|let x : ? = Some(1) in
          case (if true then x else None) | Some(y) => y | _ => 0 end|},
      )
    }),
    test_case(
      "A ? value cast to Option in a list literal matches Some", `Quick, () => {
      parse_and_evaluate_test(
        {|1|},
        {|let x : ? = Some(1) in
          case [x, None] | [Some(y), _] => y | _ => 0 end|},
      )
    }),
    test_case(
      "A ? value cast to Option by a type application matches Some", `Quick, () => {
      parse_and_evaluate_test(
        {|2|},
        {|let id = typfun A -> fun (a : A) -> a in
          let x : ? = Some(2) in
          case id@<Option>(x) | Some(y) => y | _ => 0 end|},
      )
    }),
  ],
);
