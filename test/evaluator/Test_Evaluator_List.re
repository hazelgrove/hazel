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
