/* Running calls that write no type arguments (#1271): the inserted ones
   behave as written ones do. */
open Alcotest;
open Test_Evaluator_Prelude;

let id = "let id : a -> a = fun x -> x in ";
let pair = "let pair : (a, a) -> [a] = fun (x, y) -> [x, y] in ";
let map = "let map : (a -> b, [a]) -> [b] = fun (f, xs) -> case xs | [] => [] | h :: t => f(h) :: map(f, t) end in ";

let same_as = (implicit: string, explicit: string) =>
  evaluation_test(
    implicit,
    evaluate(elaborate(parse_exp(explicit))),
    elaborate(parse_exp(implicit)),
  );

let tests = (
  "Evaluator.Instantiation",
  [
    test_case(
      "calls run",
      `Quick,
      () => {
        parse_and_evaluate_test(
          {|(1, true, "s")|},
          id ++ {|(id(1), id(true), id("s"))|},
        );
        parse_and_evaluate_test("1", id ++ "id(id)(1)");
        parse_and_evaluate_test(
          {|["1", "2", "3"]|},
          map ++ "map(string_of_int, [1, 2, 3])",
        );
        parse_and_evaluate_test(
          "[2, 3, 4]",
          map ++ "map(fun x -> x + 1, [1, 2, 3])",
        );
        parse_and_evaluate_test(
          {|["1", "2"]|},
          map ++ "[1, 2] |> map(string_of_int, _)",
        );
      },
    ),
    test_case(
      "nothing blocks running",
      `Quick,
      () => {
        /* undetermined, then in conflict: both run at `?` */
        parse_and_evaluate_test("?", id ++ "id(?)");
        same_as(pair ++ "pair(1, true)", pair ++ "pair@<?>(1, true)");
      },
    ),
    test_case(
      "an unknown argument that turns out wrong is caught, not hidden",
      `Quick,
      () => {
        let u = "let u : ? = true in ";
        /* The other argument made `a` an Int: `u` fails its cast to it,
           just as if `@<Int>` had been written. */
        same_as(pair ++ u ++ "pair(1, u)", pair ++ u ++ "pair@<Int>(1, u)");
        /* With nothing known, nothing is claimed. */
        same_as(pair ++ u ++ "pair(u, u)", pair ++ u ++ "pair@<?>(u, u)");
      },
    ),
    test_case(
      "incremental evaluation agrees with fresh evaluation", `Quick, () =>
      List.iter(
        [
          id ++ "(id(1), id(true), id(id)(2))",
          map ++ "(map(string_of_int, [1, 2]), map(fun x -> x + 1, [3]))",
          map
          ++ "let xs = map(fun x -> x + 1, [1, 2]) in map(string_of_int, xs)",
          pair ++ "let u : ? = true in (pair(1, 2), pair(3, u))",
        ],
        ~f=src =>
        List.iter([0, 1, 2], ~f=literal_index =>
          Test_Evaluator_Properties.check_incremental_against_fresh_after_edit(
            ~literal_index,
            ~testable=Test_Evaluator_Properties.testable_core_exp,
            ~msg=Printf.sprintf("%s, literal %d", src, literal_index),
            ~require_comparison=true,
            parse_exp(src),
          )
        )
      )
    ),
  ],
);
