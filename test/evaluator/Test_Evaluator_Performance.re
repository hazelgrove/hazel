/* These are very simple tests to make sure we're not
   doing exponential blowup in the evaluator */

open Alcotest;
open Test_Evaluator_Prelude;

let deep_count_test = n =>
  parse_and_evaluate_test(
    string_of_int(n),
    Printf.sprintf(
      {|let count = fun n -> if n == 0 then 0 else 1 + count(n - 1) in
        count(%d)|},
      n,
    ),
  );

let deep_list_test = n =>
  parse_and_evaluate_test(
    string_of_int(n),
    Printf.sprintf(
      {|let build = fun n -> if n == 0 then [] else n :: build(n - 1) in
        let len = fun xs -> case xs | [] => 0 | _ :: t => 1 + len(t) end in
        len(build(%d))|},
      n,
    ),
  );

let tests = (
  "Evaluator.Performance",
  [
    test_case("lists don't accumulate from patterns", `Slow, () => {
      parse_and_evaluate_test(
        "100",
        {|let list_of_ones = fun n ->
            if n == 0 then [] else 1 :: list_of_ones(n-1)
          in

          let sum = fun l:[Int] ->
            case l
              | [] => 0
              | x::xs => x + sum(xs)
            end
          in

          let n = 100 in

          sum(list_of_ones(n))|},
      )
    }),
    /* The evaluator runs on a trampoline so that deep recursion in the
       program does not become deep recursion in JavaScript: each call
       here takes several JS frames if run directly, so 20,000 deep would
       overflow node's stack. Guards changes to the trampoline itself.
       The Quick versions catch a regression in `make test-quick`; it
       shows up as node crashing (run_node.sh's --stack-size is more than
       the real stack), not as a clean FAIL. */
    test_case("deep recursion runs on the trampoline", `Slow, () =>
      deep_count_test(20000)
    ),
    test_case("a long list is built and walked on the trampoline", `Slow, () =>
      deep_list_test(20000)
    ),
    test_case("deep recursion runs on the trampoline (quick)", `Quick, () =>
      deep_count_test(2000)
    ),
    test_case(
      "a long list is built and walked on the trampoline (quick)", `Quick, () =>
      deep_list_test(2000)
    ),
  ],
);
