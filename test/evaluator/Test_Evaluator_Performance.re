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
    /* Passing a function value of unknown type to `map` (`? -> ?`) or wrapping
       its tuple argument in parentheses must not add per-element cast work. */
    test_case(
      "unknown-type function casts add no per-element steps",
      `Quick,
      () => {
        let work_steps = (src: string): int => {
          let (elab, eval_info) =
            Language.StandaloneProgram.prepare(parse_exp(src));
          Language.Evaluator.evaluate_counting_work(
            ~eval_info,
            ~env=Language.Builtins.env_for_evaluator(),
            elab,
          )
          |> snd;
        };
        let list_of = n =>
          "["
          ++ String.concat(~sep=", ", List.init(n, ~f=Int.to_string))
          ++ "]";
        let check_constant_overhead = (label, with_cast, without_cast) => {
          let overhead = n =>
            work_steps(with_cast(n)) - work_steps(without_cast(n));
          check(int, label, overhead(2), overhead(10));
        };
        check_constant_overhead(
          "partial application through ?",
          n =>
            Printf.sprintf(
              "let f = fun (a : Int, b : Int) -> a + b in let apply_all = fun (xs, g) -> map(xs, g) in apply_all(%s, f(0, _))",
              list_of(n),
            ),
          n =>
            Printf.sprintf(
              "let f = fun (a : Int, b : Int) -> a + b in map(%s, f(0, _))",
              list_of(n),
            ),
        );
        check_constant_overhead(
          "builtin function through ?",
          n =>
            Printf.sprintf(
              "let apply_all = fun (xs, g) -> map(xs, g) in apply_all(%s, string_of_int)",
              list_of(n),
            ),
          n => Printf.sprintf("map(%s, string_of_int)", list_of(n)),
        );
        check_constant_overhead(
          "lambda through ?",
          n =>
            Printf.sprintf(
              "let apply_all = fun (xs, g) -> map(xs, g) in apply_all(%s, fun x -> x + 1)",
              list_of(n),
            ),
          n => Printf.sprintf("map(%s, fun x -> x + 1)", list_of(n)),
        );
        check_constant_overhead(
          "parenthesized tuple argument to map",
          n =>
            Printf.sprintf(
              "let xs : ? = %s in map((xs, fun n : Int -> n + 1))",
              list_of(n),
            ),
          n =>
            Printf.sprintf(
              "let xs : [Int] = %s in map((xs, fun n : Int -> n + 1))",
              list_of(n),
            ),
        );
      },
    ),
  ],
);
