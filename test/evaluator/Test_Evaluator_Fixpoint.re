open Alcotest;
open Test_Evaluator_Prelude;

let fix_binder_names = (e: Language.Exp.t): list(string) => {
  let names = ref([]);
  let _ =
    Language.Exp.map_term(
      ~f_exp=
        (continue, e: Language.Exp.t) => {
          switch (e.term) {
          | FixF(p, _, _) =>
            Option.iter(
              ~f=f => names := [f, ...names^],
              Language.Pat.get_var(p),
            )
          /* Intentionally a wildcard: no other form is a fixpoint, and
             continue visits the parts of each. */
          | _ => ()
          };
          continue(e);
        },
      e,
    );
  names^;
};

let check_fix_binders = (msg, e) =>
  check(
    list(string),
    msg,
    [],
    List.filter(~f=f => !String.equal(f, "f"), fix_binder_names(e)),
  );

/* The type E has when it is checked as a program of its own */
let rechecked_type = (e: Language.Exp.t): Language.Typ.t => {
  let (info_map, _) =
    Language.Statics.mk(
      Language.CoreSettings.on,
      Language.Builtins.ctx_init(Some(Int)),
      e,
    );
  elaborated_type(info_map, e);
};

let check_type = (msg, expected, e) =>
  check(Test_Statics_Prelude.testable_typ, msg, expected, rechecked_type(e));

/* CODE is an Int before its first step, and after each one */
let keeps_int_while_stepping = code => {
  let rec go = (n, e) => {
    check_type(
      "the program's type after " ++ string_of_int(n) ++ " steps",
      Language.IdTagged.FreshGrammar.Typ.int(),
      e,
    );
    switch (single_step(e)) {
    | Some(e) => go(n + 1, e)
    | None => check(dhexp_typ, "the result", parse_exp("0"), e)
    };
  };
  go(0, elaborate(parse_exp(code)));
};

let tests = (
  "Evaluator.Fixpoints",
  [
    test_case("Inconsistent type in fixpoint pattern", `Quick, () =>
      parse_and_evaluate_test("[] : ()", {|fix () -> []|})
    ),
    test_case("Fixpoint with boolean short circuiting", `Quick, () =>
      parse_and_evaluate_test("true", {|fix f -> true || f|})
    ),
    test_case("Fixpoint with function", `Quick, () =>
      parse_and_evaluate_test(
        "3",
        {|(fix f -> fun i -> if i > 2 then i else f(i+1))(1)|},
      )
    ),
    test_case("Mutual recursion", `Quick, () =>
      parse_and_evaluate_test(
        "false",
        {|let (even, odd) = (fix (even, odd) -> (fun n -> if n == 0 then true else odd(n - 1),
fun n -> if n == 0 then false else even(n - 1))) in even(1)|},
      )
    ),
    test_case("Fixpoint with wildcard unit type", `Quick, () =>
      parse_and_evaluate_test("()", {|fix _ : () -> test B end|})
    ),
    test_case("Fixpoint pattern ascription", `Quick, () =>
      parse_and_evaluate_test(
        "() : Bool",
        {|fix (_ : Bool) -> test false end|},
      )
    ),
    test_case("Fixpoint with type ascription", `Quick, () =>
      parse_and_evaluate_test("() : Int", {|fix 0 -> ()|})
    ),
    test_case("Substitution", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        {|let t =  1 in
          let go =
            fun i ->
          if i > 1 then t else go(i+1) in
          go(0)|},
      )
    ),
    test_case("Mutual recursion substitution", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        {|let t =  1 in
          let (go, go') =
            (fun i ->
          if i > 3 then t else go'(i+1),fun i -> if i > 3 then t else go(i+1) ) in
          go(0)|},
      )
    ),
    test_case("Fixpoint that evaluates to the correct form", `Quick, () =>
      parse_and_evaluate_test("(1, 2)", {|let x = (1, 2) in fix f -> x|})
    ),
    test_case(
      "Stepping keeps a recursive function's name",
      `Quick,
      () => {
        /* how many of the steps show a fixpoint at all */
        let rec go = (n, seen, e) => {
          check_fix_binders(
            "binders after " ++ string_of_int(n) ++ " steps",
            e,
          );
          let seen = List.is_empty(fix_binder_names(e)) ? seen : seen + 1;
          switch (n < 100 ? single_step(e) : None) {
          | Some(e) => go(n + 1, seen, e)
          | None => seen
          };
        };
        let seen =
          go(
            0,
            0,
            elaborate(
              parse_exp(
                "let f = fun n -> if n == 0 then 0 else f(n - 1) in f(3)",
              ),
            ),
          );
        check(bool, "some step shows a fixpoint", true, seen > 0);
      },
    ),
    test_case(
      "A recursive function's value keeps its name",
      `Quick,
      () => {
        let value =
          evaluate(elaborate(parse_exp("let f = fun x -> f(x) in f")));
        check_fix_binders("binders in the result", value);
        check(
          bool,
          "the result has a fixpoint",
          false,
          List.is_empty(fix_binder_names(value)),
        );
      },
    ),
    /* A fixpoint types itself from its binder, so each unrolling must keep
       the binder's type along with its name. */
    test_case(
      "Stepping keeps a recursive function's type",
      `Quick,
      () => {
        keeps_int_while_stepping(
          "let f = fun n -> if n == 0 then 0 else f(n - 1) in f(3)",
        );
        keeps_int_while_stepping(
          "let f : Int -> Int = fun n -> if n == 0 then 0 else f(n - 1) in f(3)",
        );
      },
    ),
    /* Only the binder of the fixpoint inside the value says that it returns
       an Int: no cast does. */
    test_case("A recursive function's value keeps its type", `Quick, () =>
      check_type(
        "the value's type",
        Language.IdTagged.FreshGrammar.Typ.(arrow(int(), int())),
        evaluate(
          elaborate(
            parse_exp("fix (f : Int -> Int) -> fun n : Int -> f(n)"),
          ),
        ),
      )
    ),
  ],
);
