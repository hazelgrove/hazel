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

/* The fixpoint that the recursive `let` CODE elaborates to has the type WRITTEN
   on its binder, and so has its body, by a cast: the definition alone says
   more. */
let fixpoint_as_written = (code, written) => {
  let found = ref([]);
  let _ =
    Language.Exp.map_term(
      ~f_exp=
        (continue, e: Language.Exp.t) => {
          switch (e.term) {
          | FixF(_, { term: Asc(_, ty), _ }, _) =>
            found := [(rechecked_type(e), ty), ...found^]
          /* Intentionally a wildcard: no other form is a fixpoint whose body
             is cast. */
          | _ => ()
          };
          continue(e);
        },
      elaborate(parse_exp(code)),
    );
  let written = Test_Statics_Prelude.parse_typ(written);
  let typ = Test_Statics_Prelude.testable_typ;
  check(list(pair(typ, typ)), code, [(written, written)], found^);
};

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

/* A label marked on a fix's binder does not change what its body is checked
   against and ascribed with, so the fix runs as it does without the label. */
let runs = (name, expected, program) =>
  test_case("A fix runs whose binder has " ++ name, `Quick, () =>
    parse_and_evaluate_test(expected, program)
  );

let runs_in_pair = (name, binder) =>
  runs(
    name,
    "3",
    "let p : (Int, Int) = fix "
    ++ binder
    ++ " -> (1, 2) in let (u, v) = p in u + v",
  );

let runs_in_labeled_pair = (name, binder) =>
  runs(
    name,
    "3",
    "let p : (a=Int, b=Int) = fix " ++ binder ++ " -> (a=1, b=2) in p.a + p.b",
  );

/* Labels that are marked or empty are left out wherever `?` is expected of the
   tuple they are in, so the fix has the value of its body as it is written. */
let runs_where_open =
  List.cartesian_product(
    [
      ("a repeated label", "(a=x, a=y)"),
      ("a malformed label", "(1=x, y)"),
      ("an empty label", "(?=x, y)"),
      ("only malformed labels", "(1=x, 1=y)"),
      ("only empty labels", "(?=x, ?=y)"),
      ("a repeated label and a type", "(a=x : Int, a=y)"),
    ],
    [
      ("where nothing is expected", (b => b, e => "fix " ++ e)),
      (
        "where ? is expected",
        (b => b, e => "let p : ? = fix " ++ e ++ " in p"),
      ),
      (
        "within a tuple",
        (
          b => "(" ++ b ++ ", 3)",
          e => "let p : (?, Int) = fix " ++ e ++ " in p",
        ),
      ),
      (
        "within a labeled entry",
        (
          b => "(a=" ++ b ++ ", b=3)",
          e => "let p : (a=?, b=Int) = fix " ++ e ++ " in p",
        ),
      ),
      (
        "within a list",
        (b => "[" ++ b ++ "]", e => "let p : [?] = fix " ++ e ++ " in p"),
      ),
    ],
  )
  |> List.map(~f=(((label, entries), (place, (within, program)))) =>
       runs(
         label ++ " " ++ place,
         within("(1, 2)"),
         program(within(entries) ++ " -> " ++ within("(1, 2)")),
       )
     );

let tests = (
  "Evaluator.Fixpoints",
  runs_where_open
  @ [
    runs_in_pair("an unexpected label", "(a=x, y)"),
    runs_in_pair("a repeated unexpected label", "(a=x, a=y)"),
    runs_in_pair("a malformed label", "(1=x, y)"),
    runs_in_pair("an empty label", "(?=x, y)"),
    runs_in_pair("too many entries", "(x, y, z)"),
    runs_in_labeled_pair("another label", "(a=x, c=y)"),
    runs_in_labeled_pair("a repeated label", "(a=x, a=y)"),
    runs_in_labeled_pair(
      "a type on a repeated label's entry",
      "(a=x, a=y : String)",
    ),
    runs_in_labeled_pair("an extra label", "(a=x, b=y, c=z)"),
    runs_in_labeled_pair("a malformed label beside another", "(1=x, b=y)"),
    runs_in_labeled_pair("an empty label beside another", "(?=x, b=y)"),
    runs(
      "a label where the expected type is open",
      "3",
      "let p : (?, Int) = fix (a=x, y) -> (1, 2) in let (u, v) = p in u + v",
    ),
    runs(
      "an empty label where the expected type is open",
      "3",
      "let p : (?, Int) = fix (?=x, y) -> (1, 2) in let (u, v) = p in u + v",
    ),
    runs(
      "a good label beside repeated ones, where nothing is expected",
      "(a=1, 2, 3)",
      "fix (a=x, b=y, b=z) -> (1, 2, 3)",
    ),
    runs(
      "a repeated label within a cons, where the expected type is open",
      "[(1, 2)]",
      "let p : ? = fix (a=x, a=y)::t -> [(1, 2)] in p",
    ),
    runs(
      "a label in a list whose elements are open",
      "[(a=1, 2)]",
      "let p : [(?, ?)] = fix [(a=x, y)] -> [(1, 2)] in p",
    ),
    runs(
      "a tuple in an entry of a tuple of the wrong size",
      "(1, (a=2, b=3))",
      "let p : (?, (a=Int, b=Int)) = fix (c=x, (a=y, b=z), w) -> (1, (a=2, b=3)) in p",
    ),
    runs(
      "a tuple in the entry of a repeated label",
      "(a=1, b=2)",
      "let p : (a=?, b=Int) = fix (a=(x, y), a=z) -> (a=1, b=2) in p",
    ),
    runs(
      "a tuple in the entry of an unexpected label",
      "(b=1, c=2)",
      "let p : (b=?, c=Int) = fix (a=(x, y), z) -> (1, 2) in p",
    ),
    runs(
      "a label within an entry with an empty label",
      "(1, (a=2, 3))",
      "let p : (Int, (?, ?)) = fix (x, ?=(a=y, z)) -> (1, (2, 3)) in p",
    ),
    runs(
      "a label within a list",
      "3",
      "let p : [(Int, Int)] = fix [(a=x, y)] -> [(1, 2)] in case p | [(u, v)] => u + v | _ => 0 end",
    ),
    runs(
      "a label within a cons",
      "3",
      "let p : [(Int, Int)] = fix (a=x, y)::t -> [(1, 2)] in case p | [(u, v)] => u + v | _ => 0 end",
    ),
    runs(
      "elements written with different types, in a list",
      "true",
      {|let p : [?] = fix [x : String, y : Bool] -> ["s", true] in case p | [a, b] => b | _ => false end|},
    ),
    runs(
      "a recursive function, where an alias is expected",
      "5",
      "type T = (Int, Int -> Int) in let p : T = fix (x, f) -> (1, fun n -> if n < 1 then 5 else f(n - 1)) in let (_, g) = p in g(2)",
    ),
    runs(
      "a recursive function, where an alias is expected of it",
      "5",
      "type T = Int -> Int in let p : (Int, T) = fix (x, f) -> (1, fun n -> if n < 1 then 5 else f(n - 1)) in let (_, g) = p in g(2)",
    ),
    runs(
      "only a variable, where an alias is expected",
      "5",
      "type T = Int -> Int in let g : T = fix f -> fun n -> if n < 1 then 5 else f(n - 1) in g(2)",
    ),
    runs(
      "labels on mutually recursive functions",
      "true",
      {|let (even, odd) : (even=Int -> Bool, odd=Int -> Bool) =
          fix (even=e, odd=o) ->
            (fun n -> if n == 0 then true else o(n - 1),
             fun n -> if n == 0 then false else e(n - 1)) in
        even(4)|},
    ),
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
    /* The double space in `(fix  -> )` is intentional: the pattern is empty
     * (a hole), so keep it when reformatting. */
    test_case(
      "Applying a fixpoint with hole pattern and body (#1962)", `Quick, () =>
      switch (parse_and_evaluate({|(fix  -> )()|})) {
      | {
          term: Ap(Forward, { term: EmptyHole, _ }, { term: Tuple([]), _ }),
          _,
        } =>
        ()
      | result =>
        fail(
          "expected the indeterminate application of an empty hole, got "
          ++ Language.Exp.show(result),
        )
      }
    ),
    test_case(
      "Stepping a fixpoint with hole pattern and body (#1962)", `Quick, () =>
      switch (
        full_small_step_reduction(elaborate(parse_exp({|(fix  -> )()|})))
      ) {
      | LimitedCompleted(_) => ()
      | StepLimitExceeded => fail("stepper exceeded the step limit")
      }
    ),
    test_case("Fixpoint that evaluates to the correct form", `Quick, () =>
      parse_and_evaluate_test("(1, 2)", {|let x = (1, 2) in fix f -> x|})
    ),
    test_case("Fixpoint annotated with an alias in its result", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        "type T = A + B(Int) in let g = fix (f : Int -> T) -> fun n -> if n == 0 then B(2) else f(n - 1) in case g(1) | B(y) => y | A => 0 end",
      )
    ),
    test_case("Recursive call sees definition-site bindings", `Quick, () =>
      parse_and_evaluate_test(
        {|1|},
        {|let z = 1 in let f = fun n -> if n == 0 then z else (let z = 100 in f(n - 1)) in f(1)|},
      )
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
    /* 2892/F14, F15 */
    test_case(
      "A recursive function has the type written on its binder",
      `Quick,
      () => {
        let f = "fun n -> if n == 0 then 0 else f(n - 1) in f";
        fixpoint_as_written("let f : Int -> ? = " ++ f, "Int -> ?");
        fixpoint_as_written("let (f : Int -> ?) = " ++ f, "Int -> ?");
        let both = "(fun n -> if n == 0 then 0 else o(n - 1), fun n -> e(n)) in e";
        fixpoint_as_written(
          "let (e : Int -> ?, o : Int -> Int) = " ++ both,
          "(Int -> ?, Int -> Int)",
        );
        fixpoint_as_written(
          "let ((e : Int -> ?), o : ? -> Int) = " ++ both,
          "(Int -> ?, ? -> Int)",
        );
        /* a projector on the binder changes nothing */
        fixpoint_as_written("let ^^fold((f : Int -> ?)) = " ++ f, "Int -> ?");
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
