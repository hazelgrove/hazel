open Alcotest;
open Test_Evaluator_Prelude;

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

/* The types on a name of a binder, wherever they are written on it, are those of
   its recursive uses. The base case gives "bad". A cast to the result type
   Int must stop it before the case expression can return 7. The last two
   programs check the same cast on nonrecursive bindings. */
let stops_at_the_cast = {
  let setup = {|let bad : ? = "bad" in let seven : ? = 7 in let one : ? = 1 in |};
  let use = {|case r | "bad" => seven | _ => one end|};
  let f =
    {|(fun n -> if n == 0 then bad else let r : ? = f(0) in |} ++ use ++ ")";
  let two = "(" ++ f ++ ", fun x -> x)";
  let recursive = (name, binder, def) => (
    name,
    Printf.sprintf("let %s = %s in f(1)", binder, def),
  );
  List.map(
    [
      recursive(
        "of two names, inside a tuple's type",
        "((f : Int -> Int), g) : (?, ?)",
        two,
      ),
      recursive(
        "of two names, inside a `?`",
        "((f : Int -> Int), g) : ?",
        two,
      ),
      (
        "of two names in a module, inside a `?`",
        "module M = { let ((f : Int -> Int), g) : ? = "
        ++ two
        ++ " } in M.f(1)",
      ),
      (
        "of two names in a module checked at a signature",
        "module M : { let f : Int -> Int } = { let ((f : Int -> Int), g) : ? = "
        ++ two
        ++ " } in M.f(1)",
      ),
      recursive("of one name, inside a `?`", "(f : Int -> Int) : ?", f),
      recursive("inside one that says less", "(f : Int -> Int) : ? -> ?", f),
      recursive("inside a fold", "^^fold((f : Int -> Int)) : ?", f),
      (
        "inside a type alias",
        "type T = Int -> Int in let ((f : Int -> ?) : ?) : T = "
        ++ f
        ++ " in f(1)",
      ),
      recursive("in two halves", "((f : ? -> Int) : ?) : Int -> ?", f),
      recursive(
        "inside a `?`, in conflict with one around that",
        "((f : Int -> Int) : ?) : Int -> String",
        f,
      ),
      recursive(
        "inside a `?`, in conflict with one part of a tuple's",
        "(((f : Int -> Int) : ?), g) : (Int -> String, ?)",
        two,
      ),
      recursive(
        "inside a labeled tuple's type",
        "(a=(f : Int -> Int), b=g) : (a=?, b=?)",
        "(a=" ++ f ++ ", b=fun x -> x)",
      ),
      (
        "of a fix",
        "let f = fix ((f : Int -> Int) : ?) -> " ++ f ++ " in f(1)",
      ),
      (
        "of a fix, in conflict with one around a `?`",
        "let f = fix (((f : Int -> Int) : ?) : Int -> String) -> "
        ++ f
        ++ " in f(1)",
      ),
      (
        "of a fix of two names",
        "let (f, _) = fix (((f : Int -> Int), g) : ?) -> " ++ two ++ " in f(1)",
      ),
      (
        "of a let that is not recursive",
        "let ((h : Int -> Int), g) : (?, ?) = (fun n -> bad, 1) in let r : ? = h(0) in "
        ++ use,
      ),
      (
        "of a parameter",
        "(fun (((h : Int -> Int), g) : (?, ?)) -> let r : ? = h(0) in "
        ++ use
        ++ ")((fun n -> bad, 1))",
      ),
    ],
    ~f=((name, code)) =>
    test_case(
      "A function's type written on a binder counts: " ++ name,
      `Quick,
      () => {
        let result = evaluate(elaborate(parse_exp(setup ++ code)));
        let failed = ref(false);
        ignore(
          Language.Exp.map_term(
            ~f_exp=
              (continue, e: Language.Exp.t) => {
                switch (e.term) {
                | Asc(
                    { term: Atom(String("bad")), _ },
                    { term: Atom(Int), _ },
                  ) =>
                  failed := true
                /* Intentionally a wildcard: only that cast is looked for. */
                | _ => ()
                };
                continue(e);
              },
            result,
          ),
        );
        check(bool, setup ++ code, true, failed^);
      },
    )
  );
};

/* A type around the one closest to a name, in conflict with it behind a `?`, is
   still that of the whole: what the whole gives is cast to it, in a `fix` and
   in a `let`, which casts it to the type of its name after that. */
let whole_has_the_outer_type = {
  let one = "((f : Int -> Int) : ?) : Int -> String";
  let two = "(((f : Int -> Int) : ?), g) : (Int -> String, ?)";
  let def = "(fun n -> if n == 5 then f(0) else 1)";
  List.map(
    ~f=
      ((name, code, casts)) =>
        test_case(
          "The outer type on a binder is that of the whole: " ++ name,
          `Quick,
          () => {
            let rec casts_of = (e: Language.Exp.t) =>
              switch (e.term) {
              | Asc(e, ty) => casts_of(e) @ [ty]
              | Parens(e) => casts_of(e)
              /* Any other form is what is cast. */
              | _ =>
                check(dhexp_typ, code, parse_exp("1"), e);
                [];
              };
            check(
              list(Test_Statics_Prelude.testable_typ),
              code,
              List.map(casts, ~f=Test_Statics_Prelude.parse_typ),
              casts_of(evaluate(elaborate(parse_exp(code)))),
            );
          },
        ),
    [
      ("a fix", Printf.sprintf("(fix (%s) -> %s)(0)", one, def), ["String"]),
      (
        "a let",
        Printf.sprintf("let %s = %s in f(0)", one, def),
        ["String", "Int"],
      ),
      (
        "a fix of two names",
        Printf.sprintf(
          "let (f, _) = fix (%s) -> (%s, fun x -> x) in f(0)",
          two,
          def,
        ),
        ["String"],
      ),
      (
        "a let of two names",
        Printf.sprintf("let %s = (%s, fun x -> x) in f(0)", two, def),
        ["String", "Int"],
      ),
    ],
  );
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

/* An entry with a repeated label has the place and the expected type that it has
   without the label, so a type or a tuple there that does not fit stops the fix
   just as it does without. */
let runs_as_without = (name, ~without, program) =>
  test_case("A fix gives the same without " ++ name, `Quick, () =>
    evaluation_test(
      program,
      parse_and_evaluate(without),
      elaborate(parse_exp(program)),
    )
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

/* The `?` hides which entry of the value the one without a label is. A let
   that is not recursive waits there too. */
let waits_where_the_label_is_hidden =
  List.map(
    [
      (
        "a let that is not recursive",
        {|let ((g, a=(f : Int -> Int)) : ?) : (a=?, ?) =
            (a=fun n -> n, fun s -> s)
          in g("x")|},
      ),
      (
        "a recursive let",
        {|let ((g, a=(f : Int -> Int)) : ?) : (a=?, ?) =
            (a=fun n -> f(n), fun s -> if s == "" then "" else g(""))
          in g("x")|},
      ),
      (
        "a fix",
        {|let r : (a=?, ?) = fix ((g, a=(f : Int -> Int)) : ?) ->
          (a=fun n -> f(n), fun s -> if s == "" then "" else g(""))
        in let (_, h) = r in h("x")|},
      ),
    ],
    ~f=((name, code)) =>
    test_case(
      "A partly labeled tuple in the opposite order behind a ? waits: " ++ name,
      `Quick,
      ()
      /* What is left has the pattern that waits in it. */
      =>
        if (!String.equal(Test_Statics_Binders.see(code).result, "waits")) {
          fail(code);
        }
      )
  );

let tests = (
  "Evaluator.Fixpoints",
  runs_where_open
  @ [
    test_case(
      "A call still reaches the function shadowed by a plain sibling",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "8",
        "let fg = fun _ -> 8 in let (f,fg) = (fun _ -> fg(1),2) in f(0)",
      )
    ),
    test_case("A label around a pair preserves recursion", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        "let f = fun _ -> 8 in let (a=(f,x)) = (fun n -> if n < 1 then 1 else f(n - 1),2) in f(1)",
      )
    ),
    test_case("Nested labels preserve recursion", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        "let f = fun _ -> 8 in let (a=(b=f)) = fun n -> if n < 1 then 1 else f(n - 1) in f(1)",
      )
    ),
    test_case(
      "A projected function recurses beside a discarded list", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        "let f = (a=(fun n -> if n == 0 then 0 else 1 + f(n - 1)), b=[fun x -> f(x)]).a in f(2)",
      )
    ),
    test_case("A singleton label keeps the recursive call local", `Quick, () =>
      parse_and_evaluate_test(
        "0",
        "let f = fun _ -> 9 in let (a=f) = fun n -> if n < 1 then 0 else f(n - 1) in f(1)",
      )
    ),
    test_case("A lifted plain entry avoids outer sibling", `Quick, () =>
      parse_and_evaluate_test(
        "7",
        "let sibling = 7 in let (f,x) = (fun n -> if n < 1 then sibling else f(n - 1),1) in f(1)",
      )
    ),
    Test_Stepper.steps_to_value(
      "The stepper keeps the outer f for a plain entry",
      "let f = fun _ -> 8 in let (f, x) = (fun n -> if n < 1 then 3 else f(n - 1), f(1)) in (f(2), x)",
    ),
    test_case("The pattern type supplies the labels for recursion", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        "let (f,x) : (a=Int -> Int,b=Int) = (b=9,a=fun n -> if n < 1 then 0 else 1 + f(n - 1)) in f(2)",
      )
    ),
    test_case("Module members still see preceding definitions", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        "let x = 1 in module M = {let x = 2; let f = fun n -> x} in M.f(0)",
      )
    ),
    test_case("A function sees the outer x", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        "let x = 1 in let (f, x) = (fun y -> x, 2) in f(0)",
      )
    ),
    test_case("Both entries read the outer x", `Quick, () =>
      parse_and_evaluate_test(
        "(1, 2)",
        "let x = 1 in let (f, x) = (fun y -> x, x + 1) in (f(0), x)",
      )
    ),
    test_case(
      "Recursion across a nested tuple uses the outer value", `Quick, () =>
      parse_and_evaluate_test(
        "5",
        {|let x = 3 in let ((f, x), g) =
            ((fun n -> if n < 1 then x else 1 + g(n - 1), 9),
             fun n -> f(n))
          in g(2)|},
      )
    ),
    test_case("A function beside a `_` is recursive", `Quick, () =>
      List.iter(["2", "fun m -> m"], ~f=ignored =>
        parse_and_evaluate_test(
          "2",
          Printf.sprintf(
            "let (f, _) = (fun n -> if n < 1 then 0 else 1 + f(n - 1), %s) in f(2)",
            ignored,
          ),
        )
      )
    ),
    test_case("The arrow follows its label past a plain value", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        {|let x = 1 in let (a=f, b=x) : (a=Int -> Int, b=Int) =
            (b=8, a=fun n -> if n < 1 then 0 else x + f(n - 1))
          in f(2)|},
      )
    ),
    test_case(
      "A recursive let gives each label its own type behind a ?", `Quick, () =>
      parse_and_evaluate_test(
        {|""|},
        {|let ((b=g, a=(f : Int -> Int)) : ?) : (a=?, b=?) =
            (a=fun n -> if n == 0 then 0 else f(n - 1),
             b=fun s -> if s == "" then "" else g(""))
          in g("x")|},
      )
    ),
    runs(
      "names in another order than the whole",
      "1",
      "case (fix ((y=f, x=g) : (x=?, y=?)) : ? -> (y=1, x=true)) | (p, q) => p end",
    ),
    runs(
      "the opposite order behind a ? from the expected type",
      {|""|},
      {|let r : (a=?, b=?) = fix ((b=g, a=(f : Int -> Int)) : ?) ->
          (a=fun n -> if n == 0 then 0 else f(n - 1),
           b=fun s -> if s == "" then "" else g(""))
        in r.b("x")|},
    ),
    runs_in_pair("an unexpected label", "(a=x, y)"),
    runs_in_pair("a repeated unexpected label", "(a=x, a=y)"),
    runs_in_pair("a malformed label", "(1=x, y)"),
    runs_in_pair("an empty label", "(?=x, y)"),
    runs_in_pair("too many entries", "(x, y, z)"),
    runs_in_labeled_pair("another label", "(a=x, c=y)"),
    runs_in_labeled_pair("a repeated label", "(a=x, a=y)"),
    runs_as_without(
      "a repeated label on an entry with a type",
      ~without=
        "let p : (a=Int, b=Int) = fix (x, y : String) -> (a=1, b=2) in p",
      "let p : (a=Int, b=Int) = fix (a=x, a=y : String) -> (a=1, b=2) in p",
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
    runs_as_without(
      "a repeated label on an entry with a tuple",
      ~without="let p : (a=?, b=Int) = fix ((x, y), z) -> (a=1, b=2) in p",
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
    test_case("Recursive call sees definition-site bindings", `Quick, () =>
      parse_and_evaluate_test(
        {|1|},
        {|let z = 1 in let f = fun n -> if n == 0 then z else (let z = 100 in f(n - 1)) in f(1)|},
      )
    ),
    test_case(
      "Definition-side tuple ascription orders recursive names",
      `Quick,
      () => {
        parse_and_evaluate_test(
          "7",
          "let x = 7 in let (f,x) = ((b=9,a=fun n -> x) : (a=Int -> Int,b=Int)) in f(0)",
        );
        parse_and_evaluate_test(
          "(7, 9)",
          "let x = 7 in let (f,x) = ((b=9,a=fun n -> if n < 1 then x else f(n - 1)) : (a=Int -> Int,b=Int)) in (f(2), x)",
        );
        parse_and_evaluate_test(
          "(7, 9)",
          "type T = (a=Int -> Int,b=Int) in let x = 7 in let (f,x) = ((b=9,a=fun n -> x) : T) in (f(0), x)",
        );
        parse_and_evaluate_test(
          "(7, 9, 1)",
          "let x = 7 in let ((f,x),y) = (((b=9,a=fun n -> x),1) : ((a=Int -> Int,b=Int),Int)) in (f(0), x, y)",
        );
      },
    ),
    ...stops_at_the_cast
       @ whole_has_the_outer_type
       @ waits_where_the_label_is_hidden,
  ],
);
