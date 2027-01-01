open Alcotest;
open Language;
open Test_Evaluator_Prelude;

open IdTagged.FreshGrammar;
open Exp;

/* Names carried by the Fun / TypFun nodes of an evaluation result. */
let fn_names = (d: Language.Exp.t): list(option(string)) => {
  let names = ref([]);
  let _ =
    Language.Exp.map_term(
      ~f_exp=
        (continue, e: Language.Exp.t) => {
          switch (e.term) {
          | Fun(_, _, _, n)
          | TypFun(_, _, n) => names := [n, ...names^]
          | _ => ()
          };
          continue(e);
        },
      d,
    );
  List.rev(names^);
};

let names_function_test = (name, src, expected) =>
  test_case(name, `Quick, () =>
    check(
      Alcotest.(list(option(string))),
      src,
      [Some(expected)],
      fn_names(parse_and_evaluate(src)),
    )
  );

/* A call through arrow casts, `(f : A -> B)(x)`, calls f on `x : A` and
   casts its result to B in one step (Transition's Ap). These pin each way
   that step can end: a step of the function, or a stuck call or a
   constructor, which is final with its result casts pushed in. The result
   is printed with its casts shown, as the CLI's `run` prints it. */
let cast_call_test = (name, src, expected) =>
  test_case(name, `Quick, () =>
    check(
      Alcotest.string,
      src,
      expected,
      printed_with_ascriptions(parse_and_evaluate(src)),
    )
  );

let cast_call_tests = [
  cast_call_test(
    "Call through casts: a builtin under two cast layers",
    /* Distinct incompatible results keep both layers visible in order. */
    {|let g : String -> Bool = string_length in let k : String -> Float = g in k("ab")|},
    "2:Bool:Float",
  ),
  cast_call_test(
    "Call through casts: a failed argument cast leaves the call stuck",
    {|let k : String -> Int = string_length in k(3)|},
    "string_length(3:String):Int",
  ),
  cast_call_test(
    "Call through casts: a hole is a stuck call with its result cast",
    {|let h : Int -> Int = ? in h(1)|},
    "?(1):Int",
  ),
  cast_call_test(
    "Call through casts: a constructor",
    {|type T = A(Int) + B in let c : Int -> T = A in c(1)|},
    "A(1)",
  ),
  cast_call_test(
    "Call through casts: a pipeline",
    {|let k : String -> Int = string_length in "abc" |> k|},
    "3",
  ),
  cast_call_test(
    "Call through casts: a stuck pipeline stays a pipeline",
    {|let h : Int -> Int = ? in 1 |> h|},
    "(1 |> ?):Int",
  ),
  cast_call_test(
    "Call through casts: print's final step still runs its result cast",
    {|let p : String -> () = print in p("x")|},
    "()",
  ),
  cast_call_test(
    "Call through casts: a failed result cast stays on the unit from print",
    {|let p : String -> Int = print in p("x")|},
    "():Int",
  ),
];

let tests = (
  "Evaluator.Functions",
  [
    /* An elaborated negation keeps its kind when a step re-checks it. */
    test_case("Preservation: - undefined:Float:?_?", `Quick, () =>
      one_step_preserves("- undefined:Float:?_?")
    ),
    /* The step drops the scrutinee's ascription, so the case goes from `?` to
       Float under a negation elaborated as Int's. */
    test_case("Preservation: negating a case that yields a float", `Quick, () =>
      one_step_preserves("- case 1.5 : ? | x => x end")
    ),
    test_case("Function deferral", `Quick, () =>
      evaluation_test(
        "string_sub(\"hello\", 1, _)(2)",
        string("el"),
        ap(
          Forward,
          deferred_ap(
            var("string_sub"),
            [string("hello"), int(1), deferral(InAp)],
          ),
          int(2),
        ),
      )
    ),
    test_case("Ascribed lambda applied", `Quick, () =>
      parse_and_evaluate_test("2", {|((fun a -> a):  ? -> ? )(2:  ?): Int|})
    ),
    test_case("eg", `Quick, () =>
      parse_and_evaluate_test("2", {|(fun (a=a): ((a=Int)) -> a: ?)(a=2)|})
    ),
    test_case("Deferral applied to hole", `Quick, () =>
      evaluation_test(
        "?(_, _, 3)(1., true)",
        ap(Forward, empty_hole(), tuple([float(1.), bool(true), int(3)])),
        ap(
          Forward,
          deferred_ap(
            empty_hole(),
            [deferral(InAp), deferral(InAp), int(3)],
          ),
          tuple([float(1.), bool(true)]),
        ),
      )
    ),
    test_case("Deferral applied to unknown type", `Quick, () =>
      parse_and_evaluate_test(
        {|"llo"|},
        {|(string_sub : ?)(_, 2, 3)("hello")|},
      )
    ),
    test_case(
      "Ascription around deferral",
      `Quick,
      () => {
        parse_and_evaluate_test(
          {|[]|},
          {|let f : ? -> ? = map(_, fun _ -> 1) in f([])|},
        );
        parse_and_evaluate_test(
          {|[1.0 : Int, 2.0 : Int]|},
          {|let f : [Int] -> ? = map(_, fun i -> i) in f([1.0 : ?, 2.0 : ?] : ?)|},
        );
        /* A known conflict stops before map can take the list apart. */
        switch (
          parse_and_evaluate(
            {|let f : [Int] -> ? = map(_, fun i -> i) in f([1.0, 2.0] : ?)|},
          ).
            term
        ) {
        | Match(v, _) =>
          check(
            testable_core_exp,
            "the input cast",
            parse_exp("[1.0, 2.0] : [Int]"),
            v,
          )
        /* Only a suspended match exposes the input map is waiting on. */
        | _ => fail("map must wait for its input")
        };
        parse_and_evaluate_test(
          {|[1.0 : Int, 2.0 : Int]|},
          {|let f : ? ->  [Int]  = map(_, fun i -> i) in f([1.0, 2.0] : ?)|},
        );
      },
    ),
    test_case("Variable capture", `Quick, () =>
      evaluation_test(
        {|let u = 5 in let f = fun () -> u in let u = 3 in f()|},
        int(5),
        let_(
          Pat.(var("u")),
          int(5),
          let_(
            Pat.(var("f")),
            fn(Pat.(tuple([])), var("u"), None, None),
            let_(
              Pat.(var("u")),
              int(3),
              ap(Forward, var("f"), tuple([])),
            ),
          ),
        ),
      )
    ),
    test_case("Unbound lookup", `Quick, () =>
      evaluation_test(
        "(fun x -> x)(x)",
        var("x"),
        ap(Forward, fn(Pat.(var("x")), var("x"), None, None), var("x")),
      )
    ),
    test_case(
      "Typfun application",
      `Quick,
      () => {
        evaluation_test(
          "(typfun T -> fun x : T-> x)@<Int>(2)",
          int(2),
          ap(
            Forward,
            typ_ap(
              typ_fun(
                TPat.(var("T")),
                fn(
                  Pat.(asc(var("x"), Typ.var("T"))),
                  var("x"),
                  None,
                  None,
                ),
                None,
              ),
              Typ.int(),
            ),
            int(2),
          ),
        );
        parse_and_evaluate_test(
          {|(1,1)|},
          {|let dub = typfun T -> fun x : T -> (x, x) : (T, T) in
          let ascribed = dub : poly a -> a -> (a, a) in
          ascribed@<Int>(1)|},
        );
      },
    ),
    test_case("Shadowed type function variable applied", `Quick, () =>
      parse_and_evaluate_test(
        "true",
        {|(typfun T -> fun (t : T) -> (typfun T -> t)@<Int>)@<Bool>(true)|},
      )
    ),
    test_case("ADT Buffer", `Quick, () =>
      parse_and_evaluate_test(
        {|true|},
        {|type Exp =
  + Var(String)
  + Lam(String, Exp)
+ Ap(Exp, Exp) in

let exp_equal: (Exp, Exp) -> Bool =
  fun es ->
    case es
      | Var(x), Var(y) => x== y
      | Lam(x1, e1), Lam(x2, e2) =>
        x1== x2 && exp_equal(e1, e2)
      | Ap(e1, e2), Ap(e3, e4) =>
        exp_equal(e1, e3) && exp_equal(e2, e4)
| _ => false end in

type Result =
  + Error(String)
  + Ok(Exp)
in

let result_equal: (Result, Result) -> Bool =
  fun rs ->
    case rs
      | Ok(e1), Ok(e2) => exp_equal(e1, e2)
      | Error(e1), Error(e2) => e1== e2
| _ => false end in

result_equal(
  Ok(Lam("yo", Var("yo"))),
Ok(Lam("yo", Var("yo"))))|},
      )
    ),
    test_case(
      "Single deferral produces single value not singleton tuple", `Quick, () =>
      evaluation_test(
        "let f = fun x -> x in f(_)(42)",
        int(42),
        ap(
          Forward,
          deferred_ap(
            fn(Pat.(var("f")), var("f"), None, None),
            [deferral(InAp)],
          ),
          int(42),
        ),
      )
    ),
    names_function_test(
      "Parenthesized let-bound function keeps its name",
      {|let f = (fun x -> x) in f|},
      "f",
    ),
    names_function_test(
      "Folded let-bound function keeps its name",
      {|let f = ^^fold(fun x -> x) in f|},
      "f",
    ),
    names_function_test(
      "Ascribed let-bound function keeps its name",
      {|let f = (fun x -> x : Int -> Int) in f|},
      "f",
    ),
    names_function_test(
      "Fixpoint let-bound function keeps its name",
      {|let g = fix f -> fun x -> x in g|},
      "g",
    ),
    test_case("assign_name_if_none names through Parens", `Quick, () =>
      check(
        Alcotest.(list(option(string))),
        "assign_name_if_none through Parens",
        [Some("f@<Int>")],
        fn_names(
          DHExp.assign_name_if_none(
            parens(fn(Pat.var("x"), var("x"), None, None)),
            Some("f@<Int>"),
          ),
        ),
      )
    ),
  ]
  @ cast_call_tests,
);
