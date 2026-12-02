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
          | TypFun(_, _, n) =>
            names := [Option.map(n, ~f=FnName.to_string), ...names^]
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

let tests = (
  "Evaluator.Functions",
  [
    test_case("Function deferral", `Quick, () =>
      evaluation_test(
        "string_sub(\"hello\", 1, _)(2)",
        string("el"),
        ap(
          Forward,
          deferred_ap(
            var(Var.of_literal("string_sub")),
            [string("hello"), int(1), deferral()],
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
          deferred_ap(empty_hole(), [deferral(), deferral(), int(3)]),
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
          {|let f : [Int] -> ? = map(_, fun i -> i) in f([1.0, 2.0] : ?)|},
        );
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
          Pat.(var(Var.of_literal("u"))),
          int(5),
          let_(
            Pat.(var(Var.of_literal("f"))),
            fun_(Pat.(tuple([])), var(Var.of_literal("u")), None, None),
            let_(
              Pat.(var(Var.of_literal("u"))),
              int(3),
              ap(Forward, var(Var.of_literal("f")), tuple([])),
            ),
          ),
        ),
      )
    ),
    test_case("Unbound lookup", `Quick, () =>
      evaluation_test(
        "(fun x -> x)(x)",
        var(Var.of_literal("x")),
        ap(
          Forward,
          fun_(
            Pat.(var(Var.of_literal("x"))),
            var(Var.of_literal("x")),
            None,
            None,
          ),
          var(Var.of_literal("x")),
        ),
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
                TPat.(var(TypVar.of_literal("T"))),
                fun_(
                  Pat.(
                    asc(
                      var(Var.of_literal("x")),
                      Language.Typ.compute(
                        Language.Ctx.empty,
                        Typ.var(TypVar.of_literal("T")),
                      ),
                    )
                  ),
                  var(Var.of_literal("x")),
                  None,
                  None,
                ),
                None,
              ),
              Ty.atom(Int),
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
            fun_(
              Pat.(var(Var.of_literal("f"))),
              var(Var.of_literal("f")),
              None,
              None,
            ),
            [deferral()],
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
            parens(
              fun_(
                Pat.var(Var.of_literal("x")),
                var(Var.of_literal("x")),
                None,
                None,
              ),
            ),
            Some(FnName.Instantiated(Named(Var.of_literal("f")), "Int")),
          ),
        ),
      )
    ),
  ],
);
