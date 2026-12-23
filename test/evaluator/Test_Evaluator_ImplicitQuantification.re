/* Evaluating implicitly quantified definitions (#1270): the inserted
   `typfun`s and `poly` ascriptions behave as if written. */
open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let steps_to = (expected: string, src: string) =>
  check(
    step_limited,
    src,
    LimitedCompleted((
      elaborate(parse_exp(expected)),
      EvaluatorState.empty,
    )),
    full_small_step_reduction(elaborate(parse_exp(src))),
  );

let tests = (
  "Evaluator.ImplicitQuantification",
  [
    test_case("a quantified module definition can be instantiated", `Quick, () =>
      parse_and_evaluate_test("[]", {|module m : [a] = [] in m@<Int>|})
    ),
    test_case(
      "a signature's type member is not a variable to quantify (2955/F16)",
      `Quick,
      () => {
        parse_and_evaluate_test(
          "4",
          {|module M : { type T = Int; let x : T } = { type T = Int; let x = 3 } in M.x + 1|},
        );
        parse_and_evaluate_test(
          "4",
          {|module M : { type t = Int; let x : t } = { type t = Int; let x = 3 } in M.x + 1|},
        );
        parse_and_evaluate_test(
          "true",
          {|module M : { type t = Int; let f : t -> a -> a } = { type t = Int; let f = fun x -> fun y -> y } in M.f@<Bool>(1)(true)|},
        );
      },
    ),
    test_case(
      "a definition that uses its annotation's names outside a function (2955/F37)",
      `Quick,
      () => {
        parse_and_evaluate_test(
          "(1, true)",
          {|let f : a -> a = type T = a in let g(y : a) = y in fun (x : T) -> g(x) in (f@<Int>(1), f@<Bool>(true))|},
        );
        parse_and_evaluate_test(
          "(1, true)",
          {|let f : a -> a = if (let z : [a] = [] in true) then fun x -> x else ? in (f@<Int>(1), f@<Bool>(true))|},
        );
      },
    ),
    test_case(
      "each line of a signature is instantiated by itself (2955/F27)",
      `Quick,
      () => {
        parse_and_evaluate_test(
          "(1, true, [])",
          {|module M : { let id : a -> a; let l : [a] } = { let id = fun x -> x; let l = [] } in (M.id@<Int>(1), M.id@<Bool>(true), M.l@<Int>)|},
        );
        parse_and_evaluate_test(
          "(1, 2)",
          {|type S = { let k : a -> b -> a; let two : Int } in module M : S = { let k(x : c)(y : d) = x; let two = 2 } in (M.k@<Int, Bool>(1)(true), M.two)|},
        );
        /* one item uses another */
        parse_and_evaluate_test(
          "3",
          {|module M : { let id : a -> a; let ap : (a -> b) -> a -> b } = { let id = fun x -> x; let ap(f : c -> d) = fun (x : c) -> id@<d>(f(x)) } in M.ap@<Int, Int>(fun x -> x + 1)(2)|},
        );
      },
    ),
    test_case(
      "the lines of a signature inside another type quantify, too",
      `Quick,
      () => {
        let m = "{ let id = fun x -> x; let k = 1 }";
        let sig_ = "{ let id : a -> a; let k : Int }";
        List.iter(
          ~f=((expected, src)) => parse_and_evaluate_test(expected, src),
          [
            (
              "1",
              "let xs : ["
              ++ sig_
              ++ "] = ["
              ++ m
              ++ "] in case xs | m :: _ => m.id@<Int>(m.k) | [] => 0 end",
            ),
            (
              "1",
              "type R = + Mk("
              ++ sig_
              ++ ") in let r : R = Mk("
              ++ m
              ++ ") in case r | Mk(m) => m.id@<Int>(m.k) end",
            ),
            (
              "1",
              {|type R = + Nil + Mk({ let id : a -> a; let next : R }) in let r : R = Mk({ let id = fun x -> x; let next = Nil }) in case r | Mk(m) => m.id@<Int>(1) | Nil => 0 end|},
            ),
            /* `t` is the definition's, `a` the line's */
            (
              "5",
              {|let f : t -> { let get : a -> t; let k : Int } = fun (y : t) -> { let get = fun x -> y; let k = 1 } in f@<Int>(5).get@<Bool>(true)|},
            ),
          ],
        );
      },
    ),
    test_case(
      "a quantified module literal can be instantiated (2955/F9)",
      `Quick,
      () => {
        parse_and_evaluate_test(
          "[]",
          {|module M : poly a -> { let x : [a] } = { let x = [] } in (M@<Int>).x|},
        );
        parse_and_evaluate_test(
          "1",
          {|module M : poly a -> { let x : [a]; let y : Int } = { let x = []; let y = 1 } in (M@<Bool>).y|},
        );
        parse_and_evaluate_test(
          "3",
          {|module M : poly a -> { let f : a -> a } = { let f = fun x -> x } in (M@<Int>).f(3)|},
        );
      },
    ),
    test_case(
      "a quantified module literal's type alias does not escape (2955/F12)",
      `Quick,
      () => {
        let explicit = {|module M : poly a -> { let x : [a] } = typfun a -> { type T = a; let x = [] } in (true : M.T) + 1|};
        let implicit = {|module M : poly a -> { let x : [a] } = { type T = a; let x = [] } in (true : M.T) + 1|};
        /* Evaluates as under the explicit typfun. Both leave `M.T`
           unknown at run time; that both are rejected statically is
           pinned in Statics.ImplicitQuantification. */
        evaluation_test(
          implicit,
          evaluate(elaborate(parse_exp(explicit))),
          elaborate(parse_exp(implicit)),
        );
        parse_and_evaluate_test(
          "[]",
          {|module M : poly a -> { let x : [a] } = { type T = a; let x : [T] = [] } in (M@<Int>).x|},
        );
      },
    ),
    test_case("a specialized inline sum matches its concrete type", `Quick, () =>
      parse_and_evaluate_test(
        "0",
        {|let c : (+ Nil + Cons(a)) = Nil in
let d : (+ Nil + Cons(Int)) = c@<Int> in
case d | Nil => 0 | Cons(_) => 1 end|},
      )
    ),
    test_case(
      "different specializations of an inline sum are incomparable", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        "Nil == Nil",
        {|let c : (+ Nil + Cons(a)) = Nil in (c@<Int> : ?) == (c@<Bool> : ?)|},
      )
    ),
    test_case(
      "a function in either constructor type prevents equality",
      `Quick,
      () => {
        let prefix = {|type F = Int -> Int in let n : Option(a) = None in |};
        List.iter(
          [{|(None : ?) == (n@<F> : ?)|}, {|(n@<F> : ?) == (None : ?)|}],
          ~f=comparison =>
          parse_and_evaluate_test(
            ~ignore_constructor_types=true,
            "None == None",
            prefix ++ comparison,
          )
        );
        parse_and_evaluate_test(
          "true",
          prefix ++ {|(None : ?) == (n@<Int> : ?)|},
        );
      },
    ),
    test_case("an implicitly quantified id applied at Int", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        {|let id : a -> a = fun x -> x in id@<Int>(1)|},
      )
    ),
    test_case("a function literal's implicit typfun", `Quick, () =>
      parse_and_evaluate_test(
        "(true, 1)",
        {|let swap = fun (p : (a, b)) -> case p | (x, y) => (y, x) end in
swap@<Int, Bool>((1, true))|},
      )
    ),
    test_case("a left-out typfun against a poly", `Quick, () =>
      parse_and_evaluate_test(
        "\"s\"",
        {|let id : poly a -> a -> a = fun x -> x in id@<String>("s")|},
      )
    ),
    test_case("recursion under an implicit quantifier", `Quick, () =>
      parse_and_evaluate_test(
        "[\"1\", \"2\"]",
        {|let map(f : a -> b, xs : [a]) : [b] =
  case xs
  | [] => []
  | h :: t => f(h) :: map@<a, b>(f, t)
  end
in map@<Int, String>(string_of_int, [1, 2])|},
      )
    ),
    test_case("parameterized types", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        {|type List(a) = + Nil + Cons(a, List(a)) in
let len : List(a) -> Int = fun xs -> case xs | Nil => 0 | Cons(_, t) => 1 + len@<a>(t) end in
len@<Bool>(Cons(true, Cons(false, Nil)))|},
      )
    ),
    test_case("the stepper steps through the implicit typfun", `Quick, () =>
      steps_to("1", {|let id : a -> a = fun x -> x in id@<Int>(1)|})
    ),
    /* `a` stays unbound (a static error) and the program runs; quantified,
       it had no static error and got stuck applying a `typfun`. */
    test_case(
      "a function literal checked against ? is not quantified", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        {|let apply = fun f -> f(1) in apply(fun (x : a) -> x)|},
      )
    ),
    test_case("a parenthesized let annotation", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        {|let (id : a -> a) = fun x -> x in id@<Int>(1)|},
      )
    ),
    test_case(
      "a hole definition evaluates as under an explicit typfun", `Quick, () =>
      evaluation_test(
        "let x : a = ? in x@<Int>",
        evaluate(
          elaborate(
            parse_exp({|let x : poly a -> a = typfun a -> ? in x@<Int>|}),
          ),
        ),
        elaborate(parse_exp({|let x : a = ? in x@<Int>|})),
      )
    ),
    test_case(
      "nullary inline sum constructor evaluates as under explicit typfun (2955/F3)",
      `Quick,
      () =>
      evaluation_test(
        "let c : (+ Nil + Cons(a)) = Nil in c@<Int>",
        evaluate(
          elaborate(
            parse_exp(
              {|let c : poly a -> (+ Nil + Cons(a)) = typfun a -> Nil in c@<Int>|},
            ),
          ),
        ),
        elaborate(parse_exp({|let c : (+ Nil + Cons(a)) = Nil in c@<Int>|})),
      )
    ),
    test_case(
      "nullary named non-parameterized constructor evaluates as under explicit typfun (2955/F3)",
      `Quick,
      () =>
      evaluation_test(
        "type Color = + Red + Blue in let c : poly a -> Color = Red in c@<Int>",
        evaluate(
          elaborate(
            parse_exp(
              {|type Color = + Red + Blue in let c : poly a -> Color = typfun a -> Red in c@<Int>|},
            ),
          ),
        ),
        elaborate(
          parse_exp(
            {|type Color = + Red + Blue in let c : poly a -> Color = Red in c@<Int>|},
          ),
        ),
      )
    ),
  ],
);
