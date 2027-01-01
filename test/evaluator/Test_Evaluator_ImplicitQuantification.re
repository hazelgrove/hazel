/* Evaluating implicitly quantified definitions (#1270): the inserted
   `typfun`s and `poly` ascriptions behave as if written. */
open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* As in Test_Evaluator_Prelude, but read at once: the tests are of values, and
   have many programs. */
let parse_exp = AtOnce.exp;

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

/* Each program has the value, and no static errors. */
let have_values = (programs: list((string, string))) =>
  List.iter(
    programs,
    ~f=((value, program)) => {
      let (info_map, elab) =
        StandaloneProgram.statics_and_elab(parse_exp(program));
      check(
        list(string),
        program ++ ": static errors",
        [],
        Haz3lcore.ErrorPrint.all(info_map),
      );
      evaluation_test(program, parse_exp(value), elab);
    },
  );

let tests = (
  "Evaluator.ImplicitQuantification",
  [
    test_case(
      "a signature of one line, bound by a let or inside a module", `Quick, () =>
      have_values([
        (
          "1",
          "let m : { let id : a -> a } = { let id = fun x -> x } in m.id@<Int>(1)",
        ),
        (
          "1",
          "module M = { module N : { let id : a -> a } = { let id = fun x -> x } } in M.N.id@<Int>(1)",
        ),
        (
          "1",
          "module M = { module N = { module O : { let id : a -> a } = { let id = fun x -> x } } } in M.N.O.id@<Int>(1)",
        ),
        (
          "1",
          "module M : { let n : { let id : a -> a } } = { let n = { let id = fun x -> x } } in M.n.id@<Int>(1)",
        ),
        (
          "1",
          "module M : { module N : { let id : a -> a } } = { module N = { let id = fun x -> x } } in M.N.id@<Int>(1)",
        ),
        (
          "1",
          "module M : { module n : poly a -> a -> a } = { module n = fun x -> x } in M.n@<Int>(1)",
        ),
        (
          "1",
          "let m : { let id : a -> a } = if true then { let id = fun x -> x } else { let id = fun y -> y } in m.id@<Int>(1)",
        ),
        (
          "1",
          "let m : { let f : (l = a) -> a } = { let f(l = x) = x } in m.f@<Int>(1)",
        ),
        (
          "1",
          "let m : { let id : a -> a } = { let id = fun x -> x } in let n : { let id : b -> b } = m in n.id@<Int>(1)",
        ),
      ])
    ),
    test_case("a literal in a list of polymorphic values", `Quick, () =>
      have_values([
        (
          "8",
          "let z : [poly p -> ?] = [7] in case z :: [[7]] | _ :: x2 :: _ => (case x2 | [f] => f@<Int> + 1 | _ => 0 end) | _ => 0 end",
        ),
      ])
    ),
    test_case(
      "a value lifted into a tuple of one label with a quantified type",
      `Quick,
      () =>
      have_values([
        ("1", "let t : (l = a -> a) = fun x -> x in (t@<Int>).l(1)"),
        ("1", "let t : (l = a -> a) = (l = fun x -> x) in (t@<Int>).l(1)"),
        ("1", "let t : (l = poly a -> a -> a) = fun x -> x in t.l@<Int>(1)"),
        ("1", "let t : (o = (i = a -> a)) = fun x -> x in (t@<Int>).o.i(1)"),
        (
          "1",
          "let t : (l = a -> a) = if true then fun x -> x else (l = fun x -> x) in (t@<Int>).l(1)",
        ),
        (
          "0",
          "let t : (l = Option(a)) = None in case (t@<Int>).l | None => 0 | Some(n) => n end",
        ),
        (
          "0",
          "let t : (l = poly a -> Option(a)) = None in case t.l@<Int> | None => 0 | Some(n) => n end",
        ),
        (
          "1",
          "let id : a -> a = fun x -> x in let t : (l = poly b -> b -> b) = id in t.l@<Int>(1)",
        ),
        (
          "(l=1)",
          "let id : a -> a = fun x -> x in let t : (l = Int) = id@<(l = Int)>(1) in t",
        ),
      ])
    ),
    test_case(
      "fields of quantified types, in the order of the type", `Quick, () =>
      have_values([
        (
          "(1, 3)",
          "let t : (id = a -> a, n = Int) = (n = 3, id = fun x -> x) in ((t@<Int>).id(1), (t@<Int>).n)",
        ),
        (
          "(1, 3)",
          "let t : (id = poly a -> a -> a, n = Int) = (n = 3, id = fun x -> x) in (t.id@<Int>(1), t.n)",
        ),
        (
          "(true, 1)",
          "let f : (l = a, m = b) -> (b, a) = fun (m = x, l = y) -> (x, y) in f@<Int, Bool>(1, true)",
        ),
        (
          "(true, 1)",
          "let f = fun (x : a, l = y : b) -> (y, x) in f@<Int, Bool>(l = true, 1)",
        ),
      ])
    ),
    test_case("a partial application of a quantified function", `Quick, () =>
      have_values([
        (
          "1",
          "let f : (l = a) -> a = fun p -> p.l in let g = f@<Int>(_) in g(1)",
        ),
        (
          "1",
          "let f : (l = a, m = b) -> a = fun p -> p.l in let g = f@<Int, Bool>(m = _, l = 1) in g(true)",
        ),
      ])
    ),
    test_case("type functions at quantified arguments", `Quick, () =>
      have_values([
        (
          "1",
          "type F(x) = (l = x) in let f : F(a -> a) = fun y -> y in (f@<Int>).l(1)",
        ),
        (
          "1",
          "type F(x) = (l = x) in let f : F(poly a -> a -> a) = fun y -> y in f.l@<Int>(1)",
        ),
        (
          "true",
          "type F(x) = (l = poly a -> x -> a -> a) in let f : F(b) = fun y -> fun z -> z in (f@<Int>).l@<Bool>(1)(true)",
        ),
        (
          "true",
          "type F(x) = poly a -> (l = x -> a -> a) in let f : F(b) = fun y -> fun z -> z in ((f@<Int>)@<Bool>).l(1)(true)",
        ),
        (
          "2",
          "type T(x) = L + N(l = x, k = T(x)) in let size : T(a) -> Int = fun t -> case t | L => 0 | N(l = _, k = r) => 1 + size@<a>(r) end in size@<Int>(N(k = N(1, L), l = 2))",
        ),
        (
          "1",
          "type S(t) = { let mk : t -> a -> t } in module M : S(Int) = { let mk = fun x -> fun y -> x } in M.mk@<Bool>(1)(true)",
        ),
      ])
    ),
    test_case(
      "a module function binds the types of its arguments throughout its result",
      `Quick,
      () =>
      have_values([
        (
          "[1, 3]",
          {|type Order(a) = { let le : (a, a) -> Bool } in
module IntOrder : Order(Int) = { let le(x, y) = x <= y } in
module Sorted(O : Order(a)) : { type T; let pair : (a, a) -> T; let items : T -> [a] } = {
  type T = [a];
  let pair(x, y) = if O.le(x, y) then [x, y] else [y, x];
  let items(t : T) = t
} in
let t : Sorted@<Int>(IntOrder).T = Sorted@<Int>(IntOrder).pair(3, 1) in
Sorted@<Int>(IntOrder).items(t)|},
        ),
        (
          {|("tea", 5)|},
          {|type Key(k) = { let key : k } in
type Sum(v) = { let add : (v, v) -> v } in
module Name = { let key = "tea" } in
module Price = { let add(x, y) = x + y } in
module Table(K : Key(k), V : Sum(v)) = {
  let row(x : v, y : v) : (k, v) = (K.key, V.add(x, y))
} in
Table@<String, Int>(Name, Price).row(2, 3)|},
        ),
      ])
    ),
    test_case("a quantified module definition can be instantiated", `Quick, () =>
      parse_and_evaluate_test(
        "[]",
        {|module m : poly a -> [a] = [] in m@<Int>|},
      )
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
        ~ignore_dynamic_errors=true,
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
            ~ignore_dynamic_errors=true,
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
    test_case(
      "A module and its members keep the same casts as a let",
      `Quick,
      () => {
        let poly = "(1 : (poly a -> a -> a))";
        have_values([
          (poly, "module M : poly a -> a -> a = (1 : ?) in M"),
          (
            poly,
            "module M : { let f : a -> a } = { let f = (1 : ?) } in M.f",
          ),
          (poly, "let f : a -> a = (1 : ?) in f"),
          ("(true : Int)", "module M = { let x : Int = (true : ?) } in M.x"),
          ("(true : Int)", "let x : Int = (true : ?) in x"),
        ]);
      },
    ),
    test_case(
      "a module literal with another label is not put into a module of the label",
      `Quick,
      () =>
      List.iter(
        [
          "module M : { let sub : { let id : a -> a } } = { let id = fun x -> x } in 1",
          "module M : { let sub : { let x : Int } } = { let x = 1 } in 1",
          "let m : (sub = (id = poly a -> a -> a)) = (id = fun x -> x) in 1",
        ],
        ~f=src =>
        check(
          bool,
          src ++ " has an error",
          false,
          Haz3lcore.ErrorPrint.all(
            fst(StandaloneProgram.statics_and_elab(parse_exp(src))),
          )
          |> List.is_empty,
        )
      )
    ),
    test_case(
      "the programs with which the rule for names was agreed on",
      `Quick,
      () => {
        let twice = "let twice : (poly a -> a -> a) -> (Int, Bool) = fun g -> (g@<Int>(1), g@<Bool>(true)) in ";
        let f = def =>
          "let f : Int -> (poly a -> a -> a) = " ++ def ++ " in f(1)@<Int>(2)";
        have_values([
          ("(1, true)", twice ++ "twice(fun x -> x)"),
          ("(1, true)", twice ++ "twice(typfun a -> fun x -> (x : a))"),
          ("2", f("fun n -> fun x -> x")),
          ("2", f("fun n -> typfun a -> fun x -> (x : a)")),
        ]);
      },
    ),
    test_case(
      "an implicit typfun does not bring the name of its poly into scope",
      `Quick,
      () => {
        let go = ty =>
          "let twice : ("
          ++ ty
          ++ ") -> (Int, Bool) = fun g -> (g@<Int>(1), g@<Bool>(true)) in let go : a -> (Int, Bool) = fun x -> twice(fun y -> let _ = (x : a) in y) in go@<String>(\"s\")";
        have_values([
          ("(1, true)", go("poly a -> a -> a")),
          ("(1, true)", go("poly b -> b -> b")),
        ]);
      },
    ),
  ],
);
