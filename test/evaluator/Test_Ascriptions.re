/* Pushing an ascription through a value (Ascriptions.transition_multiple):
   a value that already has the type comes back as the same object, not a
   copy, so what is kept by identity downstream still knows it. */
open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let typ = (src: string): Typ.t =>
  switch (
    Haz3lcore.Parser.to_segment(src, ~root=Typ)
    |> Option.map(~f=Haz3lcore.MakeTerm.for_projection)
  ) {
  | Some(Some(Typ(t))) => t
  | _ => failf("could not parse the type `%s`", src)
  };

let push = (v: Exp.t, t: Typ.t): Exp.t =>
  Ascriptions.transition_multiple(Asc(v, t) |> DHExp.fresh);

/* Show every residual ascription outside the local declarations.
   In the program's scope an alias can hide the types under test. */
let result = (src: string): string =>
  Haz3lcore.(
    Printer.of_segment(
      ExpToSegment.exp_to_segment(
        ~ctx=ExpToSegment.in_scope_everywhere,
        ~settings={
          ...ExpToSegment.Settings.of_core(~inline=true, CoreSettings.on),
          show_ascriptions: true,
        },
        parse_and_evaluate(src),
      ),
    )
  );

/* (Cyrus's review of #2661) The constructor arms remember whether a
   constructor's sum is consistent with the type it is ascribed
   (Ascriptions.consistent_by_hash). A cast through ? to a sum with a
   different constructor must still fail after the memo has said yes to a
   pair like it, and a correct cast must still pass after it has said no.
   The names NPdr亿佴Ɩ and NPdr8jॽ4Pp collided under Hashtbl.hash and both
   its seeded forms, which names were hashed by before they were
   interned. When two constructors have the same spelling (including
   the builtin L), the result also identifies their original sums. */
let cast_case = (name, ~expect, src) =>
  test_case(name, `Quick, () =>
    check(string, "result", expect, result(src))
  );
let memo_tests = [
  cast_case(
    "a failing cast fails after a passing one",
    ~expect="D(5):(Nab(Int) + D(Int))",
    {|type S = Nab(Int) + D(Int) in
let warm : S = D(0) in
let v : ? = (type S = Nxy(Int) + D(Int) in D(5)) in
let y : S = v in
y|},
  ),
  cast_case(
    "a failing cast fails, names that collided under Hashtbl.hash",
    ~expect="D(5):(NPdr亿佴Ɩ(Int) + D(Int))",
    {|type S = NPdr亿佴Ɩ(Int) + D(Int) in
let warm : S = D(0) in
let v : ? = (type S = NPdr8jॽ4Pp(Int) + D(Int) in D(5)) in
let y : S = v in
y|},
  ),
  cast_case(
    "a passing cast passes after a failing one, names that collided",
    ~expect=
      "((type t = NPdr8jॽ4Pp(Int) + D(Int) in D)(5):(NPdr亿佴Ɩ(Int) + D(Int)), (type t' = NPdr亿佴Ɩ(Int) + D(Int) in D)(1))",
    {|type S = NPdr亿佴Ɩ(Int) + D(Int) in
let f = fun (x : S) -> x in
let v : ? = (type S = NPdr8jॽ4Pp(Int) + D(Int) in D(5)) in
let bad : S = v in
let w : ? = D(1) in
(bad, f(w))|},
  ),
  cast_case(
    "a nullary constructor: a failing cast fails after a passing one",
    ~expect="(type t = L + K in L):(L + M)",
    {|type S = L + M in
let warm : S = L in
let v : ? = (type S = L + K in L) in
let y : S = v in
y|},
  ),
  cast_case(
    "a nullary constructor: a passing cast passes after a failing one",
    ~expect="((type t = L + K in L):(L + M), (type t' = L + M in L))",
    {|type S = L + M in
let f = fun (x : S) -> x in
let v : ? = (type S = L + K in L) in
let bad : S = v in
let w : ? = L in
(bad, f(w))|},
  ),
  /* Each payload ends in a copy of its own first parts. Both used to hash
     to (0, 0, 0), so the memo's yes for the first sum answered for the
     second, and the cast gave D(5). */
  cast_case(
    "a failing cast fails, tuples that repeat their own start",
    ~expect="D(5):(C(Int, Bool, (Int, Bool)) + D(Int))",
    {|type S = C((Int, Bool, (Int, Bool))) + D(Int) in
let warm : S = D(0) in
let v : ? = (type S = C((Bool, Int, (Bool, Int))) + D(Int) in D(5)) in
let y : S = v in
y|},
  ),
];

/* (Cyrus, #2982) A cast to a tuple type whose labels differ from the
   value's fails, as one of another size does. An entry without a label
   gets none from the type (2782/F108). */
let label_tests = [
  test_case(
    "lifting each element keeps its type under the new labels", `Quick, () =>
    parse_and_evaluate_test(
      "[(a=(b=1))]:[(a=(b=Bool))]",
      "let xs : ? = [1] in let ys : ? = xs : [(a=(b=?))] in ys : [(a=(b=Bool))]",
    )
  ),
  cast_case(
    "a field cannot be added by lifting an absent element",
    ~expect="[]:[(a=?)]",
    "let xs : ? = ([] : [Int]) in xs : [(a=?)]",
  ),
  cast_case(
    "an empty list carrying a label hole keeps intermediate casts",
    ~expect="[]:[(a=Int)]:[(b=Int)]:[(a=Int)]",
    "let xs : [(?=Int)] = [] in let u : ? = xs in let y : ? = (u : [(a=Int)]) in let z : ? = (y : [(b=Int)]) in (z : [(a=Int)])",
  ),
  cast_case(
    "that empty list with the label filled keeps the failed intermediate cast",
    ~expect="[]:[(b=Int)]:[(a=Int)]",
    "let xs : [(a=Int)] = [] in let u : ? = xs in let y : ? = (u : [(a=Int)]) in let z : ? = (y : [(b=Int)]) in (z : [(a=Int)])",
  ),
  cast_case(
    "a cast to a tuple type with a different label fails",
    ~expect="(a=2):(b=Int)",
    "let f = fun (x : (b=Int)) -> x in f((a=2) : ?)",
  ),
  cast_case(
    "a cast to a tuple type with the same labels passes",
    ~expect="(a=2)",
    "let f = fun (x : (a=Int)) -> x in f((a=2) : ?)",
  ),
  /* A cast that goes through must still go through once the program's
     holes are filled in, so a label not known yet against a label stays
     stuck: filling it could make the two differ. */
  cast_case(
    "a value's unknown label against a label stays stuck",
    ~expect="(?=1):(b=Int)",
    "let f = fun (x : (b=Int)) -> x in f((?=1) : ?)",
  ),
  cast_case(
    "a type's unknown label against a label stays stuck",
    ~expect="(a=1):(?=Int)",
    "let x : (?=Int) = ((a=1) : ?) in x",
  ),
  cast_case(
    "an unknown label stays stuck beside agreeing labels",
    ~expect="(?=1, c=2):(b=Int, c=Int)",
    "(?=1, c=2) : (b=Int, c=Int)",
  ),
  cast_case(
    "an unknown label against an unknown label stays stuck",
    ~expect="(?=1):(?=Int)",
    "let x : (?=Int) = ((?=1) : ?) in x",
  ),
  cast_case(
    "an unknown label against a typed position without one stays stuck",
    ~expect="(?=1, 2):(Int, Int)",
    "let f = fun (x : (Int, Int)) -> x in f((?=1, 2) : ?)",
  ),
  cast_case(
    "a labeled value to an unlabeled tuple type stays stuck",
    ~expect="(a=1, b=2):(Int, Int)",
    "let f = fun (x : (Int, Int)) -> x in f((a=1, b=2) : ?)",
  ),
  cast_case(
    "a labeled value to a tuple type of unknowns passes",
    ~expect="(a=1, b=2)",
    "let f = fun (x : (?, ?)) -> x in f((a=1, b=2) : ?)",
  ),
  cast_case(
    "an unknown label against an unknown position passes",
    ~expect="(?=1, 2)",
    "let f = fun (x : (?, Int)) -> x in f((?=1, 2) : ?)",
  ),
  cast_case(
    "an unlabeled value against an unknown label stays stuck",
    ~expect="(1, 2):(Int, ?=Int)",
    "let x : (Int, ?=Int) = ((1, 2) : ?) in x",
  ),
  cast_case(
    "an unlabeled value to a labeled tuple type stays stuck",
    ~expect="(1, 2):(a=Int, b=Int)",
    "let f = fun (x : (a=Int, b=Int)) -> x in f((1, 2) : ?)",
  ),
  cast_case(
    "a value with only some of a type's labels stays stuck",
    ~expect="(1, b=2):(a=Int, b=Int)",
    "let f = fun (x : (a=Int, b=Int)) -> x in f((1, b=2) : ?)",
  ),
  cast_case(
    "a value's label in another place than the type's stays stuck",
    ~expect="(1, a=2):(a=Int, Int)",
    "let f = fun (x : (a=Int, Int)) -> x in f((1, a=2) : ?)",
  ),
  /* An explicit _ is no missing label (2782/F76); the finished value drops _=
     and stays unlabeled, so the cast still sticks. */
  cast_case(
    "a value's explicit _ against a label stays stuck",
    ~expect="(1, b=2):(a=Int, b=Int)",
    "let f = fun (x : (a=Int, b=Int)) -> x in f((_=1, b=2) : ?)",
  ),
  cast_case(
    "a value's label against an explicit _ stays stuck",
    ~expect="(a=1, 2):(_=Int, Int)",
    "let f = fun (x : (_=Int, Int)) -> x in f((a=1, 2) : ?)",
  ),
];

/* A label is a value of its own singleton label type. */
let label_value_tests = [
  test_case(
    "a label cast to its own label type passes",
    `Quick,
    () => {
      let v = LabelLit("a") |> DHExp.fresh;
      check(
        bool,
        "the same object",
        true,
        phys_equal(push(v, Label("a") |> Typ.temp), v),
      );
    },
  ),
  test_case(
    "a label cast to another label type stays stuck",
    `Quick,
    () => {
      let v = LabelLit("a") |> DHExp.fresh;
      switch (DHExp.term_of(push(v, Label("b") |> Typ.temp))) {
      | Asc(_) => ()
      | _ => fail("the cast went through")
      };
    },
  ),
];

/* Casts in a row on a value with no elements are one cast. */
let row_tests = [
  cast_case(
    "a stuck cast, cast to ?",
    ~expect="?:Int",
    "let x = (? : Int) in x : ?",
  ),
  cast_case(
    "a stuck cast through a function on ?",
    ~expect="?:Int",
    "let f : ? -> ? = fun x -> x in f(? : Int)",
  ),
  cast_case(
    "a failed cast through a function on ?",
    ~expect={|"a":Int|},
    {|let f : ? -> ? = fun x -> x in f("a" : Int)|},
  ),
  cast_case(
    "types that say different parts",
    ~expect="?:(Int, String)",
    "(? : (Int, ?)) : (?, String)",
  ),
  cast_case(
    "a list type that says less, on a hole",
    ~expect="?:[Int]",
    "(? : [Int]) : [?]",
  ),
  cast_case(
    "a failed cast, cast on and back",
    ~expect={|"a":Int|},
    {|(((("a" : ?) : Int) : ?) : String) : ? : Int|},
  ),
  cast_case(
    "a hole keeps the casts that what fills it can fail at",
    ~expect="?:Int:String:Int",
    "let x : ? = (? : Int) in let y : ? = (x : String) in (y : Int)",
  ),
  cast_case(
    "and no more of them, however often it is cast",
    ~expect="?:Int:String:Int",
    {|let f = fun (x : ?) -> ((x : String) : ?) : Int in f(f(f(? : Int)))|},
  ),
  cast_case(
    "that hole, filled",
    ~expect="1:String:Int",
    "let x : ? = (1 : Int) in let y : ? = (x : String) in (y : Int)",
  ),
  cast_case(
    "a loop of casts",
    ~expect="?:(Int, String)",
    {|let f : (?, String) -> (Int, ?) = fun x -> x in
let g : (Int, ?) -> (?, String) = fun x -> x in
let loop = fix loop -> fun n -> fun x ->
  if n == 0 then x else loop(n - 1)(f(g(x))) in
loop(20)(? : (Int, ?))|},
  ),
  cast_case(
    "a constructor applied by a pipe, on a hole",
    ~expect="?:[Int] |> C",
    {|type S = + C([Int]) in type S2 = + C([?]) in
let x : ? = (? |> C) in ((x : S) : S2)|},
  ),
  cast_case(
    "a constructor applied by a pipe, on a list",
    ~expect={|["a":Int] |> C|},
    {|type S = + C([Int]) in let x : ? = (["a"] |> C) in (x : S)|},
  ),
  cast_case(
    "a failed cast of a cons on a hole, cast on",
    ~expect="(1:: ?:[Int]):Int:[Int]",
    "(((1 :: ?) : Int) : [Int]) : [?]",
  ),
  cast_case(
    "a failed cast of a cons on a hole, cast on and back",
    ~expect="(1:: ?:[Int]):Int",
    "(((1 :: ?) : Int) : [Int]) : Int",
  ),
  cast_case(
    "a failed cast of an append to a hole, cast on and back",
    ~expect="(?:[Int] @ [1]):Int",
    "(((? @ [1]) : Int) : [Int]) : Int",
  ),
  /* A type that is its own part two steps down, cast to the one between. */
  cast_case(
    "a recursive sum and its unrolling, on a hole",
    ~expect="?:(+ C(rec A -> (+ C(+ C(A)))))",
    "type A = + C(+ C(A)) in type B = + C(A) in let x : ? = (? : A) in let y : B = x in y",
  ),
  cast_case(
    "a recursive sum and its unrolling, on a function",
    ~expect="1",
    {|type A = + C(+ C(A)) in let f : A -> Int = fun x -> 1 in
let g : (+ C(A)) -> Int = f in g(? : A)|},
  ),
  cast_case(
    "a recursive tuple and its unrolling, on a function",
    ~expect="1",
    {|type A = (Int, (Int, A)) in let f : A -> Int = fun x -> 1 in
let g : (Int, A) -> Int = f in g(? : A)|},
  ),
  cast_case(
    "alternating singleton-lifting casts on a function are not dropped",
    ~expect="(a=(b=(a=(b=(a=1)))))",
    {|let c0 : ? -> ? = fun x -> x in
let c1 : ? = c0 : (? -> (a=?)) in
let c2 : ? = c1 : (? -> (b=?)) in
let c3 : ? = c2 : (? -> (a=?)) in
let c4 : ? = c3 : (? -> (b=?)) in
let c5 : ? = c4 : (? -> (a=?)) in
c5(1)|},
  ),
  cast_case(
    "a non-lifting cast across lifting casts on a function is not dropped",
    ~expect="(a=1):Int",
    {|let f0 : ? -> ? = fun x -> x in
let f1 : ? = f0 : (? -> Int) in
let f2 : ? = f1 : (? -> (a=?)) in
let f3 : ? = f2 : (? -> Int) in
let f4 : ? = f3 : (? -> (b=?)) in
let f5 : ? = f4 : (? -> Int) in
f5(1)|},
  ),
  cast_case(
    "two recursive types with the same binder name keep the more precise cast",
    ~expect=
      "^^fold(fun _:Int:Int -> (1, []:[rec A -> (Int, [A])]):(rec A -> (Int, [A])))",
    {|type A = (Int, [A]) in
let f = (fun _ -> (1, [] : [A])) : (Int -> A) in
type A = (?, [A]) in
let g = f : (Int -> A) in
g|},
  ),
  test_case(
    "casting a list of a recursive type to a less precise one with the same binder name preserves both list types",
    `Quick,
    () => {
      let value =
        parse_and_evaluate(
          {|type A = (Int, [A]) in
let xs : [A] = [(1, [])] in
type A = (?, [A]) in
let ys : [A] = xs in
ys|},
        );
      switch (value.term) {
      | ListLit((
          [
            {
              term: Tuple([_, Unlabeled({ term: ListLit(([], inner)), _ })]),
              _,
            },
          ],
          outer,
        )) =>
        let precise = typ("rec A -> (Int, [A])");
        List.iter([inner, outer], ~f=t =>
          check(
            bool,
            "the list still carries the original recursive type: "
            ++ Typ.pretty_print(t),
            true,
            Typ.equal_up_to_aliases(Ctx.empty, t, precise),
          )
        );
      /* Anything else is the wrong value shape and fails the test. */
      | _ => failf("unexpected value: %s", Exp.show(value))
      };
    },
  ),
  cast_case(
    "casting a list of a recursive one-field tuple type to its unrolling changes nothing",
    ~expect="[?:(rec R -> (a=R -> Int))]",
    {|type R = (a = R -> Int) in
let xs : [R] = [?] in
let ys : [(a = R -> Int)] = xs in
ys|},
  ),
  cast_case(
    "casting a list of tuples with a recursive one-field tuple entry changes nothing",
    ~expect="[(?:(rec R -> (a=R -> Int)), 1)]",
    {|type R = (a = R -> Int) in
let xs : [(R, Int)] = [(?, 1)] in
let ys : [((a = R -> Int), Int)] = xs in
ys|},
  ),
  cast_case(
    "nested recursive one-field tuple casts on a function lift once",
    ~expect=
      "((a=^^fold(fun (r:(rec R -> (a=R -> Int))):(rec R -> (a=R -> Int)):(rec R -> (a=R -> Int)) -> 1:Int)), 1)",
    {|type R = (a = R -> Int) in
let f0 : ? -> ? = fun x -> x in
let f1 : ? -> (R, Int) = f0 in
let f2 : ? -> ((a = R -> Int), Int) = f1 in
f2((fun (r : R) -> 1, 1))|},
  ),
  cast_case(
    "contravariant recursive one-field tuple casts on a higher-order function lift once",
    ~expect=
      "(a=^^fold(fun (r:(rec R -> (a=R -> Int))):(rec R -> (a=R -> Int)):(rec R -> (a=R -> Int)) -> 1:Int))",
    {|type R = (a = R -> Int) in
type S = (a = S -> ?) in
let h0 : ? -> ? = fun _ -> (fun (x : ?) -> x) in
let h1 : ? -> ((a = R -> Int) -> ?) = h0 in
let h2 : ? -> (S -> ?) = h1 in
let f : ? = h2(0) in
f(fun (r : R) -> 1)|},
  ),
  /* The let casts the hole to R. The constructor takes its unrolling,
     which is the same type, so it adds no second cast. */
  cast_case(
    "a constructor taking the unrolling keeps the argument's cast to R",
    ~expect="C(?:(rec R -> (a=R -> Int)))",
    {|type R = (a = R -> Int) in type S = + C((a = R -> Int)) in
let r : R = ? in C(r)|},
  ),
  cast_case(
    "a constructor used as a function keeps an unrolled one-field tuple cast",
    ~expect="42",
    {|type R = (a = R -> Int) in type S = + C(R) in
let c1 : R -> S = C in
let c2 : (a = R -> Int) -> S = (c1 : ?) in
let v : S = (c2 : ?)(fun (r : R) -> 42) in
case v | C(x) => x.a(x) end|},
  ),
  cast_case(
    "a constructor taking a recursive one-field tuple drops a cast to unknown",
    ~expect="C",
    {|type R = (a = R -> Int) in type S = + C(R) in
let f : ? -> S = C in f|},
  ),
  /* What the argument of a constructor goes through is what it would by itself. */
  cast_case(
    "a constructor cast from a recursive type to its unrolling",
    ~expect="42",
    {|type R = (a = R -> Int) in
type S1 = + C(R -> Int) in
type S2 = + C((a = R -> Int) -> Int) in
let c : S1 = C(fun (r : R) -> r.a(r)) in
let y : S2 = (c : ?) in
case y | C(f) => (f : ?)(fun (r : R) -> 42) end|},
  ),
  cast_case(
    "a constructor cast from a recursive type to an unrolling that says less",
    ~expect="42",
    {|type R = (a = R -> Int) in
type S1 = + C(R -> Int) in
type S2 = + C((a = ? -> Int) -> Int) in
let c : S1 = C(fun (r : R) -> r.a(r)) in
let y : S2 = (c : ?) in
case y | C(f) => (f : ?)(fun (r : R) -> 42) end|},
  ),
  cast_case(
    "a constructor cast from an unrolling to the recursive type",
    ~expect="42",
    {|type R = (a = R -> Int) in
type S1 = + C((a = R -> Int) -> Int) in
type S2 = + C(R -> Int) in
let c : S1 = C(fun (x : (a = R -> Int)) -> x.a(x)) in
let y : S2 = (c : ?) in
case y | C(f) => (f : ?)(fun (r : R) -> 42) end|},
  ),
  cast_case(
    "a constructor cast whose argument is then in another",
    ~expect="D(?:(rec R -> (a=R -> Int)))",
    {|type R = (a = R -> Int) in
type S1 = + C(R) in
type S2 = + C((a = R -> Int)) in
type T = + D((a = R -> Int)) in
let r : R = ? in
let c : S1 = C(r) in
let y : S2 = (c : ?) in
let d : T = case y | C(x) => D(x) end in
((d : ?) : T)|},
  ),
  cast_case(
    "a constructor keeps what its types said of its argument",
    ~expect=
      "D(1):(C(a=(Nil + Cons(rec R -> (a=(Nil + Cons(R)))))) + D(String))",
    {|type R = (a = + Nil + Cons(R)) in
type S1 = + C(R) + D(Int) in
type S2 = + C((a = + Nil + Cons(R))) + D(?) in
type S3 = + C((a = + Nil + Cons(R))) + D(String) in
let d : S1 = D(1) in
let y : S2 = (d : ?) in
let z : S3 = (y : ?) in
z|},
  ),
  cast_case(
    "a constructor keeps what its types said of a list in it",
    ~expect="C([]):(+ C([Int]))",
    {|type R = (a = + Nil + Cons(R)) in
type S1 = + C([R]) in
type S2 = + C([?]) in
type S3 = + C([Int]) in
let c : S1 = C([]) in
let y : S2 = (c : ?) in
let z : S3 = (y : ?) in
z|},
  ),
  cast_case(
    "a cast that lifts does not pile up on a function",
    ~expect="^^fold(fun x:[(a=Int)]:[(a=Int)] -> x:[(a=Int)])",
    {|let f : ([(a = Int)] -> [(a = Int)]) -> ([?] -> [?]) = fun x -> x in
let g : ([?] -> [?]) -> ([(a = Int)] -> [(a = Int)]) = fun x -> x in
let loop : (Int, [(a = Int)] -> [(a = Int)]) -> ([(a = Int)] -> [(a = Int)]) =
  fun (n, h) -> if n == 0 then h else loop(n - 1, g(f(h))) in
loop(5, fun x -> x)|},
  ),
  cast_case(
    "a nullary constructor keeps its own variants across an open sum cast",
    ~expect="N:(C(a=(rec R -> (a=R -> Int)) -> Int) + M)",
    {|type R = (a = R -> Int) in
type S1 = + C(R) + N in
type S2 = + C((a = R -> Int)) + ? in
type S3 = + C((a = R -> Int)) + M in
let n : S1 = N in
let y : S2 = (n : ?) in
let z : S3 = (y : ?) in
z|},
  ),
  cast_case(
    "a nullary constructor keeps a function variant for equality",
    ~expect="N == N",
    {|type R = (a = + Nil + Cons(R)) in
type S1 = + C(R) + D(Int -> Int) + N in
type S2 = + C((a = + Nil + Cons(R))) + D(?) + N in
let n : S1 = N in
let y : S2 = (n : ?) in
y == y|},
  ),
  /* Each unrolling makes a new instance: overrides unrolled them without end. */
  cast_case(
    "a constructor between recursive types, one of a growing argument",
    ~expect=
      "C(?:(rec S -> (N + C(S) + D((rec T -> abs a -> (N + C(T(T(a))) + D(T(Int))))([Int])))))",
    {|type T(a) = + N + C(T(T(a))) + D(T(Int)) in
type S = + N + C(S) + D(T([Int])) in let v : ? = C(?) in (v : T(Bool))|},
  ),
  cast_case(
    "a tuple between recursive types, one of a growing argument",
    ~expect="?:(rec T -> abs a -> (T(T(a)), [Int]))(Bool)",
    {|type T(a) = (T(T(a)), [Int]) in type S = (S, [Int]) in
let v : S = ? in let u : ? = v in (u : T(Bool))|},
  ),
  cast_case(
    "a list between recursive types, one of a growing argument",
    ~expect="[[]]",
    {|type T(a) = [T(T(a))] in type S = [S] in
let v : S = [[]] in let u : ? = v in (u : T(Bool))|},
  ),
  /* A variable is no `?`: the cast to it is not one with the cast before. */
  cast_case(
    "a cast to a type variable, at another type",
    ~expect="1:String",
    {|let f : poly a -> a = ((typfun b -> 1) : poly b -> Int) in f@<String>|},
  ),
  cast_case(
    "a cast to a type variable, at the type",
    ~expect="1",
    {|let f : poly a -> a = ((typfun b -> 1) : poly b -> Int) in f@<Int>|},
  ),
  /* A function's body is not evaluated, so its casts cannot be taken; they
     do not pile up either, whether they agree or not. */
  test_case(
    "a loop of casts on a function",
    `Quick,
    () => {
      let size = n => {
        let nodes = ref(0);
        let count = (continue, x) => {
          incr(nodes);
          continue(x);
        };
        let value =
          parse_and_evaluate(
            Printf.sprintf(
              {|let f : ([Int] -> [Int]) -> ([?] -> [?]) = fun x -> x in
let g : ? -> ([Int] -> [Int]) = fun x -> x in
let t : (poly a -> [Int]) -> (poly a -> [?]) = fun x -> x in
let u : ? -> (poly a -> [Int]) = fun x -> x in
let loop = fix loop -> fun n -> fun (x, y) ->
  if n == 0 then (x, y) else loop(n - 1)((g(f(x)), u(t(y)))) in
loop(%d)((fun x -> x, typfun a -> []))|},
              n,
            ),
          );
        ignore(
          TermBase.Exp.map_term(~f_exp=count, ~f_pat=count, value): Exp.t,
        );
        nodes^;
      };
      check(int, "as large after 20 rounds as after 3", size(3), size(20));
    },
  ),
  test_case(
    "a loop of casts with a recursive one-field tuple that is not unrolled",
    `Quick,
    () => {
      let size = n => {
        let nodes = ref(0);
        let count = (continue, x) => {
          incr(nodes);
          continue(x);
        };
        let value =
          parse_and_evaluate(
            Printf.sprintf(
              {|type R = (a = R -> Int) in
type S = + C(R) in
let f : (R -> S) -> (? -> S) = fun x -> x in
let g : (? -> S) -> (R -> S) = fun x -> x in
let p : ((R, Int) -> (R, Int)) -> ((R, ?) -> (R, ?)) = fun x -> x in
let q : ((R, ?) -> (R, ?)) -> ((R, Int) -> (R, Int)) = fun x -> x in
let loop = fix loop -> fun n -> fun (c, h) ->
  if n == 0 then (c, h) else loop(n - 1)((g(f(c)), q(p(h)))) in
loop(%d)((C, fun x -> x))|},
              n,
            ),
          );
        ignore(
          TermBase.Exp.map_term(~f_exp=count, ~f_pat=count, value): Exp.t,
        );
        nodes^;
      };
      check(int, "as large after 20 rounds as after 3", size(3), size(20));
    },
  ),
];

/* A constructor says what all the types it was cast to say together. */
let kept_type_tests = [
  test_case(
    "a constructor without an argument, cast to an unrolling that says less",
    `Quick,
    () => {
      let own_type = last => {
        let value =
          parse_and_evaluate(
            Printf.sprintf(
              {|type R = (a = R -> Int) in
type S1 = + N + C(Int, R) in
type S2 = + N + C(?, (a = R -> Int)) in
let x : S1 = N in let y : %s = (x : ?) in y|},
              last,
            ),
          );
        switch (value.term) {
        | Constructor("N", Some(Some(ty))) => ty
        /* Anything else is the wrong value and fails the test. */
        | _ => failf("unexpected value: %s", Exp.show(value))
        };
      };
      check(
        bool,
        "says all that its first type does",
        true,
        Typ.is_more_precise(Ctx.empty, own_type("S2"), own_type("S1")),
      );
    },
  ),
  test_case(
    "a constructor that a hole in the later sum stands for",
    `Quick,
    () => {
      let value =
        parse_and_evaluate(
          {|type R = (a = R) in
type S1 = + C(?) + D(?) in
type S2 = + D((Int, R)) + ? in
let x : S1 = C(7) in let y : S2 = (x : ?) in y|},
        );
      switch (value.term) {
      | Ap(_, { term: Constructor("C", Some(Some(schema))), _ }, _) =>
        let kept =
          switch (Typ.written_term(schema)) {
          | Arrow(_, kept) => kept
          | _ => fail("expected payload arrow")
          };
        check(
          bool,
          "takes on what the later type says",
          true,
          Typ.is_more_precise(Ctx.empty, kept, typ("+ D((Int, ?)) + ?")),
        );
      /* Anything else is the wrong value and fails the test. */
      | _ => failf("unexpected value: %s", Exp.show(value))
      };
    },
  ),
];

/* Generate the value and its exact type together. In particular a list
   already carries its element type and a constructor knows its own sum. */
let plain_data = {
  open QCheck.Gen;
  let atom =
    oneof_list([
      ("1", "Int"),
      ("true", "Bool"),
      ({|"hi"|}, "String"),
      ("1.5", "Float"),
    ]);
  let rec data = depth =>
    if (depth == 0) {
      atom;
    } else {
      let part = data(depth - 1);
      let wrap = f => map(((v, t)) => (f(v), f(t)), part);
      let both = f =>
        map2(((v, t), (w, u)) => (f(v, w), f(t, u)), part, part);
      oneof([
        atom,
        wrap(Printf.sprintf("[%s]")),
        wrap(Printf.sprintf("(a=%s)")),
        both(Printf.sprintf("(%s, %s)")),
        both(Printf.sprintf("(a=%s, b=%s)")),
        map(
          ((v, t)) => {
            let sum = Printf.sprintf("+ N + C(%s)", t);
            (Printf.sprintf("(type S = %s in C(%s))", sum, v), sum);
          },
          part,
        ),
        return(("(type S = + N + C(Int) in N)", "+ N + C(Int)")),
      ]);
    };
  data(2);
};

/* A cast to a plain value's own type gives back the same object. */
let same_object_when_already_typed = ((src, ty)) => {
  let v = parse_and_evaluate(src);
  Ascriptions.is_finished(v) && phys_equal(push(v, typ(ty)), v);
};

let label_hole_conflicts =
  List.cartesian_product(
    [("(a=1)", "(?=Int)"), ("(a=1, b=2)", "(?=Int, b=Int)")],
    ["[Int]", "String", "Bool", "(c=Int)", "Int -> Int"],
  );

let rec has_cast_to = (target, e: Exp.t) =>
  switch (e.term) {
  | Asc(inner, t) => Typ.fast_equal(t, target) || has_cast_to(target, inner)
  /* The outer row ends at its first operand without a cast. */
  | _ => false
  };

/* A conflicting cast between two waiting casts remains visible both
   before and after filling the label with the value's own label. */
let label_hole_cast_keeps_later_conflict = (((value, hole), mid)) => {
  let via = ty =>
    parse_and_evaluate(
      Printf.sprintf(
        "let x : ? = ((%s : ?) : %s) in (((x : %s) : ?) : %s)",
        value,
        ty,
        mid,
        ty,
      ),
    );
  let waiting = via(hole);
  let filled =
    via(String.substr_replace_all(hole, ~pattern="?", ~with_="a"));
  /* A one-field cast can lift the tuple, leaving the conflict on the
     field. Compare with the same cast in isolation, under any outer cast. */
  let conflict =
    parse_and_evaluate(Printf.sprintf("((%s : ?) : %s)", value, mid));
  let rec retains = (e: Exp.t) =>
    Exp.fast_equal(e, conflict)
    || (
      switch (e.term) {
      | Asc(inner, _) => retains(inner)
      /* No more casts to look through. */
      | _ => false
      }
    );
  has_cast_to(typ(mid), waiting)
  && !Ascriptions.is_finished(conflict)
  && retains(filled)
  || failf(
       "lost %s in %s or %s",
       mid,
       printed_with_ascriptions(waiting),
       printed_with_ascriptions(filled),
     );
};

let operator_cases = [
  ("1 == 2", "Int"),
  ("1 == 2", "String"),
  ("1 != 2", "Int"),
  ("true == false", "(Int, Int)"),
  ("1 + 2", "Bool"),
  ("1 + 2", "String"),
  ("1 < 2", "Int"),
  ("-(1)", "Bool"),
  ("!true", "Int"),
  ("true && false", "Int"),
];

/* The failed cast encloses exactly the result of the operator. */
let operator_cast_preserves_failure = ((expr, target)) => {
  let v = parse_and_evaluate(Printf.sprintf("((%s) : %s)", expr, target));
  switch (v.term) {
  | Asc(inner, t) =>
    Typ.fast_equal(t, typ(target))
    && Exp.fast_equal(inner, parse_and_evaluate(expr))
  /* Only an ascription records the failure. */
  | _ => false
  };
};

let non_functions = [
  ("", "1 :: ?"),
  ("", "? @ [1]"),
  ("", "typfun a -> 1"),
  ("", "(1 : String)"),
  ("", "(? : String)"),
  ("type S = + N + C(Int) in ", "N"),
  ("type S = + N + C(Int) in ", "C(1)"),
  ("type S(a) = + N + C(a) in ", "(N : poly a -> S(a))"),
  ("type S(a) = + N + C(a) in ", "(C : poly a -> a -> S(a))"),
  ("", "{ let x = 1 }"),
  (
    "module M : { type T; let x : T } = { type T = Int; let x = 1 } in ",
    "M.x",
  ),
  ("", "({ let x = 1; ? } : { let x : Int; ? })"),
];

/* Calling a non-function leaves the failed arrow cast on the same
   callee and leaves the argument alone. */
let non_function_arrow_cast_stays_on_callee = ((prelude, callee)) => {
  let value =
    parse_and_evaluate(prelude ++ "let f : ? = " ++ callee ++ " in f");
  /* Build the call after elaboration. A written application can already
     have a cast on its argument before the evaluator takes a step. */
  let fn = IdTagged.FreshGrammar.Exp.asc(value, typ("String -> Bool"));
  let call =
    IdTagged.FreshGrammar.Exp.ap(
      Forward,
      fn,
      IdTagged.FreshGrammar.Exp.int(99),
    );
  let result = evaluate(call);
  Exp.fast_equal(result, call)
  || failf(
       "expected %s, got %s",
       printed_with_ascriptions(call),
       printed_with_ascriptions(result),
     );
};

/* A law whose cases are few enough to try each of them. */
let every = (name, cases, ~print, holds) =>
  test_case(name, `Quick, () =>
    List.iter(cases, ~f=case => check(bool, print(case), true, holds(case)))
  );

/* A call cannot move a failed function cast off a data value. */
let data_keeps_failed_cast = (program: Programs.typed) =>
  non_function_arrow_cast_stays_on_callee(("", "(" ++ program.alone ++ ")"));

let cast_laws =
  QuickAndSlow.law(
    ~quick=20,
    ~count=400,
    "a plain value cast to its own type is the same object",
    QCheck.make(~print=((e, t)) => e ++ " : " ++ t, plain_data),
    same_object_when_already_typed,
  )
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=150,
      "data_keeps_failed_cast",
      QCheck.make(
        ~print=(p: Programs.typed) => p.alone,
        Programs.gen_typed({
          ...Programs.running,
          size: 2,
        }),
      ),
      data_keeps_failed_cast,
    )
  @ [
    every(
      "a cast waiting on a label hole keeps a later conflict",
      label_hole_conflicts,
      ~print=(((v, t), m)) => v ++ " : " ++ t ++ " via " ++ m,
      label_hole_cast_keeps_later_conflict,
    ),
    every(
      "an inconsistent cast stays on the operator result",
      operator_cases,
      ~print=((e, t)) => e ++ " : " ++ t,
      operator_cast_preserves_failure,
    ),
    every(
      "calling a non-function keeps the failed cast on the callee",
      non_functions,
      ~print=((p, c)) => p ++ c,
      non_function_arrow_cast_stays_on_callee,
    ),
  ];

/* A cast site identifies both the probe and the operand it checks. */
let same_site = (tree, cast, operand) =>
  switch (Exp.find_by_id(Exp.rep_id(cast), tree)) {
  | Some({ term: Asc(other, _), _ }) =>
    Id.equal(Exp.rep_id(operand), Exp.rep_id(other))
  | _ => false
  };

/* Pushing a check onto already cast parts preserves every inner probe site. */
let keeps_cast_sites = (before, after) =>
  switch (
    Exp.find_subterm(before, ~f=e =>
      switch (e.term) {
      | Asc(body, _) => !same_site(after, e, body)
      | _ => false
      }
    )
  ) {
  | None => true
  | Some(e) =>
    QCheck.Test.fail_reportf(
      "[keeps_cast_sites] lost or moved %s in %s",
      QCheck_Util.show_core_exp(e),
      QCheck_Util.show_core_exp(after),
    )
  };

/* These terms are already in the evaluator. The two casts say different
   things about the same pair. Check the whole step, including the branches
   that never run, without asking the cast rules what the pair should be. */
let check_push = (outer, before, expected) => {
  let input = Exp.fresh(Asc(before, outer));
  let show = QCheck_Util.show_core_exp;
  switch (Ascriptions.transition(input)) {
  | Some(actual) when Equality.syntactic.exp(expected, actual) =>
    keeps_cast_sites(before, actual)
  /* A missing step also fails the comparison. */
  | actual =>
    QCheck.Test.fail_reportf(
      "pushed checks in %s\nexpected %s\ngot %s",
      show(input),
      show(expected),
      Option.value_map(actual, ~default="no step", ~f=show),
    )
  };
};

/* A pending guard leaves the cast outside both arms. */
let waits_for_guard = (last, before) => {
  open IdTagged.FreshGrammar;
  let input = Exp.asc(Exp.if_(Exp.empty_hole(), before(), before()), last);
  Option.is_none(Ascriptions.transition(input))
  || QCheck.Test.fail_reportf(
       "cast entered a waiting if: %s",
       QCheck_Util.show_core_exp(input),
     );
};

/* Check each form that can receive a cast or wait for a guard. */
let cast_results = (last, before, after) => {
  open IdTagged.FreshGrammar;
  let hole = () => Exp.empty_hole();
  let check = form => check_push(last, form(before), form(after));
  waits_for_guard(last, before)
  && check(p =>
       Exp.match(hole(), [(Pat.int(1), p()), (Pat.wild(), p())])
     )
  && check(p => Exp.let_(Pat.int(1), hole(), p()))
  && check(p => Exp.seq(hole(), p()))
  && check(p => Exp.parens(p()))
  && check(p => Test_DHExp.fold(p()));
};

/* A cons tail and both operands of append are checked as lists. */
let checks_list_parts = (element, before, after) => {
  open IdTagged.FreshGrammar;
  let outer = Typ.list(element);
  let tail = () => Exp.asc(Exp.empty_hole(), outer);
  let cons = p => Exp.cons(~ty=element, p(), tail());
  let append = () => Exp.list_concat(~ty=element, tail(), tail());
  check_push(outer, cons(before), cons(after))
  && check_push(outer, append(), append());
};

/* Refining +C(?) to +C(t) pushes t onto the existing payload. */
let checks_payload = (t, before, after) => {
  open IdTagged.FreshGrammar;
  let sum = ty => Typ.sum([Test_DHExp.variant("C", Some(ty))]);
  let value = (ty, payload) => {
    let con = Exp.constructor("C", Some(Some(Typ.arrow(ty, sum(ty)))));
    Exp.ap(Forward, con, payload());
  };
  check_push(sum(t), value(Typ.empty_hole(), before), value(t, after));
};

/* A pair checked at (A, ?) and then (?, B) keeps one check at (A, B). */
let keeps_both_fields = ((a, b)) => {
  let member = p => Exp.fresh(Module([Mod.fresh(ModVal("x", p()))]));
  open IdTagged.FreshGrammar;
  let first = Typ.prod([a, Typ.empty_hole()]);
  let last = Typ.prod([Typ.empty_hole(), b]);
  let both = Typ.prod([a, b]);
  let before = () => Exp.asc(Exp.empty_hole(), first);
  let after = () => Exp.asc(Exp.empty_hole(), both);
  let pair = p => Exp.tuple([p(), p()]);
  let list = (ty, p) => Exp.list_lit(~ty, [p(), p()]);
  let items = ClosedSig.of_items([Language.Sig.val_item("x", last)]);
  let signature = Language.Typ.temp(Sig(Closed(items)));
  cast_results(last, before, after)
  && check_push(Typ.prod([last, last]), pair(before), pair(after))
  && check_push(Typ.list(last), list(first, before), list(both, after))
  && checks_list_parts(last, before, after)
  && checks_payload(last, before, after)
  && check_push(signature, member(before), member(after));
};

/* A cast to a pair replaces a cast to `?`, which checked nothing. */
let replaces_unknown = ((a, b)) => {
  open IdTagged.FreshGrammar;
  let pair = Typ.prod([a, b]);
  let before = () => Exp.asc(Exp.empty_hole(), Typ.unknown(Internal));
  let after = () => Exp.asc(Exp.empty_hole(), pair);
  cast_results(pair, before, after);
};

let qcheck_keeps_both_fields = {
  /* Remove the parentheses added by the printer around a nested pair. */
  let field =
    QCheck.make(~print=QCheck_Util.show_core_typ, rs =>
      Test_Evaluator_ListTypes.(random_ty(rs) |> print_ty)
      |> typ
      |> Typ.strip_wrappers
    );
  QuickAndSlow.law(
    ~quick=10,
    ~count=300,
    "A pushed cast keeps the checks on both fields",
    QCheck.pair(field, field),
    fields =>
    keeps_both_fields(fields) && replaces_unknown(fields)
  );
};

/* Conflicting checks stay separate. A weaker list check retains the first. */
let keeps_separate_checks = () => {
  open IdTagged.FreshGrammar;
  let separate = (first, last) => {
    let before = () => Exp.asc(Exp.empty_hole(), first);
    let after = () => Exp.asc(before(), last);
    check(
      bool,
      "both checks remain",
      true,
      cast_results(last, before, after),
    );
  };
  separate(Typ.int(), Typ.bool());
  separate(Typ.list(Typ.int()), Typ.list(Typ.bool()));
  let precise = () => Exp.asc(Exp.empty_hole(), Typ.list(Typ.int()));
  check(
    bool,
    "the precise list check remains",
    true,
    cast_results(Typ.list(Typ.unknown(Internal)), precise, precise),
  );
};

/* `m : { let x : Int; ? }` pushed under `?` keeps both casts: by a step of its
   own the second makes the module forget x. */
let keeps_guard = () => {
  open IdTagged.FreshGrammar;
  let guarded = () =>
    parse_and_evaluate("{ let x = 1; ? } : { let x : Int; ? }");
  let unknown = Typ.unknown(Internal);
  check(
    bool,
    "both checks remain",
    true,
    check_push(
      Typ.prod([unknown]),
      Exp.tuple([guarded()]),
      Exp.tuple([Exp.asc(guarded(), unknown)]),
    ),
  );
};

/* A push takes no cast away on which a probe can be: each of `x : Int : ?` runs
   once, also where the cast from outside says what the inner one does. */
let keeps_samples = () => {
  let probes: Test_Evaluator_Prelude.probes = {
    all: true,
    own: [],
  };
  let program = AtOnce.exp("(let x = 1 in x : Int : ?) : Int");
  let (info_map, elab) = statics_with_probes(probes, program);
  let eval_info = eval_info_with_probes(probes, program, info_map);
  let (_, state) =
    Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, elab);
  let by_id = EvaluatorState.get_probes(state);
  let samples = ref([]);
  let f_exp = (continue, e: Exp.t) => {
    let here =
      Id.Map.find(by_id, Exp.rep_id(e))
      |> Option.value_map(~default=0, ~f=List.length);
    samples := [(QCheck_Util.show_core_exp(e), here), ...samples^];
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, program): Exp.t);
  check(
    list(pair(string, int)),
    "samples",
    List.map(samples^, ~f=((e, _)) => (e, 1)),
    samples^,
  );
};

/* A join at the root keeps the inner cast's site. A module guard can
   give the same operand a fresh cast instead. Existing adjacencies may
   survive in an untouched branch or beneath a push that joins one level. */
let has_joinable_pair = (~present=(_, _) => false, exp) =>
  Option.is_some(
    Exp.find_subterm(exp, ~f=pair =>
      switch (pair.term) {
      | Asc({ term: Asc(body, _), _ } as inner, _) =>
        !present(pair, inner)
        && (
          switch (Ascriptions.transition(pair)) {
          | Some({ term: Asc(operand, _), _ } as joined) =>
            phys_equal(operand, body)
            && Id.equal(Exp.rep_id(joined), Exp.rep_id(inner))
          | Some(_)
          | None => false
          }
        )
      | _ => false
      }
    ),
  );

let has_pair =
  Programs.has(
    fun
    | Asc({ term: Asc(_), _ }, _) => true
    /* Only adjacent ascriptions count. */
    | _ => false,
  );

/* Whether a part of [exp], not one further in, is a cast. */
let has_cast_part = (exp: Exp.t): bool => {
  let found = ref(false);
  let f_exp = (continue, e: Exp.t) =>
    if (phys_equal(e, exp)) {
      continue(e);
    } else {
      switch (e.term) {
      | Asc(_) => found := true
      /* Only a cast can be joined. */
      | _ => ()
      };
      e;
    };
  ignore(Exp.map_term(~f_exp, exp): Exp.t);
  found^;
};

/* One push creates no adjacent casts that could join. */
let joins_in_one_step = (before, stepped) =>
  !has_joinable_pair(~present=same_site(before), stepped)
  || QCheck.Test.fail_reportf(
       "one step left a joinable pair in %s",
       QCheck_Util.show_core_exp(stepped),
     );

/* Evaluator.finish refreshes every id. Only an entire pair already in
   the input, including its operand, can remain in the result. */
let joins_in_result = (before, result) => {
  let present = (pair, _) =>
    Option.is_some(
      Exp.find_subterm(before, ~f=Equality.syntactic.exp(pair)),
    );
  !has_joinable_pair(~present, result)
  || QCheck.Test.fail_reportf(
       "evaluation left a joinable pair in %s",
       QCheck_Util.show_core_exp(result),
     );
};

let skip = reason => {
  QuickAndSlow.reach(reason);
  true;
};

let check_step = (~chain, ~stuck, ~steps, ~onto_cast, elab: Exp.t) =>
  QuickAndSlow.(
    switch (Ascriptions.transition(elab)) {
    | None => skip(stuck)
    | Some(stepped) =>
      reach(steps);
      switch (elab.term) {
      | Asc(inner, _) =>
        if (has_pair(inner)) {
          reach(chain);
        };
        if (has_cast_part(inner)) {
          reach(onto_cast);
        };
      | _ => QCheck.Test.fail_report("ascription step without a cast")
      };
      joins_in_one_step(elab, stepped);
    }
  );

let check_result = (~existing, ~limit, ~results, elab) => {
  if (has_joinable_pair(elab)) {
    QuickAndSlow.reach(existing);
  };
  switch (
    Evaluator.evaluate_and_limit(
      ~step_limit=2000,
      ~env=Builtins.env_init,
      elab,
    )
  ) {
  /* Arbitrary syntax can diverge. There is no result to inspect. */
  | StepLimitExceeded => skip(limit)
  | LimitedCompleted((result, _)) =>
    QuickAndSlow.reach(results);
    joins_in_result(elab, result);
  };
};

let qcheck_pushed_casts_compose = {
  open QuickAndSlow;
  let chain = aim("steps over parts containing a cast chain");
  let stuck = aim("no ascription step");
  let steps = aim(~minimum=50, "steps checked");
  let onto_cast = aim(~minimum=20, "steps where a part was a cast");
  let existing = aim("input already contains a joinable pair");
  let limit = aim(~maximum=10, "step limit reached");
  let results = aim(~minimum=100, "results checked");
  law(
    ~quick=16,
    ~parts=3,
    ~count=500,
    ~aims=[steps, onto_cast, chain, stuck, results, existing, limit],
    "Pushing a cast leaves no new joinable pair",
    QCheck.pair(
      QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
      QCheck_Util.arb_typ_full(~fuel=2, ~size=4, ()),
    ),
    ((exp, ty)) => {
      let elab = elaborate(Exp.fresh(Asc(exp, ty)));
      check_step(~chain, ~stuck, ~steps, ~onto_cast, elab)
      && check_result(~existing, ~limit, ~results, elab);
    },
  );
};

let tests = (
  "Ascriptions",
  memo_tests
  @ label_tests
  @ label_value_tests
  @ row_tests
  @ kept_type_tests
  @ qcheck_keeps_both_fields
  @ qcheck_pushed_casts_compose
  @ cast_laws
  @ [
    cast_case(
      "calling a number leaves the failed arrow cast on the number",
      ~expect="(1:String -> Bool)(99:String)",
      {|let f : ? = 1 in (f : String -> Bool)(99)|},
    ),
    cast_case(
      "repeated casts to a non-contractive recursive type do not pile up",
      ~expect="1",
      {|type R = R in let f = fun (x : ?) -> (x : R) in f(f(f(f(1 : R))))|},
    ),
    cast_case(
      "a non-contractive type acts as a hole on either side of Int",
      ~expect="1",
      {|type R = R in (((1 : R) : ? : Int) : ? : R)|},
    ),
    test_case(
      "a partial application casts the argument that fills its slot",
      `Quick,
      () => {
        /* Neither the body nor elaboration of the call can insert this cast. */
        let fn =
          parse_and_evaluate(
            {|let f : ? = (fun (_, y) -> y)(1, _) in (f : String -> ?)|},
          );
        let call =
          IdTagged.FreshGrammar.Exp.ap(
            Forward,
            fn,
            IdTagged.FreshGrammar.Exp.int(99),
          );
        check(
          string,
          "slot",
          "99:String",
          printed_with_ascriptions(evaluate(call)),
        );
      },
    ),
    cast_case(
      "a type function with an unnamed binder avoids capturing a later binder",
      ~expect={|"hi"|},
      {|let h0 : ? = typfun ?, ? -> fun x -> x in
let h1 : ? = (h0 : poly ?, a -> a -> a) in
let f : poly a, b -> b -> b = h1 in
f@<Int, String>("hi")|},
    ),
    cast_case(
      "joining aliases that name themselves in an unused argument",
      ~expect="1",
      {|type F(a) = Int in type A = F(A) in type B = F(B) in if true then (1 : A) else (1 : B)|},
    ),
    test_case(
      "A push keeps checks that need to run separately",
      `Quick,
      keeps_separate_checks,
    ),
    test_case(
      "A push keeps the cast on a guarded module",
      `Quick,
      keeps_guard,
    ),
    test_case(
      "A push keeps the sample of each cast it goes over",
      `Quick,
      keeps_samples,
    ),
    test_case(
      "a value that already has the type is given back, not copied",
      `Quick,
      () => {
        let v = parse_and_evaluate({|[(a = 1, b = "x"), (a = 2, b = "y")]|});
        let t = typ("[(a = Int, b = String)]");
        check(bool, "the same object", true, phys_equal(push(v, t), v));
      },
    ),
    test_case(
      "a closure whose function is cast to the type already is given back too",
      `Quick,
      () => {
        let closure =
          Closure(Environment.empty, parse_exp("fun x -> x + 1"))
          |> DHExp.fresh;
        let t = typ("Int -> Int");
        let once = push(closure, t);
        check(bool, "a new value", false, phys_equal(once, closure));
        check(
          bool,
          "the same object",
          true,
          phys_equal(push(once, t), once),
        );
      },
    ),
    test_case(
      "what is stuck is not finished",
      `Quick,
      () => {
        let finished = src =>
          Ascriptions.is_finished(parse_and_evaluate(src));
        let both = "type T = + None_ + One(Int) in let f : ? = ";
        let apply = "let f : ? = fun (x : Int, y : Int) -> x in ";
        List.iter(
          ~f=
            ((src, expected)) => check(bool, src, expected, finished(src)),
          [
            (both ++ "One in f(1)", true),
            (both ++ "None_ in f", true),
            /* None_ takes no argument */
            (both ++ "None_ in f(1)", false),
            (both ++ "None_ in [(f(1), 2)]", false),
            (apply ++ "f(1, _)", true),
            /* the label is still to be filled in */
            (apply ++ "f(?=1, _)", false),
          ],
        );
      },
    ),
    test_case(
      "what is stuck is not put into a tuple of one label",
      `Quick,
      () => {
        let lifted = ctr =>
          switch (
            DHExp.term_of(
              parse_and_evaluate(
                "type T = + None_ + One(Int) in let f : ? = "
                ++ ctr
                ++ " in (f(1) : (a=?))",
              ),
            )
          ) {
          | Tuple([_]) => true
          /* A tuple of one entry is what is asked for. */
          | _ => false
          };
        check(bool, "a value", true, lifted("One"));
        check(bool, "None_ takes no argument", false, lifted("None_"));
      },
    ),
    test_case(
      "a value with a function in it is still wrapped",
      `Quick,
      () => {
        let v = parse_and_evaluate("[fun x -> x + 1]");
        let t = typ("[Int -> Int]");
        check(bool, "a new value", false, phys_equal(push(v, t), v));
      },
    ),
  ],
);
