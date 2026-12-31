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
    ~expect="?:[Int]:[?]",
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
    "two recursive types with the same binder name keep an overriding outer cast",
    ~expect=
      "^^fold(fun _:Int:Int -> (1, []:[rec A -> (Int, [A])]):(rec A -> (Int, [A])):(rec A -> (?, [A])))",
    {|type A = (Int, [A]) in
let f = (fun _ -> (1, [] : [A])) : (Int -> A) in
type A = (?, [A]) in
let g = f : (Int -> A) in
g|},
  ),
  test_case(
    "casting a list of a recursive type to a less precise one with the same binder name updates inner list types",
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
        check(
          bool,
          "inner list carries the outer recursive type",
          true,
          Typ.fast_equal(inner, outer),
        )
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
    ~expect=
      "?:(rec S -> (S, [Int])):(rec T -> abs a -> (T(T(a)), [Int]))(Bool)",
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
      | Ap(
          _,
          {
            term:
              Constructor("C", Some(Some({ term: Arrow(_, kept), _ }))),
            _,
          },
          _,
        ) =>
        check(
          bool,
          "takes on what the later type says",
          true,
          Typ.is_more_precise(Ctx.empty, kept, typ("+ D((Int, ?)) + ?")),
        )
      /* Anything else is the wrong value and fails the test. */
      | _ => failf("unexpected value: %s", Exp.show(value))
      };
    },
  ),
];

/* ---- Properties ---- */

/* A plain data value that already has type [t] is returned as the very same
   object (phys_equal), not copied: tuples, lists, constructors, atoms and
   labels. */
let same_object_when_already_typed = {
  let gen_plain_value_and_type = {
    open QCheck.Gen;
    let rec go = depth =>
      if (depth <= 0) {
        oneof_list([
          ("1", "Int"),
          ("true", "Bool"),
          ("\"hi\"", "String"),
          ("1.5", "Float"),
        ]);
      } else {
        oneof([
          go(0),
          map(
            ((v, t)) =>
              (Printf.sprintf("[%s]", v), Printf.sprintf("[%s]", t)),
            go(depth - 1),
          ),
          map2(
            ((v1, t1), (v2, t2)) =>
              (
                Printf.sprintf("(%s, %s)", v1, v2),
                Printf.sprintf("(%s, %s)", t1, t2),
              ),
            go(depth - 1),
            go(depth - 1),
          ),
          map2(
            ((v1, t1), (v2, t2)) =>
              (
                Printf.sprintf("(a=%s, b=%s)", v1, v2),
                Printf.sprintf("(a=%s, b=%s)", t1, t2),
              ),
            go(depth - 1),
            go(depth - 1),
          ),
          map(
            ((v, t)) =>
              (Printf.sprintf("(a=%s)", v), Printf.sprintf("(a=%s)", t)),
            go(depth - 1),
          ),
          map(
            ((v, t)) =>
              (
                Printf.sprintf("(type S = + N + C(%s) in C(%s))", t, v),
                Printf.sprintf("+ N + C(%s)", t),
              ),
            go(depth - 1),
          ),
          return(("(type S = + N + C(Int) in N)", "+ N + C(Int)")),
        ]);
      };
    go(2);
  };
  let holds = ((v_src, t_src)) => {
    let v = parse_and_evaluate(v_src);
    let t = typ(t_src);
    phys_equal(push(v, t), v)
    || QCheck.Test.fail_reportf("copied `%s` when cast to `%s`", v_src, t_src);
  };
  QuickAndSlow.law(
    ~quick=30,
    ~count=400,
    "a plain value that already has its type is returned as the same object",
    QCheck.make(
      ~print=((v, t)) => v ++ " : " ++ t,
      gen_plain_value_and_type,
    ),
    holds,
  );
};

/* A cast stuck on a label hole is waiting, not failed: sandwiching an
   incompatible cast [mid] between two `(?=Int)` casts keeps [mid], so filling
   the label hole with the tuple's actual label still fails at [mid]. */
let label_hole_cast_keeps_later_conflict = {
  let gen_conflict =
    QCheck.Gen.(
      pair(
        oneof_list(["(a=1)", "(a=1, b=2)"]),
        oneof_list(["[Int]", "String", "Bool", "(c=Int)", "Int -> Int"]),
      )
    );
  let holds = ((v_src, mid)) => {
    let hole_ty =
      String.is_substring(v_src, ~substring="b=2")
        ? "(?=Int, b=Int)" : "(?=Int)";
    let filled_ty =
      String.substr_replace_all(hole_ty, ~pattern="?", ~with_="a");
    let prog = ty =>
      Printf.sprintf(
        "let x : ? = ((%s : ?) : %s) in (((x : %s) : ?) : %s)",
        v_src,
        ty,
        mid,
        ty,
      );
    let unfilled = parse_and_evaluate(prog(hole_ty));
    let filled = parse_and_evaluate(prog(filled_ty));
    let mid_ty = typ(mid);
    let rec has_cast_to = (e: Exp.t) =>
      switch (e.term) {
      | Asc(inner, t) => Typ.fast_equal(t, mid_ty) || has_cast_to(inner)
      /* Only an ascription carries a cast type. */
      | _ => false
      };
    let is_stuck_cast = (e: Exp.t) =>
      switch (e.term) {
      | Asc(_) => true
      /* Only a stuck ascription leaves an outer Asc. */
      | _ => false
      };
    has_cast_to(unfilled)
    && is_stuck_cast(filled)
    || QCheck.Test.fail_reportf(
         "lost %s cast: unfilled=%s, filled=%s",
         mid,
         Exp.show(unfilled),
         Exp.show(filled),
       );
  };
  QuickAndSlow.law(
    ~quick=10,
    ~count=100,
    "a cast waiting on a label hole never drops a later conflicting cast",
    QCheck.make(~print=((v, m)) => v ++ " via " ++ m, gen_conflict),
    holds,
  );
};

/* An operator expression cast to a type inconsistent with its result type
   keeps the failed cast rather than dropping it before evaluation. */
let operator_cast_preserves_failure = {
  let gen_case =
    QCheck.Gen.(
      oneof_list([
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
      ])
    );
  let holds = ((expr, target)) => {
    let v = parse_and_evaluate(Printf.sprintf("((%s) : %s)", expr, target));
    switch (v.term) {
    | Asc(_, t) when Typ.fast_equal(t, typ(target)) => true
    /* Any other form dropped the expected failed cast. */
    | _ =>
      QCheck.Test.fail_reportf(
        "((%s) : %s) dropped its cast and gave %s",
        expr,
        target,
        Exp.show(v),
      )
    };
  };
  QuickAndSlow.law(
    ~quick=10,
    ~count=100,
    "an operator expression cast to an inconsistent type keeps the failed cast",
    QCheck.make(~print=((e, t)) => e ++ " : " ++ t, gen_case),
    holds,
  );
};

/* Calling a non-function value cast to an arrow type keeps the failed arrow
   cast on the callee instead of stripping it onto the argument and result. */
let non_function_arrow_cast_stays_on_callee = {
  let gen_callee =
    QCheck.Gen.(
      oneof_list([
        ("", "1"),
        ("", "true"),
        ("", {|"hi"|}),
        ("", "(1, 2)"),
        ("", "[1, 2]"),
        ("", "1 :: ?"),
        ("", "typfun a -> 1"),
        ("", "(1 : String)"),
        ("", "(? : String)"),
        ("type S = + N + C(Int) in ", "N"),
        ("type S = + N + C(Int) in ", "C(1)"),
        ("type S(a) = + N + C(a) in ", "(N : poly a -> S(a))"),
        ("type S(a) = + N + C(a) in ", "(C : poly a -> a -> S(a))"),
      ])
    );
  let holds = ((prelude, callee)) => {
    let src =
      Printf.sprintf(
        "%slet f : ? = %s in (f : String -> Bool)(99)",
        prelude,
        callee,
      );
    let v = parse_and_evaluate(src);
    switch (v.term) {
    | Ap(_, { term: Asc(_, { term: Arrow(_, _), _ }), _ } as fn, _)
        when Option.is_none(Ascriptions.cast_function(fn)) =>
      true
    /* Stripping the cast leaves an outer Asc(_, Bool) or bare Ap. */
    | _ =>
      QCheck.Test.fail_reportf(
        "%s\nexpected Ap(Asc(_, Arrow), _), got: %s",
        src,
        Exp.show(v),
      )
    };
  };
  QuickAndSlow.law(
    ~quick=15,
    ~count=100,
    "calling a non-function under an arrow cast keeps the failed cast on the callee",
    QCheck.make(~print=((p, c)) => p ++ c, gen_callee),
    holds,
  );
};

/* Pushing a cast into a stuck If, Match, Let, or Seq branch does not leave
   two identical casts in a row on the branch body. */
let stuck_branch_cast_does_not_duplicate = {
  let gen_branch =
    QCheck.Gen.(
      oneof_list([
        ("if ? then 1 + 2 else 3", "String"),
        ("if ? then true else false", "Int"),
        ("let (a, b) = ? in 3", "String"),
        ("let (a, b) = ? in \"hi\"", "Int"),
        ("case ? | 1 => 3 | _ => 4 end", "String"),
        ("case ? | true => 1 | _ => 2 end", "Bool"),
        ("? ; 3", "String"),
      ])
    );
  let has_adjacent_duplicate = (root: Exp.t): bool => {
    let dup = ref(false);
    let f_exp = (continue, e: Exp.t) => {
      switch (e.term) {
      | Asc({ term: Asc(_, t1), _ }, t2) when Typ.fast_equal(t1, t2) =>
        dup := true
      /* Only adjacent identical casts violate deduplication. */
      | _ => ()
      };
      continue(e);
    };
    ignore(TermBase.Exp.map_term(~f_exp, root));
    dup^;
  };
  let holds = ((expr, target)) => {
    let src = Printf.sprintf("((%s) : %s)", expr, target);
    let v = parse_and_evaluate(src);
    !has_adjacent_duplicate(v)
    || QCheck.Test.fail_reportf(
         "%s left duplicate adjacent casts: %s",
         src,
         Exp.show(v),
       );
  };
  QuickAndSlow.law(
    ~quick=10,
    ~count=100,
    "pushing a cast into a stuck branch does not duplicate it",
    QCheck.make(~print=((e, t)) => "(" ++ e ++ ") : " ++ t, gen_branch),
    holds,
  );
};

let tests = (
  "Ascriptions",
  memo_tests
  @ label_tests
  @ label_value_tests
  @ row_tests
  @ kept_type_tests
  @ same_object_when_already_typed
  @ label_hole_cast_keeps_later_conflict
  @ operator_cast_preserves_failure
  @ non_function_arrow_cast_stays_on_callee
  @ stuck_branch_cast_does_not_duplicate
  @ [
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
    cast_case(
      "a partial application under an arrow cast casts its argument",
      ~expect={|1 + "hi":Int|},
      {|let f : ? = (fun (x : Int, y : Int) -> x + y)(1, _) in (f : String -> Int)("hi")|},
    ),
    cast_case(
      "a type function with an unnamed binder avoids capturing a later binder",
      ~expect={|"hi"|},
      {|let h0 : ? = typfun ?, ? -> fun x -> x in
let h1 : ? = (h0 : poly ?, a -> a -> a) in
let f : poly a, b -> b -> b = h1 in
f@<Int, String>("hi")|},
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
