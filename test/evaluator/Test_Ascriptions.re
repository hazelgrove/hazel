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

/* A program's result, printed with its ascriptions, as the CLI does. */
let result = (src: string): string =>
  Haz3lcore.(
    Printer.of_segment(
      ExpToSegment.exp_to_segment(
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
   interned. */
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
    ~expect="(D(5):(NPdr亿佴Ɩ(Int) + D(Int)), D(1))",
    {|type S = NPdr亿佴Ɩ(Int) + D(Int) in
let f = fun (x : S) -> x in
let v : ? = (type S = NPdr8jॽ4Pp(Int) + D(Int) in D(5)) in
let bad : S = v in
let w : ? = D(1) in
(bad, f(w))|},
  ),
  cast_case(
    "a nullary constructor: a failing cast fails after a passing one",
    ~expect="L:(L + M)",
    {|type S = L + M in
let warm : S = L in
let v : ? = (type S = L + K in L) in
let y : S = v in
y|},
  ),
  cast_case(
    "a nullary constructor: a passing cast passes after a failing one",
    ~expect="(L:(L + M), L)",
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

/* A function that is cast is of the type it is cast to: its parameter and its
   result are each cast once to each type, and where a signature hides a type
   (here Float), the function shows it by its name. `( )` is an unknown type. */
let raw = "module Raw = { type T = Float; let f = fun (x : T) -> x; let g = fun (x : T, n : Int) -> n; let h = Some(fun (x : T) -> x) } in ";
let function_tests = [
  cast_case(
    "a cast that says nothing new is dropped",
    ~expect="^^fold(fun x:(Int) -> (x + 1):Int)",
    "let f : Int -> Int = fun x -> x + 1 in let g : Int -> Int = f in let h : Int -> Int = g in h",
  ),
  cast_case(
    "a cast that says something new is kept",
    ~expect="^^fold(fun (x:(Int):(?):(Bool)) -> x:?)",
    "let f = fun (x : Int) -> x in let g : ? -> ? = f in let h : Bool -> ? = g in h",
  ),
  cast_case(
    "a function that takes a hidden type",
    ~expect="^^fold(fun (x:(T):( )) -> x:T: )",
    raw ++ "module A : { type T; let f : T -> T } = Raw in A.f",
  ),
  cast_case(
    "a function that takes a hidden type in a tuple",
    ~expect="^^fold(fun (x:((T)):(( )), n:((Int))):(( , Int)) -> n:Int)",
    raw ++ "module A : { type T; let g : (T, Int) -> Int } = Raw in A.g",
  ),
  cast_case(
    "a function that takes a hidden type, in an option",
    ~expect="Some(^^fold(fun (x:(T):( )) -> x:T: ))",
    raw ++ "module A : { type T; let h : Option(T -> T) } = Raw in A.h",
  ),
];

let tests = (
  "Ascriptions",
  memo_tests
  @ function_tests
  @ [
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
