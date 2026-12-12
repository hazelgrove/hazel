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

/* A program that first gives a `?`-typed value to a function at one type,
   so has_type holds it there, then to one at another type, where the push
   must still fail. The expected result shows the failed casts. */
let known_type_case = (name: string, expected: string, program: string) =>
  test_case(
    name,
    `Quick,
    () => {
      Ascriptions.forget_known_types();
      parse_and_evaluate_test(expected, program);
    },
  );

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
];

let tests = (
  "Ascriptions",
  memo_tests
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
        check(bool, "and again", false, phys_equal(push(v, t), v));
        check(
          bool,
          "never remembered",
          false,
          Ascriptions.known_to_have(v, t),
        );
      },
    ),
    /* A typed recursive function over a list is given the list's tail at
       each call, as a new ListLit around the same cells (Unboxing). After
       one push through the list, every tail is known to have the type, so
       the next push is a lookup, not a walk. */
    test_case(
      "after one push, a list's tails are known to have its type",
      `Quick,
      () => {
        let v = parse_and_evaluate("[1, 2, 3]");
        let t = typ("[Int]");
        check(bool, "the same object", true, phys_equal(push(v, t), v));
        let tail =
          switch (DHExp.term_of(v)) {
          | ListLit([_, ...tl]) => ListLit(tl) |> DHExp.fresh
          | _ => failf("not a list value")
          };
        check(
          bool,
          "the tail is known",
          true,
          Ascriptions.known_to_have(tail, t),
        );
        check(
          bool,
          "and given back",
          true,
          phys_equal(push(tail, t), tail),
        );
        check(
          bool,
          "not for another type",
          false,
          Ascriptions.known_to_have(tail, typ("[String]")),
        );
      },
    ),
    test_case(
      "a value without the type is not remembered as having it",
      `Quick,
      () => {
        let v = parse_and_evaluate("[1, 2]");
        let t = typ("[String]");
        check(bool, "not given back", false, phys_equal(push(v, t), v));
        check(
          bool,
          "not remembered",
          false,
          Ascriptions.known_to_have(v, t),
        );
        check(
          bool,
          "still not given back",
          false,
          phys_equal(push(v, t), v),
        );
      },
    ),
    test_case(
      "a list whose tail fails remembers none of its tails",
      `Quick,
      () => {
        let v = parse_and_evaluate({|[1, 2, "a"]|});
        let t = typ("[Int]");
        check(bool, "not given back", false, phys_equal(push(v, t), v));
        switch (DHExp.term_of(v)) {
        | ListLit([_, ...tl] as cells) =>
          List.iteri(
            [cells, tl, List.tl_exn(tl)],
            ~f=(i, cells) => {
              let tail = ListLit(cells) |> DHExp.fresh;
              check(
                bool,
                Printf.sprintf("tail %d not known", i),
                false,
                Ascriptions.known_to_have(tail, t),
              );
            },
          )
        | _ => failf("not a list value")
        };
      },
    ),
    test_case(
      "a record list known at one label order is not known at another",
      `Quick,
      () => {
        let v = parse_and_evaluate("[(a = 1, b = 2), (a = 3, b = 4)]");
        let t = typ("[(a = Int, b = Int)]");
        check(bool, "the same object", true, phys_equal(push(v, t), v));
        check(bool, "known", true, Ascriptions.known_to_have(v, t));
        check(
          bool,
          "not at the other order",
          false,
          Ascriptions.known_to_have(v, typ("[(b = Int, a = Int)]")),
        );
        check(
          bool,
          "not at another label",
          false,
          Ascriptions.known_to_have(v, typ("[(a = Int, c = Int)]")),
        );
      },
    ),
    test_case(
      "a value given back at ? is known at ? only",
      `Quick,
      () => {
        let v = parse_and_evaluate("[1, 2]");
        let t = typ("?");
        check(bool, "the same object", true, phys_equal(push(v, t), v));
        check(bool, "known at ?", true, Ascriptions.known_to_have(v, t));
        check(
          bool,
          "not at [String]",
          false,
          Ascriptions.known_to_have(v, typ("[String]")),
        );
        check(
          bool,
          "forgotten",
          false,
          {
            Ascriptions.forget_known_types();
            Ascriptions.known_to_have(v, t);
          },
        );
      },
    ),
    known_type_case(
      "[Int], then [String]",
      "(1, [1 : String, 2 : String, 3 : String])",
      {|let v : ? = [1, 2, 3] in
let f = fun (xs : [Int]) -> 1 in
let g = fun (xs : [String]) -> xs in
(f(v), g(v))|},
    ),
    known_type_case(
      "?, [Int], then [String], twice",
      "(1, 1, [1 : String, 2 : String], 1, [1 : String, 2 : String])",
      {|let v : ? = [1, 2] in
let f = fun (xs : ?) -> 1 in
let g = fun (xs : [Int]) -> 1 in
let h = fun (xs : [String]) -> xs in
(f(v), g(v), h(v), g(v), h(v))|},
    ),
    known_type_case(
      "[Int], then [Float] and [Bool]",
      "(1, [1 : Float, 2 : Float], [1 : Bool, 2 : Bool], 1)",
      {|let v : ? = [1, 2] in
let f = fun (xs : [Int]) -> 1 in
let g = fun (xs : [Float]) -> xs in
let h = fun (xs : [Bool]) -> xs in
(f(v), g(v), h(v), f(v))|},
    ),
    known_type_case(
      "a recursive function at [Int], then one at [String]",
      "(3, [3 : String])",
      {|let v : ? = [1, 2, 3] in
let len = fun (xs : [Int]) -> case xs | [] => 0 | _ :: t => 1 + len(t) end in
let last = fun (xs : [String]) ->
  case xs | [] => [] | [x] => [x] | _ :: t => last(t) end in
(len(v), last(v))|},
    ),
    known_type_case(
      "a nested list at [[Int]], then its head at [String]",
      "(1, [1 : String])",
      {|let v : ? = [[1], [2]] in
let f = fun (xs : [[Int]]) -> 1 in
let hd = fun (xs : [[Int]]) -> case xs | h :: _ => h | [] => [] end in
let g = fun (xs : [String]) -> xs in
(f(v), g(hd(v)))|},
    ),
    known_type_case(
      "a pair holding a list at (Int, [Int]), then (Int, [String])",
      "(1, (1, [2 : String, 3 : String]))",
      {|let v : ? = (1, [2, 3]) in
let f = fun (p : (Int, [Int])) -> 1 in
let g = fun (p : (Int, [String])) -> p in
(f(v), g(v))|},
    ),
    test_case(
      "evaluating a program twice gives the same result",
      `Quick,
      () => {
        Ascriptions.forget_known_types();
        let program =
          elaborate(
            parse_exp(
              {|let v : ? = [1, 2] in
let f = fun (xs : [Int]) -> 1 in
let g = fun (xs : [String]) -> xs in
(f(v), g(v))|},
            ),
          );
        let first = evaluate(program);
        check(dhexp_typ, "again", first, evaluate(program));
        Ascriptions.forget_known_types();
        check(dhexp_typ, "after forgetting", first, evaluate(program));
        check(
          dhexp_typ,
          "the failed casts",
          parse_exp("(1, [1 : String, 2 : String])"),
          first,
        );
      },
    ),
  ],
);
