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
    "let f = fun (x : (?=Int)) -> x in f((a=1) : ?)",
  ),
  cast_case(
    "an unknown label stays stuck beside agreeing labels",
    ~expect="(?=1, c=2):(b=Int, c=Int)",
    "(?=1, c=2) : (b=Int, c=Int)",
  ),
  cast_case(
    "an unknown label against an unknown label stays stuck",
    ~expect="(?=1):(?=Int)",
    "let f = fun (x : (?=Int)) -> x in f((?=1) : ?)",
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
    "let f = fun (x : (Int, ?=Int)) -> x in f((1, 2) : ?)",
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

let tests = (
  "Ascriptions",
  memo_tests
  @ label_tests
  @ label_value_tests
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
