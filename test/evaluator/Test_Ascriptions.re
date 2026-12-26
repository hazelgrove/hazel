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
      let t = Label("a") |> Typ.temp;
      Ascriptions.forget_known_types();
      check(bool, "the same object", true, phys_equal(push(v, t), v));
      check(
        bool,
        "and never remembered",
        false,
        Ascriptions.known_to_have(v, t),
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

/* (2681/F17) Cast failures through a sum and through a recursive type,
   with has_type warm: the value is first given to a function at a type it
   has, so it is remembered there, and must still fail at a type it does
   not have, and pass again at the first. */
let has = (s: string, sub: string): bool =>
  String.is_substring(s, ~substring=sub);
let sum_and_rec_tests = [
  test_case(
    "a sum value known at one sum still fails at another",
    `Quick,
    () => {
      Ascriptions.forget_known_types();
      check(
        string,
        "result",
        "(1, A([1, 2]):(A([String]) + B), 1)",
        result(
          {|type R = A([String]) + B in
type S = A([Int]) + B in
let f = fun (x : S) -> 1 in
let g = fun (x : R) -> x in
let v : ? = A([1, 2]) in
(f(v), g(v), f(v))|},
        ),
      );
    },
  ),
  test_case(
    "a value of a recursive type passes at it, twice",
    `Quick,
    () => {
      Ascriptions.forget_known_types();
      let r =
        result(
          {|type T = Lf + Nd(Int, T) in
let f = fun (x : T) -> x in
let w : ? = Nd(1, Nd(2, Lf)) in
(f(w), f(w))|},
        );
      check(bool, "no cast is left in " ++ r, false, has(r, ":"));
    },
  ),
  test_case(
    "a value of one recursive type fails at another, warm or not",
    `Quick,
    () => {
      Ascriptions.forget_known_types();
      let cold =
        result(
          {|type T = Lf + Nd(Int, T) in
let v : ? = (type T = Lf + Nd(String, T) in Nd("a", Lf)) in
let y : T = v in
y|},
        );
      check(bool, "a cast is left in " ++ cold, true, has(cold, ":"));
      let warm =
        result(
          {|type T = Lf + Nd(Int, T) in
let warm : T = Nd(1, Lf) in
let k = fun (x : ?) -> x in
let v : ? = (type T = Lf + Nd(String, T) in Nd("a", Lf)) in
let y : T = k(v) in
y|},
        );
      check(string, "the same after passing casts", cold, warm);
    },
  ),
];

let cells = (v: Exp.t): list(Exp.t) =>
  switch (DHExp.term_of(v)) {
  | ListLit(ds) => ds
  | _ => failf("not a list value")
  };
let hash_of = (t: Typ.t): TypHash.t =>
  switch (TypHash.hash(t)) {
  | Some(h) => h
  | None => failf("the type has no hash")
  };

/* (2681/F18) What has_type keys a value by (Ascriptions.type_key): a term
   with parts by the term itself, so it is known once told, and an equal
   term made anew is not; an atom, the empty list and Undefined by nothing,
   so they are never known, though a push gives them back. */
let with_parts = (): list((string, Exp.t)) => {
  let one = parse_exp("1");
  let int_t = typ("Int");
  let p =
    switch (DHExp.term_of(parse_exp("let x = 1 in x"))) {
    | Let(p, _, _) => p
    | _ => failf("not a let")
    };
  [
    ("a let", parse_exp("let x = 1 in x")),
    ("a type alias", parse_exp("type T = Int in 1")),
    ("a negation", parse_exp("-x")),
    ("an invalid term", Exp.fresh(Invalid("x"))),
    ("a multihole", Exp.fresh(MultiHole([]))),
    ("a dynamic error", Exp.fresh(DynamicErrorHole(one, DivideByZero))),
    ("a deferral", Exp.fresh(Deferral(InAp))),
    ("a livelit name", Exp.fresh(LivelitName("x"))),
    ("a theorem", Exp.fresh(Theorem(p, one, one))),
    ("a proof object", Exp.fresh(ProofObject(one))),
    ("a forall", Exp.fresh(Forall(p, one))),
    ("a use", Exp.fresh(Use(int_t, one))),
    ("a type application", Exp.fresh(TypAp(one, int_t))),
    ("a sequence", Exp.fresh(Seq(one, one))),
    ("a test", Exp.fresh(Test(one))),
    ("a hinted test", Exp.fresh(HintedTest(one, one))),
    ("a cons", Exp.fresh(Cons(one, one))),
    ("a concatenation", Exp.fresh(ListConcat(one, one))),
    ("a builtin", Exp.fresh(BuiltinFun("x"))),
    ("a tuple extension", Exp.fresh(TupleExtension(one, one))),
    ("a module", Exp.fresh(Module([]))),
  ];
};
let key_tests = [
  test_case(
    "a term with parts is known once told, and only as itself",
    `Quick,
    () => {
      Ascriptions.forget_known_types();
      let t = typ("Int");
      List.iter(
        with_parts(),
        ~f=((name, d)) => {
          check(
            bool,
            name ++ ": not known",
            false,
            Ascriptions.known_to_have(d, t),
          );
          check(
            bool,
            name ++ ": new when told",
            true,
            Ascriptions.remember_has(
              Obj.repr(DHExp.term_of(d)),
              hash_of(t),
            ),
          );
          check(
            bool,
            name ++ ": known once told",
            true,
            Ascriptions.known_to_have(d, t),
          );
          check(
            bool,
            name ++ ": not new when told again",
            false,
            Ascriptions.remember_has(
              Obj.repr(DHExp.term_of(d)),
              hash_of(t),
            ),
          );
          check(
            bool,
            name ++ ": not at another type",
            false,
            Ascriptions.known_to_have(d, typ("String")),
          );
        },
      );
      let one = parse_exp("1");
      check(
        bool,
        "a term made anew is new when told",
        true,
        Ascriptions.remember_has(
          Obj.repr(DHExp.term_of(Exp.fresh(Seq(one, one)))),
          hash_of(t),
        ),
      );
      check(
        bool,
        "an equal term made anew is not known",
        false,
        Ascriptions.known_to_have(Exp.fresh(Seq(one, one)), t),
      );
    },
  ),
  test_case(
    "a value without parts is never known, though a push gives it back",
    `Quick,
    () => {
      Ascriptions.forget_known_types();
      List.iter(
        [
          ("1", parse_and_evaluate("1"), "Int"),
          ("true", parse_and_evaluate("true"), "Bool"),
          ("[]", Exp.fresh(ListLit([])), "[Int]"),
        ],
        ~f=((name, v, ty)) => {
          let t = typ(ty);
          check(
            bool,
            name ++ ": given back",
            true,
            phys_equal(push(v, t), v),
          );
          check(
            bool,
            name ++ ": not known",
            false,
            Ascriptions.known_to_have(v, t),
          );
        },
      );
      check(
        bool,
        "nor is Undefined",
        false,
        Ascriptions.known_to_have(Exp.fresh(Undefined), typ("Int")),
      );
    },
  ),
  /* A signature type has no hash (TypHash), so a list cannot be remembered
     at a list of it. Its elements do not have it and stay cast. */
  test_case(
    "at a type with no hash, a push walks the value and remembers nothing",
    `Quick,
    () => {
      Ascriptions.forget_known_types();
      let t = Typ.temp(List(Typ.temp(Sig([]))));
      let v = parse_and_evaluate("[1, 2]");
      let pushed = push(v, t);
      check(bool, "a new list", false, phys_equal(pushed, v));
      check(
        bool,
        "each element still cast",
        true,
        List.for_all(cells(pushed), ~f=d =>
          switch (DHExp.term_of(d)) {
          | Asc(_) => true
          | _ => false
          }
        ),
      );
      check(bool, "not known", false, Ascriptions.known_to_have(v, t));
      check(
        bool,
        "nor its result",
        false,
        Ascriptions.known_to_have(pushed, t),
      );
    },
  ),
];

let tests = (
  "Ascriptions",
  memo_tests
  @ sum_and_rec_tests
  @ label_tests
  @ label_value_tests
  @ key_tests
  @ [
    /* has_type is asked and told only to depth 1 (Ascriptions.memo_depth):
       a list that is a part of the pushed tuple, as in `find(rest, c, r)`,
       is remembered with its tails; a list inside one of its parts is not,
       as a function's argument is often new at every call and its deep
       parts are never asked about again. (2681/F2) */
    test_case(
      "only a pushed value and its parts are remembered",
      `Quick,
      () => {
        Ascriptions.forget_known_types();
        let v = parse_and_evaluate("([1, 2, 3], [[4, 5], [6]])");
        let t = typ("([Int], [[Int]])");
        check(bool, "the same object", true, phys_equal(push(v, t), v));
        let parts =
          switch (DHExp.term_of(v)) {
          | Tuple(es) => List.map(es, ~f=TupleEntry.value)
          | _ => failf("not a tuple value")
          };
        let (ints, lists) =
          switch (parts) {
          | [a, b] => (a, b)
          | _ => failf("not a pair")
          };
        let tail = ListLit(List.tl_exn(cells(ints))) |> DHExp.fresh;
        check(
          bool,
          "a part's tail is known",
          true,
          Ascriptions.known_to_have(tail, typ("[Int]")),
        );
        check(
          bool,
          "a list inside a part is not",
          false,
          Ascriptions.known_to_have(
            List.hd_exn(cells(lists)),
            typ("[Int]"),
          ),
        );
      },
    ),
    /* (2681/F4) An accumulator, `build((n, n) :: acc, n - 1)` with acc
       annotated, is a new first cell on a list known since the call
       before. The push must look at the new cell only. To see that it
       stops there, the tail here is TOLD to have a type it does not have:
       a push that walked it would wrap its element and give back a new
       list. */
    test_case(
      "a push through a list stops at its first known tail",
      `Quick,
      () => {
        Ascriptions.forget_known_types();
        let t = typ("[Int]");
        let tail = cells(parse_and_evaluate({|["a"]|}));
        check(
          bool,
          "the tail is new when told",
          true,
          Ascriptions.remember_has(Obj.repr(tail), hash_of(t)),
        );
        let v = ListLit([parse_and_evaluate("1"), ...tail]) |> DHExp.fresh;
        check(bool, "given back", true, phys_equal(push(v, t), v));
        check(bool, "and known", true, Ascriptions.known_to_have(v, t));
      },
    ),
    test_case(
      "consing onto a known list: the new cell is remembered, or the tail is shared",
      `Quick,
      () => {
        Ascriptions.forget_known_types();
        let t = typ("[(Int, Int)]");
        let acc = parse_and_evaluate("[(2, 2), (1, 1)]");
        check(bool, "the same object", true, phys_equal(push(acc, t), acc));
        let good =
          ListLit([parse_and_evaluate("(3, 3)"), ...cells(acc)])
          |> DHExp.fresh;
        check(bool, "given back", true, phys_equal(push(good, t), good));
        check(bool, "known", true, Ascriptions.known_to_have(good, t));
        let bad =
          ListLit([parse_and_evaluate({|("a", 3)|}), ...cells(acc)])
          |> DHExp.fresh;
        let pushed = push(bad, t);
        check(bool, "not given back", false, phys_equal(pushed, bad));
        check(bool, "not known", false, Ascriptions.known_to_have(bad, t));
        check(
          bool,
          "the known tail is kept as it is",
          true,
          phys_equal(List.tl_exn(cells(pushed)), cells(acc)),
        );
      },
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
