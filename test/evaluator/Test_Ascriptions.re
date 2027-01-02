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
  | ListLit((ds, _)) => ds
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
    ("a theorem", Exp.fresh(Theorem(Hyp.fresh(Var("t")), one, one))),
    ("a forall", Exp.fresh(Forall(p, one))),
    ("a use", Exp.fresh(Use(int_t, one))),
    ("a type application", Exp.fresh(TypAp(one, int_t))),
    ("a sequence", Exp.fresh(Seq(one, one))),
    ("a test", Exp.fresh(Test(one))),
    ("a hinted test", Exp.fresh(HintedTest(one, one))),
    ("a cons", Exp.fresh(Cons(one, one, int_t))),
    ("a concatenation", Exp.fresh(ListConcat(one, one, int_t))),
    ("a builtin", Exp.fresh(BuiltinFun("x"))),
    ("a tuple extension", Exp.fresh(TupleExtension(one, one))),
    ("a module", Exp.fresh(Module([]))),
  ];
};
let key_tests = [
  test_case(
    "list wrappers sharing cells keep distinct element types",
    `Quick,
    () => {
      Ascriptions.forget_known_types();
      let cells = [parse_and_evaluate("1")];
      let ints = DHExp.fresh(ListLit((cells, typ("Int"))));
      let unknown = DHExp.fresh(ListLit((cells, typ("?"))));
      let target = typ("[Int]");
      ignore(push(ints, target));
      check(
        bool,
        "known wrapper",
        true,
        Ascriptions.known_to_have(ints, target),
      );
      check(
        bool,
        "different wrapper",
        false,
        Ascriptions.known_to_have(unknown, target),
      );
      switch (DHExp.term_of(push(unknown, target))) {
      | ListLit((_, element)) =>
        check(bool, "retyped", true, Typ.fast_equal(element, typ("Int")))
      /* Retyping these integer cells must produce a list. */
      | _ => fail("expected a list")
      };
    },
  ),
  test_case(
    "only root and immediate parts are remembered and a hit skips their walk",
    `Quick,
    () => {
      Ascriptions.forget_known_types();
      let value = parse_and_evaluate("(((1, 2), 3), 4)");
      let target = typ("(((Int, Int), Int), Int)");
      let first = d =>
        switch (DHExp.term_of(d)) {
        | Tuple([Unlabeled(x), _]) => x
        /* Each tested level is an unlabeled pair in the fixture above. */
        | _ => fail("expected a pair")
        };
      let child = first(value);
      let cast = DHExp.fresh(Asc(value, target));
      let run = () => {
        let before = IdTagged.built^;
        let result = Ascriptions.transition_multiple(cast);
        let built = IdTagged.built^ - before;
        check(bool, "identity", true, phys_equal(result, value));
        built;
      };
      let cold = run();
      check(bool, "root", true, Ascriptions.known_to_have(value, target));
      check(
        bool,
        "child",
        true,
        Ascriptions.known_to_have(child, typ("((Int, Int), Int)")),
      );
      check(
        bool,
        "grandchild",
        false,
        Ascriptions.known_to_have(first(child), typ("(Int, Int)")),
      );
      check(bool, "cold cast builds child casts", true, cold > 0);
      check(int, "cached cast builds no nodes", 0, run());
    },
  ),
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
          ("[]", Exp.fresh(ListLit(([], typ("Int")))), "[Int]"),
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
  /* A closed signature with an invalid item has no hash (TypHash), so a
     list cannot be remembered at a list of it. A list of `?` is walked and
     its elements stay cast. */
  test_case(
    "at a type with no hash, a push walks the value and remembers nothing",
    `Quick,
    () => {
      Ascriptions.forget_known_types();
      let t =
        Typ.temp(
          List(
            Typ.temp(
              Sig(Closed(ClosedSig.of_items([Sig.temp(Invalid("x"))]))),
            ),
          ),
        );
      check(
        bool,
        "type has no hash",
        true,
        Option.is_none(TypHash.hash(t)),
      );
      let v = parse_and_evaluate("[1 : ?, 2 : ?]");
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
  test_case(
    "Unknown(SynSwitch) does not cache a module with a hole item at Unknown(Internal)",
    `Quick,
    () => {
      Ascriptions.forget_known_types();
      let m =
        DHExp.fresh(
          Module([
            Mod.fresh(ModVal("a", parse_and_evaluate("1"))),
            Mod.fresh(EmptyHole),
          ]),
        );
      let syn = Typ.temp(Unknown(SynSwitch));
      let unknown = Typ.temp(Unknown(Internal));
      check(
        bool,
        "SynSwitch leaves module as is",
        true,
        phys_equal(push(m, syn), m),
      );
      check(
        bool,
        "not remembered at ?",
        false,
        Ascriptions.known_to_have(m, unknown),
      );
      switch (DHExp.term_of(push(m, unknown))) {
      | Asc(inner, ty) =>
        check(bool, "wraps original module", true, phys_equal(inner, m));
        check(bool, "guarded by any_module", true, Typ.is_any_module(ty));
      /* A module with a hole item must be guarded when cast to ?. */
      | _ => fail("expected a guarded module cast")
      };
    },
  ),
  test_case(
    "signatures with different hole sites do not collide in known_types",
    `Quick,
    () => {
      Ascriptions.forget_known_types();
      let sig_with_hole = () =>
        Typ.temp(
          Sig(
            Closed(
              ClosedSig.of_items([
                Sig.fresh(
                  SigLet(
                    Pat.fresh(Asc(Pat.fresh(Var("a")), typ("Int"))),
                  ),
                ),
                Sig.fresh(EmptyHole),
              ]),
            ),
          ),
        );
      let s1 = sig_with_hole();
      let s2 = sig_with_hole();
      let v = DHExp.fresh(Asc(DHExp.fresh(EmptyHole), s1));
      check(
        bool,
        "same hole site passes",
        true,
        phys_equal(push(v, s1), v),
      );
      check(
        bool,
        "known at first site",
        true,
        Ascriptions.known_to_have(v, s1),
      );
      check(
        bool,
        "not known at second site",
        false,
        Ascriptions.known_to_have(v, s2),
      );
      check(
        bool,
        "second site stays stuck",
        false,
        phys_equal(push(v, s2), v),
      );
    },
  ),
];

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

let tests = (
  "Ascriptions",
  memo_tests
  @ label_tests
  @ label_value_tests
  @ sum_and_rec_tests
  @ key_tests
  @ row_tests
  @ kept_type_tests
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
      "(1, [1, 2, 3] : [String])",
      {|let v : ? = [1, 2, 3] in
let f = fun (xs : [Int]) -> 1 in
let g = fun (xs : [String]) -> xs in
(f(v), g(v))|},
    ),
    known_type_case(
      "?, [Int], then [String], twice",
      "(1, 1, [1, 2] : [String], 1, [1, 2] : [String])",
      {|let v : ? = [1, 2] in
let f = fun (xs : ?) -> 1 in
let g = fun (xs : [Int]) -> 1 in
let h = fun (xs : [String]) -> xs in
(f(v), g(v), h(v), g(v), h(v))|},
    ),
    known_type_case(
      "[Int], then [Float] and [Bool]",
      "(1, [1, 2] : [Float], [1, 2] : [Bool], 1)",
      {|let v : ? = [1, 2] in
let f = fun (xs : [Int]) -> 1 in
let g = fun (xs : [Float]) -> xs in
let h = fun (xs : [Bool]) -> xs in
(f(v), g(v), h(v), f(v))|},
    ),
    test_case(
      "a recursive function at [Int], then one at [String]",
      `Quick,
      () => {
        Ascriptions.forget_known_types();
        let value =
          parse_and_evaluate(
            {|let v : ? = [1, 2, 3] in
let len = fun (xs : [Int]) -> case xs | [] => 0 | _ :: t => 1 + len(t) end in
let last = fun (xs : [String]) ->
  case xs | [] => [] | [x] => [x] | _ :: t => last(t) end in
(len(v), last(v))|},
          );
        switch (DHExp.term_of(value)) {
        | Tuple([Unlabeled(n), Unlabeled({ term: Match(scrut, _), _ })]) =>
          check(dhexp_typ, "length", parse_exp("3"), n);
          check(
            dhexp_typ,
            "stuck cast in match",
            parse_exp("[1, 2, 3] : [String]"),
            scrut,
          );
        /* Anything else is the wrong value shape and fails the test. */
        | _ => failf("unexpected value: %s", Exp.show(value))
        };
      },
    ),
    known_type_case(
      "a nested list at [[Int]], then its head at [String]",
      "(1, [1] : [String])",
      {|let v : ? = [[1], [2]] in
let f = fun (xs : [[Int]]) -> 1 in
let hd = fun (xs : [[Int]]) -> case xs | h :: _ => h | [] => [] end in
let g = fun (xs : [String]) -> xs in
(f(v), g(hd(v)))|},
    ),
    known_type_case(
      "a pair holding a list at (Int, [Int]), then (Int, [String])",
      "(1, (1, [2, 3] : [String]))",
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
          parse_exp("(1, [1, 2] : [String])"),
          first,
        );
      },
    ),
  ],
);
