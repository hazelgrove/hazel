/* Type functions (`abs`, parameterized aliases) against the kinds the
   surrounding position expects, and polymorphic constructors used where
   the expected type does not determine their type arguments. */
open Alcotest;
open Language;
open Test_Statics_Prelude;

let static_errors = (src: string): list(Mark.t) =>
  Test_Statics_ParameterizedTypes.static_errors(src);

let kind_mismatch = (actual: TypKind.t): Mark.t =>
  TypKindMismatch({
    expected: TypKind.Type,
    actual,
  });

let type_to_type = TypKind.Arrow([TypKind.Type], TypKind.Type);

let check_marks = (name, expected: list(Mark.t), src) =>
  check(
    list(testable_issue),
    name,
    List.map(~f=m => Marks([m]), expected),
    List.map(~f=m => Marks([m]), static_errors(src)),
  );

let no_errors = (name, src) => check_marks(name, [], src);

/* An argument with 2^14 different parts, which nothing shares. */
let discarded_argument_test =
  test_case(
    "a discarded argument is not gone through",
    `Quick,
    () => {
      let levels = 14;
      let large =
        String.concat(
          List.init(levels, ~f=i =>
            Printf.sprintf(
              "type T%d(a) = (T%d((a, Int)), T%d((a, Bool))) in ",
              i + 1,
              i,
              i,
            )
          ),
        );
      /* Of statics alone: Test_Statics_Prelude.statics also goes through each
         type it records. */
      let work = uses => {
        let exp =
          Test_Statics_ParameterizedTypes.parse_menhir_exp(
            "type T0(a) = a in " ++ large ++ uses,
          );
        let before = TypWalk.work^;
        let (info_map, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        let work = TypWalk.work^ - before;
        check(int, uses, 0, List.length(errors(info_map)));
        work;
      };
      List.iter(
        [
          "type Drop(a) = Int in let x : Drop(T14(Int)) = 1 in x",
          "type Snd(a, b) = b in let x : Snd(T14(Int), Int) = 1 in x",
          "type Snd(a, b) = b in type D = Snd(T14(Int), _) in let x : D(Int) = 1 in x",
          /* A hole gives itself, whatever it is applied to. */
          "type H = ? in let x : H(T14(Int)) = 1 in x",
        ],
        ~f=uses => {
          /* Once: what is remembered of the first time makes a second cheap. */
          let work = work(uses);
          check(
            bool,
            Printf.sprintf("%s takes %d", uses, work),
            true,
            work < 10_000,
          );
        },
      );
    },
  );

let tests = (
  "Statics.TypeFunctions",
  [
    discarded_argument_test,
    /* Max's examples on #2254: a type function is not a type, so it
       cannot annotate a value, whether bare or under another type. */
    test_case("abs annotating a value is a kind error", `Quick, () =>
      check_marks(
        "kind mismatch",
        [kind_mismatch(type_to_type)],
        {|let x : abs A -> A = ? in x|},
      )
    ),
    test_case(
      "abs inside a product in an alias body is a kind error", `Quick, () =>
      check_marks(
        "kind mismatch on the abs only",
        [kind_mismatch(type_to_type)],
        {|type T = (Int, abs B -> B) in ?|},
      )
    ),
    test_case("abs as a poly body is a kind error", `Quick, () =>
      check_marks(
        "kind mismatch",
        [kind_mismatch(type_to_type)],
        {|let w : poly a -> abs b -> b = ? in w|},
      )
    ),
    test_case("an unapplied type function alias is a kind error", `Quick, () =>
      check_marks(
        "kind mismatch",
        [kind_mismatch(type_to_type)],
        {|type F = abs a -> [a] in let y : F = ? in y|},
      )
    ),
    test_case("a poly type cannot be applied to a type", `Quick, () =>
      check_marks(
        "non-arrow kind",
        [TypParamApplyNonArrowKind(TypKind.Type)],
        {|type P = poly a -> a -> a in let z : P(Int) = ? in z|},
      )
    ),
    test_case("curried abs and its partial application are fine", `Quick, () =>
      no_errors(
        "no errors",
        {|type C = abs a -> abs b -> (a, b) in
type C1 = C(Int) in
let c : C1(Bool) = (1, true) in c|},
      )
    ),
    /* Max's "D is not found": constructors of a curried abs alias. */
    test_case("constructors of a curried abs alias", `Quick, () =>
      no_errors(
        "no errors",
        {|type PResult = abs err -> abs ok -> + E(err) + D(ok) in
let x : PResult(String)(Bool) = D(true) in
let y : PResult(String)(Bool) = E("no") in
(x, y)|},
      )
    ),
    test_case("curried abs constructor schema", `Quick, () =>
      check(
        string,
        "D's type",
        "poly err, ok -> ok -> PResult(err)(ok)",
        {
          let exp =
            Test_Statics_ParameterizedTypes.parse_menhir_exp(
              {|type PResult = abs err -> abs ok -> + E(err) + D(ok) in D@<String, Bool>|},
            );
          let (info_map, _) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
          let found = ref("not found");
          Id.Map.iter(info_map, ~f=info =>
            switch (info) {
            | Info.InfoExp({ ctx, _ }) =>
              switch (Ctx.lookup_ctr(ctx, "D")) {
              | Some({ typ, _ }) when String.equal(found^, "not found") =>
                found := Typ.pretty_print(typ)
              /* Only the first `D` found is recorded. */
              | _ => ()
              }
            /* An expression's context holds the constructor, so no other info
               is needed. */
            | _ => ()
            }
          );
          found^;
        },
      )
    ),
    /* Alexander's B2T2 slides: a polymorphic constructor whose expected
       type says nothing about its type arguments is used at unknown ones,
       as before `Option` was parameterized, rather than rejected. */
    test_case("constructors in synthetic position", `Quick, () =>
      no_errors(
        "no errors",
        {|let a = Some(3) in
let b = [Some(1), None] in
let f = Some in
type PResult = abs err -> abs ok -> + E(err) + D(ok) in
let d = D(true) in
(a, b, f(2), d)|},
      )
    ),
    test_case("an analyzed constructor is still checked", `Quick, () =>
      check_marks(
        "payload mismatch",
        [
          ExpectationMismatch({
            ana: Atom(Int) |> Typ.temp,
            syn: Atom(Bool) |> Typ.temp,
            written_size: None,
          }),
        ],
        {|let c : Option(Int) = Some(true) in c|},
      )
    ),
    test_case("a type application's arity is checked", `Quick, () =>
      check_marks(
        "arity mismatch",
        [
          TypFunApplyArityMismatch({
            expected: 1,
            actual: 2,
          }),
        ],
        {|let id : poly a -> a -> a = typfun a -> fun x -> x in id@<Int, Bool>|},
      )
    ),
    /* Multi-binder forms rename their binders all at once, so a permuted
       list of names is alpha-equivalent, not a capture. */
    test_case(
      "a typfun with permuted binders checks against its poly", `Quick, () =>
      no_errors(
        "no errors",
        {|let f : poly a, b -> a -> b -> a =
  typfun b, a -> fun x : b -> fun y : a -> x in
let g : poly a, b, c -> (a, b, c) -> (c, a) =
  typfun c, a, b -> fun (x : c, y : a, z : b) -> (z, x) in
(f@<Int, Bool>(1)(true), g@<Int, Bool, String>((1, true, "s")))|},
      )
    ),
    test_case("polys with permuted binders are equivalent", `Quick, () =>
      no_errors(
        "no errors",
        {|let f : poly a, b -> a -> b -> a = typfun c, d -> fun x : c -> fun y : d -> x in
let g : poly b, a -> b -> a -> b = f in
g@<Int, Bool>(1)(true)|},
      )
    ),
    test_case("permuted binders still catch a real mismatch", `Quick, () =>
      check(
        list(string),
        "one mismatch",
        ["ExpectationMismatch"],
        static_errors(
          {|let f : poly a, b -> a -> b -> a = typfun c, d -> fun x : c -> fun y : d -> x in
let g : poly b, a -> a -> b -> b = f in g|},
        )
        |> List.map(~f=(m: Mark.t) =>
             switch (m) {
             | ExpectationMismatch(_) => "ExpectationMismatch"
             /* Any other mark is shown in full, so it fails the comparison
                legibly. */
             | m => Mark.show(m)
             }
           ),
      )
    ),
    /* A name bound twice by one binder list is marked at each binding,
       as a duplicate pattern variable is. */
    test_case(
      "duplicate binders are marked",
      `Quick,
      () => {
        let dup = Mark.DuplicateVar("a", Unknown(Internal) |> Typ.temp);
        check_marks(
          "alias head",
          [dup, dup],
          {|type E(a, a) = + L(a) in 1|},
        );
        check_marks("typfun", [dup, dup], {|let f = typfun a, a -> 1 in 1|});
        check_marks(
          "poly",
          [dup, dup],
          {|let f : poly a, a -> Int = ? in 1|},
        );
        check_marks("abs", [dup, dup], {|type F = abs a, a -> a in 1|});
        no_errors(
          "shadowing across binders is fine",
          {|let f : poly a -> poly a -> a = ? in 1|},
        );
      },
    ),
    /* Two parameterized types declaring the same constructor: the
       expected type picks the one it names, as for non-parameterized
       types, whichever is declared innermost. */
    test_case(
      "a shared constructor name is resolved by type",
      `Quick,
      () => {
        no_errors(
          "outer type",
          {|type A(a) = + Mk(a) in type B(a) = + Mk(a, a) in
let x : A(Int) = Mk(1) in
let y : B(Bool) = Mk(true, false) in (x, y)|},
        );
        no_errors(
          "inner type",
          {|type B(a) = + Mk(a, a) in type A(a) = + Mk(a) in
let x : B(Int) = Mk(1, 2) in
let y : A(Int) = Mk(3) in (x, y)|},
        );
        no_errors(
          "through an alias",
          {|type A(a) = + Mk(a) in type B(a) = + Mk(a, a) in
type AI = A(Int) in let x : AI = Mk(1) in x|},
        );
        no_errors(
          "patterns",
          {|type A(a) = + Mk(a) in type B(a) = + Mk(a, a) in
let f = fun (x : A(Int)) -> case x | Mk(n) => n end in
let g = fun (x : B(Int)) -> case x | Mk(n, m) => n + m end in
f(Mk(1)) + g(Mk(1, 2))|},
        );
      },
    ),
    /* An ill-kinded annotation is marked once: its ill-kinded part acts
       as `?`, so the annotated term is not also reported as a mismatch. */
    test_case(
      "a kind error in an annotation is marked once",
      `Quick,
      () => {
        let arity =
          Mark.TypParamApplyArityMismatch({
            callee: Var(TyVar.of_written("E")) |> Typ.temp,
            callee_kind:
              TypKind.Arrow([TypKind.Type, TypKind.Type], TypKind.Type),
            expected: 2,
            actual: 1,
          });
        let e = "type E(a, b) = + Lf(a) + Rt(b) in ";
        check_marks("arity", [arity], e ++ "let x : E(Int) = Lf(1) in x");
        check_marks(
          "arity, nested",
          [arity],
          e ++ "let x : (Int, E(Int)) = (1, Lf(1)) in x",
        );
        check_marks(
          "arity, function argument",
          [arity],
          e ++ "let f = fun (x : E(Int)) -> 1 in f(Lf(1))",
        );
        check_marks(
          "arity, alias definition",
          [arity],
          e ++ "type T = E(Int) in let x : T = Lf(1) in x",
        );
        check_marks(
          "unapplied",
          [kind_mismatch(type_to_type)],
          {|type Opt(a) = + No + Yes(a) in let x : Opt = Yes(1) in x|},
        );
        check_marks(
          "unapplied, expression ascription",
          [kind_mismatch(type_to_type)],
          {|type Opt(a) = + No + Yes(a) in (Yes(1) : Opt)|},
        );
        check_marks(
          "unapplied, type argument",
          [kind_mismatch(type_to_type)],
          {|type Opt(a) = + No + Yes(a) in
let id : poly a -> a -> a = typfun a -> fun x -> x in id@<Opt>(Yes(1))|},
        );
        check_marks(
          "not a type function",
          [TypParamApplyNonArrowKind(TypKind.Type)],
          {|type Foo = Int in let x : Foo(Int) = 1 in x|},
        );
      },
    ),
    /* A type hole applied to arguments is a hole, as an applied
       expression hole `?(1)` is. */
    test_case(
      "an applied type hole is a hole",
      `Quick,
      () => {
        no_errors("one argument", {|let x : ?(Int) = 1 in x + 1|});
        no_errors("two arguments", {|let x : ?(Int, Bool) = true in x|});
        no_errors(
          "in an alias",
          {|type T = ?(Int) in let x : T = true in x|},
        );
        no_errors(
          "under a poly",
          {|let f : poly a -> ?(a) -> a = typfun a -> fun x -> ? in f@<Int>(3)|},
        );
      },
    ),
    /* Parameterized aliases, type parameters, and multi-binder forms
       resolve names where written (#2732). */
    test_case(
      "resolve-at-entry for parameterized types and multi-binders",
      `Quick,
      () => {
        no_errors(
          "parameterized alias parameter shadows outer alias",
          {|type T = Int in type Box(T) = (T, T) in let x : Box(Bool) = (true, false) in x|},
        );
        no_errors(
          "outer alias inside parameterized alias survives later shadowing",
          {|type T = Int in type PairWithT(a) = (T, a) in type T = Bool in let x : PairWithT(String) = (1, "hi") in x|},
        );
        no_errors(
          "abs binder shadows outer alias",
          {|type a = Int in type Box = abs a -> (a, a) in let x : Box(Bool) = (true, false) in x|},
        );
        no_errors(
          "multi-binder typfun shadows outer alias",
          {|type a = Int in let f : poly a, b -> a -> b -> (a, b) = typfun a, b -> fun (x : a) -> fun (y : b) -> (x, y) in f@<Bool, String>(true)("hi")|},
        );
        no_errors(
          "recursive parameterized alias shadows outer alias of same name",
          {|type L(a) = (a, a) in type L(a) = + Nil + Cons(a, L(a)) in let xs : L(Int) = Cons(1, Nil) in xs|},
        );
        no_errors(
          "shadowed parameterized sums sharing a constructor resolve by ana",
          {|type Box(a) = + Mk(a) in let f = fun (x : Box(Int)) -> case x | Mk(n) => n end in type Box(a, b) = + Mk(a, b) in let y : Box(Int, Bool) = Mk(1, true) in f(Mk(42))|},
        );
        check(
          bool,
          "shadowed parameterized alias is distinct from earlier one",
          true,
          !
            List.is_empty(
              static_errors(
                {|type Box(a) = (a, a) in let mk : poly a -> a -> Box(a) = typfun a -> fun x -> (x, x) in type Box(a) = [a] in let b : Box(Int) = mk@<Int>(3) in b|},
              ),
            ),
        );
      },
    ),
    test_case(
      "unapplied parameterized module export is a kind error",
      `Quick,
      () => {
        check_marks(
          "unapplied M.Box reports TypKindMismatch",
          [kind_mismatch(type_to_type)],
          {|module M = { type Box(a) = (a, a) } in let x : M.Box = 1 in x|},
        );
        check_marks(
          "unapplied recursive M.L reports TypKindMismatch",
          [kind_mismatch(type_to_type)],
          {|module M = { type L(a) = + Nil + Cons(a, L(a)) } in let x : M.L = 1 in x|},
        );
        no_errors(
          "aliasing a parameterized module export is fine",
          {|module M = { type Box(a) = (a, a) } in type B = M.Box in let x : B(Int) = (1, 2) in x|},
        );
      },
    ),
    test_case(
      "an arity mismatch does not expose the expected poly binders", `Quick, () =>
      List.iter(
        ["a", "c"],
        ~f=name => {
          let src = "let f : poly a, b -> a = typfun " ++ name ++ " -> 1 in f";
          check(
            list(string),
            src,
            ["ExpectationMismatch"],
            List.map(static_errors(src), ~f=Mark.Variants.to_name),
          );
        },
      )
    ),
    /* `typfun` and `poly` name their types, or not, as they like: with
       parameters whose types are not written, a function fits its type by any
       names, wherever each of the two comes from. */
    test_case(
      "binders without names fit any",
      `Quick,
      () => {
        let expected = [
          ("", "poly a, b -> (a, b) -> a"),
          ("type F = poly a, b -> (a, b) -> a in ", "F"),
          ("type F = poly a, b -> (a, b) -> a in type a = Int in ", "F"),
          (
            "type F = poly a, b -> (a, b) -> a in type a = Int in type b = Bool in ",
            "F",
          ),
          (
            "type F(c) = poly a, b -> (a, b) -> a in type a = Int in ",
            "F(a)",
          ),
          (
            "module M = { type F = poly a, b -> (a, b) -> a } in type b = Int in ",
            "M.F",
          ),
          ("", "poly ?, b -> (?, b) -> ?"),
          ("", "poly a, ? -> (a, ?) -> a"),
          ("", "poly ? -> ? -> ?"),
        ];
        let binders = ["a", "b", "c", "?"];
        List.iter(expected, ~f=((defs, ty)) =>
          List.iter(List.cartesian_product(binders, binders), ~f=((x, y)) =>
            if (String.equal(x, "?") || !String.equal(x, y)) {
              no_errors(
                "typfun " ++ x ++ ", " ++ y ++ " as " ++ defs ++ ty,
                Printf.sprintf(
                  "%slet f : %s = typfun %s, %s -> fun (x, y) -> x in f@<Int, String>((1, \"hi\"))",
                  defs,
                  ty,
                  x,
                  y,
                ),
              );
            }
          )
        );
        /* One in another. */
        List.iter(
          [
            "type F = poly a -> a -> a in type a = Int in let f : F = typfun ? -> fun x -> x in f@<String>(\"hello\")",
            "type F = poly a -> a -> a in let g : poly a -> F = typfun a -> typfun ? -> fun x -> x in g@<Int>@<String>(\"hello\")",
            "type F = poly a -> a -> a in let g : poly a -> F = typfun ? -> typfun a -> fun x -> x in g@<Int>@<String>(\"hello\")",
            "type F = poly a -> a -> a in let g : poly b -> (b, F) = typfun a -> (?, typfun ? -> fun x -> x) in g@<Int>",
          ],
          ~f=src =>
          no_errors(src, src)
        );
      },
    ),
    test_case(
      "multi-hole poly binder enforces arity",
      `Quick,
      () => {
        check(
          bool,
          "poly ?, ? -> Int rejects 3-binder typfun",
          true,
          !
            List.is_empty(
              static_errors(
                {|let f : poly ?, ? -> Int = typfun a, b, c -> 1 in f|},
              ),
            ),
        );
        check(
          bool,
          "poly ?, ? -> Int rejects 1-binder typfun",
          true,
          !
            List.is_empty(
              static_errors(
                {|let f : poly ?, ? -> Int = typfun a -> 1 in f|},
              ),
            ),
        );
        no_errors(
          "poly ?, ? -> Int accepts 2-binder typfun",
          {|let f : poly ?, ? -> Int = typfun a, b -> 1 in f|},
        );
        no_errors(
          "single-hole poly ? -> Int accepts multi-binder typfun (TypAp wildcard)",
          {|let f : poly ? -> Int = typfun a, b -> 1 in f|},
        );
      },
    ),
    test_case(
      "parenthesized and projected type functions preserve kind expectation",
      `Quick,
      () => {
        no_errors(
          "parenthesized alias RHS: Option",
          {|type B = (Option) in let x : B(Int) = Some(1) in x|},
        );
        no_errors(
          "nested parens alias RHS: ((Option))",
          {|type B = ((Option)) in let x : B(Int) = Some(1) in x|},
        );
        no_errors(
          "parenthesized alias RHS: M.Box",
          {|module M = { type Box(a) = (a, a) } in type B = (M.Box) in let x : B(Int) = (1, 2) in x|},
        );
        no_errors(
          "parenthesized callee: (Option)(Int)",
          {|let x : (Option)(Int) = Some(1) in x|},
        );
        no_errors(
          "parenthesized abs callee: (abs a -> (a, a))(Int)",
          {|let x : (abs a -> (a, a))(Int) = (1, 2) in x|},
        );
        no_errors(
          "parenthesized module export callee: (M.Box)(Int)",
          {|module M = { type Box(a) = (a, a) } in let x : (M.Box)(Int) = (1, 2) in x|},
        );
        no_errors(
          "parenthesized partial application callee: (R(Int))(Bool)",
          {|type R = abs a -> abs b -> (a, b) in let x : (R(Int))(Bool) = (1, true) in x|},
        );
        let check_editor_no_errors = (name, src) => {
          let marks =
            statics(parse_exp(src))
            |> errors
            |> List.map(~f=snd)
            |> List.concat;
          check(
            list(testable_issue),
            name,
            [],
            List.map(~f=m => Marks([m]), marks),
          );
        };
        check_editor_no_errors(
          "folded alias RHS: ^^fold(Option)",
          {|type B = ^^fold(Option) in let x : B(Int) = Some(1) in x|},
        );
        check_editor_no_errors(
          "folded alias RHS: ^^fold(M.Box)",
          {|module M = { type Box(a) = (a, a) } in type B = ^^fold(M.Box) in let x : B(Int) = (1, 2) in x|},
        );
        check_editor_no_errors(
          "folded callee: ^^fold(Option)(Int)",
          {|let x : ^^fold(Option)(Int) = Some(1) in x|},
        );
      },
    ),
    test_case(
      "parenthesized and folded sum variants report TypWantConstructorFoundType",
      `Quick,
      () => {
        let editor_marks = (src: string): list(Mark.t) =>
          statics(parse_exp(src))
          |> errors
          |> List.map(~f=snd)
          |> List.concat;
        let want_ctr_rank =
          Mark.Variants.to_rank(
            Mark.TypWantConstructorFoundType(Unknown(Internal) |> Typ.temp),
          );
        let has_want_ctr = (marks: list(Mark.t)): bool =>
          List.exists(marks, ~f=m =>
            Mark.Variants.to_rank(m) == want_ctr_rank
          );
        check(
          bool,
          "parenthesized sum variant: + (A) + B",
          true,
          has_want_ctr(editor_marks({|type T = + (A) + B in 1|})),
        );
        check(
          bool,
          "parenthesized sum variant naming alias in scope: type A = Int in + (A) + B",
          true,
          has_want_ctr(
            editor_marks({|type A = Int in type T = + (A) + B in 1|}),
          ),
        );
        check(
          bool,
          "folded sum variant: + ^^fold(A) + B",
          true,
          has_want_ctr(editor_marks({|type T = + ^^fold(A) + B in 1|})),
        );
        check(
          bool,
          "folded sum variant naming alias in scope: type A = Int in + ^^fold(A) + B",
          true,
          has_want_ctr(
            editor_marks({|type A = Int in type T = + ^^fold(A) + B in 1|}),
          ),
        );
      },
    ),
    /* 2254/F169: a `rec` and its variable have the kind of its body. */
    test_case(
      "a recursive type function is applied, as one from a declaration is",
      `Quick,
      () => {
        no_errors(
          "a tree",
          {|type T = rec R -> abs a -> + Leaf + Branch(R(a)) in let x : T(Int) = ? in x|},
        );
        no_errors(
          "its constructors",
          {|type T = rec R -> abs a -> + Leaf + Branch(a, R(a)) in let x : T(Int) = Branch(1, Leaf) in case x | Leaf => 0 | Branch(n, _) => n end|},
        );
        no_errors(
          "applied where it is written",
          {|let x : (rec R -> abs a -> + Leaf + Branch(a, R(a)))(Int) = Branch(1, Leaf) in x|},
        );
        no_errors(
          "two parameters and a deferred argument",
          {|type T = rec R -> abs a, b -> + End(b) + More(a, R(a, b)) in type U = T(Int, _) in let x : U(Bool) = More(1, End(true)) in x|},
        );
        no_errors(
          "curried",
          {|type T = rec R -> abs a -> abs b -> + End(b) + More(a, R(a)(b)) in let x : T(Int)(Bool) = More(1, End(true)) in x|},
        );
        no_errors(
          "under a poly",
          {|type T = rec R -> abs a -> + Leaf + Branch(poly b -> R((a, b))) in let x : T(Int) = Leaf in x|},
        );
        no_errors(
          "nested recs, each used as a type function",
          {|type T = rec R -> rec S -> abs a -> + Leaf + One(R(a)) + Two(S(a)) in let x : T(Int) = One(Two(Leaf)) in case x | One(Two(Leaf)) => 1 | _ => 0 end|},
        );
        no_errors(
          "a rec of a type in a rec of a type function",
          {|type T = rec R -> abs a -> rec S -> + Leaf + One(R(a)) + Two(S) in let x : T(Int) = One(Two(Leaf)) in x|},
        );
      },
    ),
    test_case(
      "a recursive type function is no type of a value",
      `Quick,
      () => {
        check_marks(
          "annotation",
          [kind_mismatch(type_to_type)],
          {|let x : rec R -> abs a -> + Leaf + Branch(R(a)) = Leaf in x|},
        );
        check_marks(
          "list of them",
          [kind_mismatch(type_to_type)],
          {|type T = [rec R -> abs a -> + Leaf + Branch(R(a))] in ?|},
        );
        check_marks(
          "poly body",
          [kind_mismatch(type_to_type)],
          {|let x : poly b -> rec R -> abs a -> (a, R(a)) = ? in x|},
        );
      },
    ),
    test_case(
      "a rec's variable is used at the kind of the body",
      `Quick,
      () => {
        check_marks(
          "unapplied in one place, applied in another",
          [kind_mismatch(type_to_type)],
          {|type T = rec R -> abs a -> + A(R) + B(R(a)) in ?|},
        );
        check_marks(
          "applied in a type of kind Type",
          [TypParamApplyNonArrowKind(TypKind.Type)],
          {|type T = rec R -> + A(R(Int)) + B(R) in ?|},
        );
        check_marks(
          "applied across a poly, which has kind Type",
          [TypParamApplyNonArrowKind(TypKind.Type)],
          {|type T = rec R -> poly a -> (a, R(a)) in ?|},
        );
        check_marks(
          "the wrong number of arguments",
          [
            TypParamApplyArityMismatch({
              callee: Var(TyVar.of_written("R")) |> Typ.temp,
              callee_kind: type_to_type,
              expected: 1,
              actual: 2,
            }),
          ],
          {|type T = rec R -> abs a -> + A(R(a, a)) in ?|},
        );
        check_marks(
          "a type function given itself",
          [kind_mismatch(type_to_type)],
          {|type F(x) = abs b -> (x, b) in type T = rec R -> F(R) in ?|},
        );
      },
    ),
    /* No kind, or no finite one, solves these; each is a loop, with a warning
       of its own, or needs no more than the callee's kind. */
    test_case("a rec whose body's kind depends on its variable", `Quick, () =>
      List.iter(
        [
          "type T = rec R -> R in ?",
          "type T = rec R -> abs a -> R in ?",
          "type T = rec R -> abs a -> R(a) in ?",
          "type T = rec R -> rec S -> R in ?",
          "type F(x) = [x] in type T = rec R -> F(R) in let x : T = [[]] in x",
          "type F(x) = x in type T = rec R -> F(R) in ?",
        ],
        ~f=src =>
        no_errors(src, src)
      )
    ),
    test_case(
      "Info.typ stores typ_kind matching Kinding.kind_of_typ across type forms",
      `Quick,
      () => {
        let typ_kind_testable =
          testable(Fmt.using(TypKind.show, Fmt.string), TypKind.equal);
        let check_all_info_kinds = (name, info_map) =>
          Id.Map.iter(info_map, ~f=info =>
            switch (info) {
            | Info.InfoTyp(ti) =>
              check(
                typ_kind_testable,
                name ++ ": " ++ Typ.pretty_print(ti.user_term),
                Kinding.kind_of_typ(ti.ctx, ti.user_term),
                ti.typ_kind,
              )
            /* Only a type info records a kind to check. */
            | _ => ()
            }
          );
        let programs = [
          (
            "curried abs and partial ap",
            {|type C = abs a -> abs b -> (a, b) in
type C1 = C(Int) in
let c : C1(Bool) = (1, true) in c|},
          ),
          (
            "multi-arg alias, parens, holes, unbound",
            {|type P = (Option) in
let a : (Option)(Int) = Some(1) in
let b : Either(Int, Bool) = L(1) in
let c : ?(Int) = 1 in
let d : Foo = ? in
let e : Option = ? in
(a, b, c, d, e)|},
          ),
          (
            "module parameterized and recursive exports",
            {|module M = {
  type Box(a) = (a, a);
  type L(a) = + Nil + Cons(a, L(a))
} in
type B = (M.Box) in
let x : (M.Box)(Int) = (1, 2) in
let y : M.L(Bool) = Nil in
(x, y)|},
          ),
          (
            "recursive type and multi-binder abs",
            {|type R = rec x -> + Z + S(x) in
type F = abs a, b -> (a, b) in
let x : F(R, Int) = (Z, 1) in x|},
          ),
          (
            "recursive type functions",
            {|type T = rec R -> abs a -> + Leaf + Branch(R(a)) in
type U = rec R -> rec S -> abs a, b -> (R(a, b), S(b, a)) in
type V = rec R -> abs a -> R in
let x : rec R -> abs a -> R(a) = ? in x|},
          ),
        ];
        List.iter(
          programs,
          ~f=((name, src)) => {
            let exp = Test_Statics_ParameterizedTypes.parse_menhir_exp(src);
            let (info_map, _) =
              Statics.mk(
                CoreSettings.on,
                Builtins.ctx_init(Some(Int)),
                exp,
              );
            check_all_info_kinds(name, info_map);
          },
        );
        /* Also check Projector(_, t) via editor parser */
        check_all_info_kinds(
          "folded type function",
          statics(
            parse_exp(
              {|type B = ^^fold(Option) in let x : ^^fold(Option)(Int) = Some(1) in x|},
            ),
          ),
        );
        /* Spot-check exact stored typ_kind values directly on InfoTyp entries */
        let exp =
          Test_Statics_ParameterizedTypes.parse_menhir_exp(
            {|type C = abs a -> abs b -> (a, b) in
type C1 = C(Int) in
module M = { type Box(a) = (a, a) } in
type B = (M.Box) in
let x : (C1(Bool), ?(Int), Foo) = ((1, true), 2, ?) in x|},
          );
        let (info_map, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        let find_kind = (pred, label) => {
          let found = ref(None);
          Id.Map.iter(info_map, ~f=info =>
            switch (info) {
            | Info.InfoTyp(ti) when Option.is_none(found^) && pred(ti) =>
              found := Some(ti.typ_kind)
            /* Only the first type info satisfying the predicate is recorded. */
            | _ => ()
            }
          );
          switch (found^) {
          | Some(k) => k
          | None => fail("missing InfoTyp for " ++ label)
          };
        };
        check(
          typ_kind_testable,
          "curried abs",
          TypKind.Arrow([TypKind.Type], type_to_type),
          find_kind(
            (ti: Info.typ) =>
              switch (ti.user_term.term) {
              | TypAbs(_, { term: TypAbs(_, _), _ }) => true
              /* Only the curried `abs` is sought. */
              | _ => false
              },
            "curried abs",
          ),
        );
        check(
          typ_kind_testable,
          "partial ap C(Int)",
          type_to_type,
          find_kind(
            (ti: Info.typ) =>
              switch (ti.user_term.term) {
              | TypParamAp({ term: Var(v), _ }, _) =>
                String.equal(TyVar.written(v), "C")
              /* Only an application of `C` is sought. */
              | _ => false
              },
            "C(Int)",
          ),
        );
        check(
          typ_kind_testable,
          "full ap C1(Bool)",
          TypKind.Type,
          find_kind(
            (ti: Info.typ) =>
              switch (ti.user_term.term) {
              | TypParamAp({ term: Var(v), _ }, _) =>
                String.equal(TyVar.written(v), "C1")
              /* Only an application of `C1` is sought. */
              | _ => false
              },
            "C1(Bool)",
          ),
        );
        check(
          typ_kind_testable,
          "parenthesized module export (M.Box)",
          type_to_type,
          find_kind(
            (ti: Info.typ) =>
              switch (ti.user_term.term) {
              | Parens({
                  term: ProdProjection(_, { term: Label("Box"), _ }),
                  _,
                }) =>
                true
              /* Only the projection of `Box` is sought. */
              | _ => false
              },
            "(M.Box)",
          ),
        );
        check(
          typ_kind_testable,
          "applied hole ?(Int)",
          TypKind.Unknown,
          find_kind(
            (ti: Info.typ) =>
              switch (ti.user_term.term) {
              | TypParamAp({ term: Unknown(_), _ }, _) => true
              /* Only an applied hole is sought. */
              | _ => false
              },
            "?(Int)",
          ),
        );
        check(
          typ_kind_testable,
          "unbound var Foo",
          TypKind.Unknown,
          find_kind(
            (ti: Info.typ) =>
              switch (ti.user_term.term) {
              | Var(v) => String.equal(TyVar.written(v), "Foo")
              /* Only the reference to `Foo` is sought. */
              | _ => false
              },
            "Foo",
          ),
        );
      },
    ),
    test_case(
      "ill-kinded type application argument is reported once (not duplicated on TypParamAp)",
      `Quick,
      () => {
        let two_arg_kind =
          TypKind.Arrow([TypKind.Type, TypKind.Type], TypKind.Type);
        check_marks(
          "Option(Option) reports a single TypKindMismatch",
          [kind_mismatch(type_to_type)],
          {|let x : Option(Option) = ? in x|},
        );
        check_marks(
          "Option(Option) = 1 still erases kind error without cascading",
          [kind_mismatch(type_to_type)],
          {|let x : Option(Option) = 1 in x|},
        );
        check_marks(
          "Either(Option, Int) reports a single TypKindMismatch on Option",
          [kind_mismatch(type_to_type)],
          {|let x : Either(Option, Int) = ? in x|},
        );
        let both_marks =
          static_errors({|let x : Either(Option, Either) = ? in x|});
        check(
          int,
          "Either(Option, Either) reports exactly 2 marks (once per bad arg)",
          2,
          List.length(both_marks),
        );
        check(
          bool,
          "Either(Option, Either) marks Option",
          true,
          List.exists(
            both_marks,
            ~f=
              fun
              | Mark.TypKindMismatch({ expected: Type, actual }) =>
                TypKind.equal(actual, type_to_type)
              /* Only a type function found where a type was expected counts. */
              | _ => false,
          ),
        );
        check(
          bool,
          "Either(Option, Either) marks Either",
          true,
          List.exists(
            both_marks,
            ~f=
              fun
              | Mark.TypKindMismatch({ expected: Type, actual }) =>
                TypKind.equal(actual, two_arg_kind)
              /* Only a type function found where a type was expected counts. */
              | _ => false,
          ),
        );
        check_marks(
          "partially applied R(Option) still reports both bad arg and unapplied result",
          [kind_mismatch(type_to_type), kind_mismatch(type_to_type)],
          {|type R = abs e -> abs o -> + Err(e) + Ok(o) in let x : R(Option) = ? in x|},
        );
      },
    ),
    test_case(
      "an alias application that reduces to a type variable is that variable",
      `Quick,
      () => {
        let no_errors = src => no_errors(src, src);
        no_errors(
          {|type Id(t) = t in typfun a -> fun (x : a) -> let y : Id(a) = x in y|},
        );
        no_errors(
          {|type Id(t) = t in typfun a -> fun (x : Id(a)) -> let y : a = x in y|},
        );
        no_errors(
          {|type Const(t, u) = t in typfun a -> fun (x : a) -> let y : Const(a, Int) = x in y|},
        );
        /* The other forms that reduce: a projection and a recursive family. */
        no_errors(
          {|typfun a -> type P = (l=a, m=Int) in fun (x : a) -> let y : P.l = x in y|},
        );
        no_errors(
          {|type Const(t, u) = t in type G(t) = Const(t, G(t)) in typfun a -> fun (x : a) -> let y : G(a) = x in y|},
        );
        /* Another variable is still another type. */
        check(
          int,
          "Id(b) is not a",
          1,
          List.length(
            static_errors(
              {|type Id(t) = t in typfun a, b -> fun (x : a) -> let y : Id(b) = x in y|},
            ),
          ),
        );
      },
    ),
    test_case(
      "a recursive family compares the same before and after it is reduced",
      `Quick,
      () => {
        /* `A` keeps no recursion once reduced, so `A(Bool)` unfolds to Int, as
           `A(Int)` does; nor does its argument matter, compared as a family. */
        let { ctx, ana, _ }: Info.exp =
          info_where(
            statics(
              parse_exp(
                {|type Fst(t, u) = t in type A(t) = Fst(Int, A(t)) in let x : (A(Bool), A(Int)) = ? in x|},
              ),
            ),
            fun
            | EmptyHole => true
            /* Only the hole is sought. */
            | _ => false,
          );
        let forms = ty => [ty, Typ.weak_head_normalize(ctx, ty)];
        switch (Typ.weak_head_normalize(ctx, ana).term) {
        | Prod([Unlabeled(a), Unlabeled(b)]) =>
          List.iter(forms(a), ~f=a =>
            List.iter(
              forms(b),
              ~f=b => {
                let check = (a, b) =>
                  check(
                    bool,
                    Typ.pretty_print(a) ++ " ~ " ++ Typ.pretty_print(b),
                    true,
                    Typ.is_consistent(ctx, a, b),
                  );
                check(a, b);
                check(b, a);
              },
            )
          )
        /* The program annotates a pair, so any other type is a failure. */
        | _ => fail("the annotation is a pair")
        };
      },
    ),
    test_case(
      "a type that only reduces to itself has no values",
      `Quick,
      () => {
        /* Each defines `F` by a loop that shows no type former, directly or
           through other aliases, so neither `"s"` nor its use as an Int can
           be right; and each is warned of where it is defined. */
        let loops = (alias, f) => {
          let src =
            alias
            ++ " in let x : "
            ++ f
            ++ {| = "s" in let y : Int = x in y + 1|};
          let infos = statics(parse_exp(src));
          check(int, src, 2, List.length(errors(infos)));
          check(
            int,
            src ++ ": warned",
            1,
            Id.Map.count(infos, ~f=info =>
              List.exists(
                Info.warnings_of(info),
                ~f=Warning.equal_list_item(TPat(NonContractive("F"))),
              )
            ),
          );
        };
        loops("type F(a) = F(a)", "F(Int)");
        loops("type Id(t) = t in type F(a) = Id(F(a))", "F(Int)");
        loops("type Id(t) = t in type F = Id(F)", "F");
        loops("type Id(t) = t in type F(a) = Id(Id(F([a])))", "F(Int)");
        loops("type Snd(t, u) = u in type F(a) = Snd(a, F(a))", "F(Int)");
        loops("type F = (l=F, m=Int).l", "F");
        /* Through a recursive family that returns its argument. */
        loops(
          "type Fst(t, u) = t in type G(t) = Fst(t, G(t)) in type F = G(F)",
          "F",
        );
      },
    ),
    test_case(
      "a recursive type that reaches a type former through an alias is one",
      `Quick,
      () => {
        let no_errors = src => no_errors(src, src);
        no_errors(
          {|type Id(t) = t in type F(a) = Id([F(a)]) in let x : F(Int) = [[], [[]]] in x|},
        );
        no_errors(
          {|type Fst(t, u) = t in type F(a) = Fst(a, F(a)) in let x : F(Int) = 1 in x + 1|},
        );
      },
    ),
    test_case(
      "== asks only about the field a projection names",
      `Quick,
      () => {
        let errors = (expected, src) =>
          check(
            int,
            src,
            expected,
            List.length(errors(statics(parse_exp(src)))),
          );
        errors(
          0,
          {|type P = (a=Int, f=Int -> Int) in let x : P.a = 1 in x == x|},
        );
        errors(
          1,
          {|type P = (a=Int, f=Int -> Int) in let g : P.f = fun x -> x in g == g|},
        );
        /* An extension replaces the fields it names. */
        errors(
          0,
          {|type P = (a=Int, f=Int -> Int) ... (f=Int) in let p : P = (a=1, f=2) in p == p|},
        );
        errors(
          1,
          {|type P = (a=Int, f=Int) ... (f=Int -> Int) in let p : P = (a=1, f=fun x -> x) in p == p|},
        );
      },
    ),
    test_case(
      "a kind error in an alias is marked once, also when a module exports it",
      `Quick,
      () =>
      List.iter(
        [
          {|type T(a) = a(Int) in let outside : T(Bool) = true in outside|},
          {|module M = { type T(a) = a(Int); let z = 1 } in let outside : M.T(Bool) = true in outside|},
          {|module M = { type T(a) = + A + B(a(Int), T(a)); let z = 1 } in let outside : M.T(Bool) -> Int = fun x -> 1 in outside|},
          {|module M = { type O = (Int, Option); let z = 1 } in let outside : M.O = (1, true) in outside|},
        ],
        ~f=src =>
        check(int, src, 1, List.length(errors(statics(parse_exp(src)))))
      )
    ),
    test_case(
      "option_bind's callback returns an option",
      `Quick,
      () => {
        let errors = (expected, src) =>
          check(
            int,
            src,
            expected,
            List.length(errors(statics(parse_exp(src)))),
          );
        errors(
          1,
          {|case option_bind(Some(1), fun x -> 42) | None => 0 | Some(y) => 1 end|},
        );
        errors(
          0,
          {|case option_bind(Some(1), fun x -> Some(x)) | None => 0 | Some(y) => 1 end|},
        );
      },
    ),
    /* `type T(a)(b) = …` would bind only `b`, so `a` must not be dropped
       silently. A parenthesized pattern repeats the marks of what it holds. */
    test_case(
      "an alias head with two parameter lists is rejected, however it is written",
      `Quick,
      () =>
      List.iter(
        [
          "type T(a)(b) = b in 1",
          "type (T(a))(b) = b in 1",
          "type ((T(a)))(b) = b in 1",
          "module M = { type T(a)(b) = b } in 1",
        ],
        ~f=src =>
        check(
          list(testable_issue),
          src,
          [Marks([TPatParamNotAtAliasHead("T")])],
          List.map(errors(statics(parse_exp(src))), ~f=((_, ms)) =>
            Marks(ms)
          )
          |> List.dedup_and_sort(~compare=Poly.compare),
        )
      )
    ),
    test_case(
      "parentheses around a binder list change nothing, however many",
      `Quick,
      () =>
      List.iter(
        [
          "type F = abs ((a, b)) -> (a, b) in let x : F(Int, Bool) = (1, true) in x",
          "type F = abs (((a, b))) -> (a, b) in let x : F(Int, Bool) = (1, true) in x",
          "let f : poly ((a, b)) -> a -> b -> a = typfun ((a, b)) -> fun x -> fun y -> x in f@<Int, Bool>(1)(true)",
          "let f : poly ((a)) -> a -> a = typfun ((a)) -> fun x -> x in f@<Int>(1)",
        ],
        ~f=src =>
        check(
          list(testable_issue),
          src,
          [],
          List.map(errors(statics(parse_exp(src))), ~f=((_, ms)) =>
            Marks(ms)
          ),
        )
      )
    ),
    /* 2254/F148: completion and statics give a constructor one type. */
    test_case(
      "a constructor is suggested exactly where statics accepts it", `Quick, () =>
      List.iter(
        [
          "Option(Int)",
          "Int -> Option(Int)",
          "Bool -> Option(Int)",
          "poly a -> Option(a)",
          "poly a -> a -> Option(a)",
          "poly a -> Int -> Option(a)",
          "Either(Int, Bool)",
          "Int -> Either(Int, Bool)",
          "Bool -> Either(Int, Bool)",
          "poly a, b -> a -> Either(a, b)",
          "Int",
          "[Option(Int)]",
        ],
        ~f=ty => {
          let hole =
            info_where(
              statics(parse_exp("let x : " ++ ty ++ " = ? in 1")),
              fun
              | EmptyHole => true
              /* Only the hole is sought. */
              | _ => false,
            );
          let offered =
            Haz3lcore.TyDiCtx.suggest_variable(InfoExp(hole))
            |> List.map(~f=(s: Haz3lcore.TyDiSuggestion.t) => s.content);
          List.iter(["None", "Some", "L", "R"], ~f=ctr =>
            check(
              bool,
              ctr ++ " : " ++ ty,
              List.is_empty(
                errors(
                  statics(
                    parse_exp("let x : " ++ ty ++ " = " ++ ctr ++ " in 1"),
                  ),
                ),
              ),
              List.mem(offered, ctr, ~equal=String.equal),
            )
          );
          /* `C(` is offered where applying `C` fits and `C` alone does not. */
          List.iter(
            ["Some", "L", "R"],
            ~f=ctr => {
              let fits = def =>
                List.is_empty(
                  errors(
                    statics(
                      parse_exp("let x : " ++ ty ++ " = " ++ def ++ " in 1"),
                    ),
                  ),
                );
              check(
                bool,
                ctr ++ "(?) : " ++ ty,
                fits(ctr ++ "(?)") && !fits(ctr),
                List.mem(offered, ctr ++ "(", ~equal=String.equal),
              );
            },
          );
        },
      )
    ),
    /* R is a type function of its second argument only once the
       alias in its body is expanded. */
    test_case(
      "a curried family whose body is an application unfolds", `Quick, () =>
      List.iter(
        [
          {|type Pair(x) = abs b -> (x, b) in type R = abs a -> Pair([R(a)(a)]) in let v : R(Int)(Bool) = ([], true) in let (_, b) = v in b|},
          {|type Two(x) = abs b -> + A(x) + B(b) in type R = abs a -> Two([R(a)(a)]) in let v : R(Int)(Bool) = B(true) in case v | A(_) => false | B(b) => b end|},
        ],
        ~f=src =>
        no_errors(src, src)
      )
    ),
    /* A labeled argument is a tuple of that one label, whether or not other
       arguments stand beside it. */
    test_case(
      "labeled type arguments",
      `Quick,
      () => {
        let accepted = src =>
          check(
            list(testable_issue),
            src,
            [],
            errors(statics(parse_exp(src)))
            |> List.map(~f=((_, marks)) => Marks(marks)),
          );
        List.iter(
          [
            {|let x : Option(a=Int) = Some(3) in x|},
            {|let x : Either(a=Int, b=Bool) = L(3) in x|},
            {|let x : Either(a=Int, b=Bool) = R(b=true) in x|},
            {|let x : Either(a=Int, b=Bool) = L(3) in (x : Either((a=Int), (b=Bool)))|},
            {|type Pair(p, q) = (p, q) in let x : Pair(a=Int, Bool) = (3, true) in x|},
            /* Two tuples of one label each, not one tuple with the label
               twice */
            {|let x : Either(a=Int, a=Bool) = L(3) in x|},
            /* And one of no label, which is not its entry, as (_=3) is not 3 */
            {|let x : Either(_ = Int, b=Bool) = L((_=3)) in x|},
            {|let f : poly p, q -> p -> p = typfun p, q -> fun x -> x in f@<a=Int, b=Bool>(3)|},
          ],
          ~f=accepted,
        );
      },
    ),
    test_case("a labeled payload of two entries is one tuple", `Quick, () =>
      check(
        bool,
        "the repeated label is marked",
        false,
        List.is_empty(
          errors(
            statics(parse_exp({|type T = + C(a=Int, a=Bool) + D in 1|})),
          ),
        ),
      )
    ),
  ],
);
