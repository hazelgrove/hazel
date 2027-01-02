open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* As in Test_Evaluator_Prelude, but read at once: the programs here are long. */
let parse_exp = AtOnce.exp;
let parse_and_evaluate = src => evaluate(elaborate(parse_exp(src)));
let parse_and_evaluate_test = (~ignore_constructor_types=?, expected, actual) =>
  evaluation_test(
    ~ignore_constructor_types?,
    expected ++ " == " ++ actual,
    parse_exp(expected),
    elaborate(parse_exp(actual)),
  );

/* Verify that a parameterized constructor applied at the expected type
   evaluates to a final `Constructor(_, Some(Some(specialized)))` form —
   i.e. the polymorphic constructor's implicit TypAp wrapper is fully
   reduced by the evaluator and the result carries a monomorphic type
   ascription (no stuck `TypAp` wrapping, no free-constructor errors
   when the result is re-analyzed). */
let evaluated_is_self_typed_ctr = (src: string, name: string): (bool, Exp.t) => {
  let exp = AtOnce.exp(src);
  let (_info_map, elab) =
    Statics.mk(CoreSettings.on, Language.Builtins.ctx_init(Some(Int)), exp);
  let evaluated =
    Evaluator.evaluate(~env=Language.Builtins.env_init, elab) |> fst;
  /* The result must hold a ctr of the expected name, and every one it holds
     must be fully specialized. A stuck `TypAp` leaves its ctr at a `Poly`. */
  let found = ref(false);
  let unspecialized = ref(false);
  Test_Statics_Prelude.iter_exp(
    e =>
      switch (e.term) {
      | Constructor(c, ty) when String.equal(c, name) =>
        switch (ty) {
        | None
        | Some(None)
        | Some(Some({ term: Poly(_), _ })) => unspecialized := true
        /* A type that is not a `Poly` is no longer quantified, so the
           constructor is specialized. */
        | Some(Some(_)) => found := true
        }
      /* Only a constructor of that name can count. */
      | _ => ()
      },
    evaluated,
  );
  (found^ && ! unspecialized^, evaluated);
};

/* The program stepped to a value by substitution, as the stepper runs it. */
let steps_to = (expected: string, program: string) =>
  switch (full_small_step_reduction(elaborate(parse_exp(program)))) {
  | LimitedCompleted((result, _)) =>
    check(dhexp_typ, program, parse_exp(expected), result)
  | StepLimitExceeded => fail("step limit exceeded: " ++ program)
  };

/* The test results of a documentation slide, evaluated as the editor
   runs it. */
let slide_test_results = (name: string): TestResults.t => {
  let slide =
    List.Assoc.find_exn(
      Docslides.Slides.all_slides,
      name,
      ~equal=String.equal,
    );
  let exp = AtOnce.exp(ParsedCorpus.normalize(slide.backup_text));
  let (_, elab) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Operators.default_mode)),
      exp,
    );
  let (_, state) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  TestResults.mk_results(EvaluatorState.get_tests(state));
};

/* The slides documenting parameterized types (ADTs) and polymorphism
   assert their claims with tests, all of which must pass. */
let slide_tests_pass = (name: string) =>
  test_case(
    name ++ " slide passes all its tests",
    `Quick,
    () => {
      let results = slide_test_results(name);
      check(bool, "has tests", true, results.total > 0);
      check(
        int,
        TestResults.test_summary_str(results),
        results.total,
        results.passing,
      );
    },
  );

/* A signature hides P. Both specialization and the subsequent call
   happen with a different P in scope. */
let captured_member = route => {
  let Programs.{ intro, view, impl, suffix, _ } =
    Programs.computed_box(
      ~argument="{ let read : poly a -> a -> (Int, Int, a) }",
      ~body=
        {|{ module P = { let x = 1 };
                let read = typfun a -> let saved = P.x in
                  fun (arg : a) -> case arg | y => (saved, P.x, y) end }|},
      route,
    );
  intro
  ++ Printf.sprintf(
       {|module A : %s = %s in
         module P = { let x = 2 } in
         let f = A%s.read@<Int> in
         module P = { let x = 3 } in f(P.x)|},
       view,
       Option.value_exn(~message="finite route without a module", impl),
       suffix,
     );
};

/* A type function and its result read their defining module, and the argument reads the caller's. */
let reads_defining_module = route => {
  let program = captured_member(route);
  let (info, elab) =
    statics_with_probes(no_probes, Programs.parse(program));
  check(
    int,
    "well-typed client",
    0,
    List.length(Statics.Map.error_ids(info)),
  );
  evaluation_test(
    "defining module and caller",
    parse_exp("(1, 1, 3)"),
    elab,
  );
  true;
};

let captured_member_law = {
  let routes = Programs.route_aims(~finite=true, ~minimum=1);
  QuickAndSlow.law(
    ~quick=2,
    ~count=48,
    ~aims=List.map(routes, ~f=snd),
    "Specialization and application keep the private module of the definition",
    QCheck.make(
      ~print=captured_member,
      ~shrink=Programs.shrink_route,
      Programs.gen_finite_route,
    ),
    route => {
      List.iter(Programs.drawn(routes, route), ~f=QuickAndSlow.reach);
      reads_defining_module(route);
    },
  );
};

let tests = (
  "Evaluator.TypAp",
  List.map(RecursiveFamilyEquality.cases, ~f=((name, src, expected)) =>
    test_case("recursive equality: " ++ name, `Quick, () =>
      switch (parse_and_evaluate(src).term, expected) {
      | (Atom(Bool(actual)), Some(value)) =>
        check(bool, src, value, actual)
      | (BinOp(_), None) => ()
      /* A case expects its boolean or, for incomparable values, a stuck
         `BinOp`, so any other result is wrong. */
      | _ => fail("Unexpected equality result for " ++ src)
      }
    )
  )
  @ [
    test_case(
      "a type-only hole keeps its inner binder through alias expansion",
      `Quick,
      () => {
        let src = "type F(b) = poly a -> (b, (a, a Int)) in let g = typfun a -> fun (x : F(a)) -> x in g";
        /* Ignore the extra grouping the printer can put around a hole. */
        let compact =
          String.filter(~f=c =>
            !Char.is_whitespace(c) && !String.mem("()", c)
          );
        check(
          string,
          "the a in a Int refers to the inner binder in both ascriptions",
          compact(
            "typfun a -> fun (x:(poly a1 -> (a, (a1, a1 Int)))):(poly a1 -> (a, (a1, a1 Int))) -> x",
          ),
          compact(printed_with_ascriptions(parse_and_evaluate(src))),
        );
      },
    ),
    /* A deferred type argument, `Result(String, _)`: the constructors
       instantiate at the arguments supplied later, and evaluation sees
       the same type as the full application. */
    test_case(
      "Deferred type argument: constructor value",
      `Quick,
      () => {
        let result = "type Result = abs err, ok -> + Error(err) + Ok(ok) in ";
        let (ok, _) =
          evaluated_is_self_typed_ctr(
            result
            ++ "type StringResult = Result(String, _) in let r : StringResult(Int) = Ok(1) in r",
            "Ok",
          );
        check(bool, "Ok specialized through the deferral", true, ok);
        let (inline, _) =
          evaluated_is_self_typed_ctr(
            result ++ "let r : Result(String, _)(Int) = Error(\"bad\") in r",
            "Error",
          );
        check(bool, "Error specialized inline", true, inline);
      },
    ),
    test_case("Deferred type argument: case over the value", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        {|type Result(err, ok) = + Error(err) + Ok(ok) in
type StringResult = Result(String, _) in
let r : StringResult(Int) = Ok(1) in
case r
| Ok(n) => n + 1
| Error(_) => 0
end|},
      )
    ),
    test_case("Deferred type argument: chained applications", `Quick, () =>
      parse_and_evaluate_test(
        "(1, true, \"s\")",
        {|type Triple(a, b, c) = (a, b, c) in
type Step1 = Triple(Int, _, _) in
type Step2 = Step1(_, String) in
let x : Step2(Bool) = (1, true, "s") in
x|},
      )
    ),
    /* 2254/F65: recursive types and deferred applications. */
    test_case(
      "Deferred type argument: recursive alias of a deferred application",
      `Quick,
      () => {
        parse_and_evaluate_test(
          "5",
          {|type Either(a, b) = + L(a) + R(b) in
type T = Either(T(Int), _) in
let x : T(Bool) = L(L(R(5))) in
case x
| L(L(L(_))) => 0
| L(L(R(n))) => n
| L(R(n)) => n + 1
| R(_) => 1
end|},
        );
        let (specialized, _) =
          evaluated_is_self_typed_ctr(
            {|type Either(a, b) = + L(a) + R(b) in
type T = Either(T(Int), _) in
let x : T(Bool) = R(true) in x|},
            "R",
          );
        check(bool, "R specialized", true, specialized);
      },
    ),
    test_case("Deferred type argument: in a recursive occurrence", `Quick, () =>
      parse_and_evaluate_test(
        "\"a\"",
        {|type Tree(a, b) = + Leaf(a) + Node(Tree(a, _)(b), b) in
type IntTree = Tree(Int, _) in
let x : IntTree(String) = Node(Node(Leaf(1), "a"), "hi") in
case x
| Node(Node(_, s), _) => s
| Node(Leaf(_), s) => s
| Leaf(_) => ""
end|},
      )
    ),
    test_case("Explicit polymorphism with type alias", `Quick, () =>
      parse_and_evaluate_test(
        "[5, 3]",
        {|type T=String in
let map = typfun a ->typfun b -> fun f :(a ->b), as : [a] -> let bs : [b] =
  case as
    | [] => []
    | (a :: as) => f(a) :: map@<a>@<b>(f, as)
  end
in bs in

map@<T>@<Int>(fun e -> string_length(e), ["hello","bar"])|},
      )
    ),
    test_case("Multi-binder typfun with multi-arg @<>", `Quick, ()
      /* `typfun a, b -> …` declares a single value-level type-
         abstraction value with two binders (curried internally), and
         `f@<Int, Bool>` applies both type arguments in one step via a
         `TypTuple`. The example uses `pair = typfun a, b -> fun x, y
         -> (x, y)` and then `pair@<Int, Bool>(3, true)` to build a
         pair value. */
      =>
        parse_and_evaluate_test(
          "(3, true)",
          {|let pair : poly a, b -> a -> b -> (a, b) =
  typfun a, b -> fun x : a -> fun y : b -> (x, y) in
pair@<Int, Bool>(3)(true)|},
        )
      ),
    /* Regression: a recursive polymorphic `map` with parenthesized
       multi-binder polymorphism (`poly (a, b) -> …`, internal
       `TPat.Tuple`) and `typfun (a, b) -> …` must fully evaluate the
       resulting list — including any arithmetic inside the mapped
       function's body. The bug had `[1 + 1, 2 + 1, 3 + 1]` left
       unevaluated for the multi-binder form even though the curried
       form (`poly a -> poly b -> …`, two single-binder Polys)
       reduced to `[2, 3, 4]` correctly. */
    test_case(
      "Polymorphic map with multi-binder poly evaluates list arithmetic",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "[2, 3, 4]",
        {|let emptylist : poly a -> [a] = typfun a -> [] in
let map : poly (a, b) -> (a -> b, [a]) -> [b] =
  typfun (a, b) -> fun (f : (a -> b), l : [a]) ->
    case l
    | h :: t => f(h)::map@<a, b>(f, t)
    | _ => emptylist@<b>
    end in
map@<Int, Int>((fun x -> x + 1), [1, 2, 3])|},
      )
    ),
    /* Prelude `Option(a)` and `Either(a, b)` are now parameterized;
       constructor uses without explicit `@<>` rely on auto-instantiation
       with `?` for the missing type args (gradually-typed). */
    test_case(
      "Prelude Option: Some(3) evaluates without explicit type-arg",
      `Quick,
      () => {
        let (ok, _) = evaluated_is_self_typed_ctr({|Some(3)|}, "Some");
        check(
          bool,
          "Some specialized via auto-instantiation under ana=?",
          true,
          ok,
        );
      },
    ),
    test_case(
      "Prelude Either: R(true) evaluates without explicit type-arg",
      `Quick,
      () => {
        let (ok, _) = evaluated_is_self_typed_ctr({|R(true)|}, "R");
        check(
          bool,
          "R specialized via auto-instantiation under ana=?",
          true,
          ok,
        );
      },
    ),
    test_case(
      "Prelude option_map evaluates and returns a Some constructor",
      `Quick,
      () => {
        let (ok, evaluated) =
          evaluated_is_self_typed_ctr(
            {|option_map((Some(1), fun x -> x + 1))|},
            "Some",
          );
        check(
          bool,
          "option_map of Some(1) returns a Some constructor value",
          true,
          ok,
        );
        check(
          bool,
          "its value is Some(2)",
          true,
          switch (Exp.strip_wrappers(evaluated).term) {
          | Ap(
              Forward,
              { term: Constructor("Some", _), _ },
              { term: Atom(Int(n)), _ },
            ) =>
            Bigint.equal(n, Bigint.of_int(2))
          /* Any other form is not that value. */
          | _ => false
          },
        );
      },
    ),
    /* Constructors of a curried abs alias get a schema over both
       parameters (Max's "D is not found" on #2254). */
    test_case("curried abs alias constructors evaluate", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|(D(true), E("no"))|},
        {|type PResult = abs err -> abs ok -> + E(err) + D(ok) in
let x : PResult(String)(Bool) = D(true) in
let y : PResult(String)(Bool) = E("no") in
(x, y)|},
      )
    ),
    /* `pair@<b, Int>` under a binder named `b`: the type arguments are
       substituted simultaneously. */
    test_case("multi-binder type application is simultaneous", `Quick, () =>
      parse_and_evaluate_test(
        {|(true, 1)|},
        {|let pair : poly a, b -> a -> b -> (a, b) =
  typfun a, b -> fun x -> fun y -> (x, y) in
let g : poly b -> b -> (b, Int) = typfun b -> fun x -> pair@<b, Int>(x)(1) in
g@<Bool>(true)|},
      )
    ),
    /* A value of a parameterized recursive type carries the ascription
       `(rec L -> abs a -> …)(Int)`; matching on it must see through
       the family to its sum. */
    test_case("case on a parameterized recursive type", `Quick, () =>
      parse_and_evaluate_test(
        {|2|},
        {|type L(a) = + Nil + Cons(a, L(a)) in
let len : L(Int) -> Int =
  fun l -> case l | Nil => 0 | Cons(_, t) => 1 + len(t) end in
len(Cons(1, Cons(2, Nil)))|},
      )
    ),
    test_case("case on a curried recursive family", `Quick, () =>
      parse_and_evaluate_test(
        {|1|},
        {|type R = abs a -> abs b -> + Nil + Cons(a, b, R(a)(b)) in let r : R(Int)(Bool) = Cons(1, true, Nil) in case r | Nil => 0 | Cons(n, _, _) => n end|},
      )
    ),
    test_case("case on a non-uniform recursive type", `Quick, () =>
      parse_and_evaluate_test(
        {|(true, 1)|},
        {|type N(a) = + Nil + Cons(a, N((Int, a))) in
let x : N(Bool) = Cons(true, Cons((1, false), Nil)) in
case x | Cons(b, Cons((n, _), _)) => (b, n) | _ => (false, 0) end|},
      )
    ),
    /* 2254/F68: `T(Bool)` unfolds to `F(T(Int), Bool)`, a recursive
       family once more; a value ascribed it exposes the sum statics
       checked the match against, not a stuck ascription. */
    test_case(
      "case on a recursive alias of a recursive family",
      `Quick,
      () => {
        let f_rec = "type F(a, b) = + End(b) + More(a, F(a, b)) in type T = F(T(Int), _) in ";
        parse_and_evaluate_test(
          {|true|},
          f_rec
          ++ {|let x : T(Bool) = End(true) in case x | End(b) => b | More(_) => false end|},
        );
        parse_and_evaluate_test(
          {|(1, false)|},
          f_rec
          ++ {|let x : T(Bool) = More(End(1), End(false)) in case x | More(End(n), End(b)) => (n, b) | _ => (0, true) end|},
        );
        parse_and_evaluate_test(
          {|(5, true)|},
          f_rec
          ++ {|let x : T(Bool) = More(More(End(2), End(3)), End(true)) in case x | More(More(End(n), End(m)), End(b)) => (n + m, b) | _ => (0, false) end|},
        );
        parse_and_evaluate_test(
          {|3|},
          f_rec
          ++ {|let count : T(Bool) -> Int = fun x -> case x | End(_) => 1 | More(_, rest) => 1 + count(rest) end in count(More(End(1), More(End(2), End(true))))|},
        );
      },
    ),
    /* A polymorphic constructor in synthetic position runs at unknown
       type arguments. */
    test_case("synthetic-position constructors evaluate", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|(Some(3), [Some(1), None], Some(2))|},
        {|let a = Some(3) in
let b = [Some(1), None] in
let f = Some in
(a, b, f(2))|},
      )
    ),
    /* Type-level `abs a -> body` is the prefix-binder spelling
       of `type T(a) = body`. End-to-end check: declare the alias
       with the new syntax and use it through a polymorphic
       constructor — `Some(3)` should evaluate to a fully-
       specialized constructor (not stuck on a `TypAp` wrapper). */
    test_case(
      "type-level abs: type Option = abs a -> + None + Some(a)",
      `Quick,
      () => {
        let (ok, _) =
          evaluated_is_self_typed_ctr(
            {|type Option = abs a -> + None + Some(a) in
let x : Option(Int) = Some(3) in x|},
            "Some",
          );
        check(
          bool,
          "Some specialized after evaluation under abs-body alias",
          true,
          ok,
        );
      },
    ),
    test_case(
      "Parameterized Some(3) evaluates to self-typed constructor",
      `Quick,
      () => {
        let (ok, _) =
          evaluated_is_self_typed_ctr(
            {|type Option(a) = + None + Some(a) in
let x : Option(Int) = Some(3) in x|},
            "Some",
          );
        check(bool, "Some is specialized after TypAp reduction", true, ok);
      },
    ),
    test_case(
      "Nested polymorphic constructors all specialize",
      `Quick,
      () => {
        let (cons_ok, _) =
          evaluated_is_self_typed_ctr(
            {|type List(a) = + Nil + Cons(a, List(a)) in
let xs : List(Int) = Cons(0, Cons(1, Cons(2, Nil))) in xs|},
            "Cons",
          );
        check(
          bool,
          "Every Cons becomes self-typed after evaluation",
          true,
          cons_ok,
        );
        let (nil_ok, _) =
          evaluated_is_self_typed_ctr(
            {|type List(a) = + Nil + Cons(a, List(a)) in
let xs : List(Int) = Cons(0, Cons(1, Cons(2, Nil))) in xs|},
            "Nil",
          );
        check(bool, "Nil becomes self-typed after evaluation", true, nil_ok);
      },
    ),
    test_case(
      "Non-uniform recursive parameterized list evaluates and re-statics",
      `Quick,
      () => {
        /* `List(a) = + Nil + Cons(a, List((Int, a)))` is non-uniform:
           each recursive Cons sits at a different type instantiation
           (List(Int) → List((Int, Int)) → List((Int, (Int, Int))) → …).
           The evaluator must specialize each Cons's TypAp wrapper with
           the right argument, and re-statics on the result must not
           produce any marks even though the original alias is gone:
           constructor annotations carry the canonical higher-kinded
           form `TypParamAp(Rec(List, TypAbs(a, …)), arg)` so re-statics
           can unfold one step on demand. */
        let src = {|type List(a) =
  + Nil
  + Cons(a, List((Int, a))) in
let x : List(Int) = Cons(3, Cons((4, 4), Cons((5, (6, 7)), Nil))) in x|};
        let exp = AtOnce.exp(src);
        let (_info_map, elab) =
          Statics.mk(
            CoreSettings.on,
            Language.Builtins.ctx_init(Some(Int)),
            exp,
          );
        let evaluated =
          Evaluator.evaluate(~env=Language.Builtins.env_init, elab) |> fst;
        /* No stuck TypAps in the evaluated result: every TypAp wrapping
           a Constructor should have been reduced. */
        let stuck_typ_aps = ref(0);
        Test_Statics_Prelude.iter_exp(
          e =>
            switch (e.term) {
            | TypAp({ term: Constructor(_), _ }, _) => incr(stuck_typ_aps)
            /* Only an application left on a constructor is stuck. */
            | _ => ()
            },
          evaluated,
        );
        check(
          int,
          "no stuck TypAp(Constructor, _) in evaluated result",
          0,
          stuck_typ_aps^,
        );
        let (restatics_map, _) =
          Statics.mk(
            CoreSettings.on,
            Language.Builtins.ctx_init(Some(Int)),
            evaluated,
          );
        check(
          int,
          "no marks on non-uniform recursive list result",
          0,
          List.length(Test_Statics_Prelude.errors(restatics_map)),
        );
      },
    ),
    test_case(
      "Result of nested parameterized ctors re-statics without error marks",
      `Quick,
      () => {
        let src = {|type List(a) = + Nil + Cons(a, List(a)) in
let x : List(Int) = Cons(0, Cons(10, Nil)) in x|};
        let exp = AtOnce.exp(src);
        let (_info_map, elab) =
          Statics.mk(
            CoreSettings.on,
            Language.Builtins.ctx_init(Some(Int)),
            exp,
          );
        let evaluated =
          Evaluator.evaluate(~env=Language.Builtins.env_init, elab) |> fst;
        let (restatics_map, _) =
          Statics.mk(
            CoreSettings.on,
            Language.Builtins.ctx_init(Some(Int)),
            evaluated,
          );
        check(
          int,
          "re-statics of the evaluated result produces no marks",
          0,
          List.length(Test_Statics_Prelude.errors(restatics_map)),
        );
      },
    ),
    /* Test_Statics_Polymorphism pins the type this result has to agree with. */
    test_case(
      "typfun binder shadows a type alias, so the body keeps `y` (#1717)",
      `Quick,
      () =>
      evaluation_test(
        "type y = Int in typfun y -> (? : y)",
        Language.IdTagged.FreshGrammar.(
          Exp.typ_fun(
            TPat.var("y"),
            Exp.asc(Exp.empty_hole(), Typ.var("y")),
            None,
          )
        ),
        elaborate(parse_exp({|type y = Int in typfun y -> (? : y)|})),
      )
    ),
    test_case(
      "A poly binder named like an outer alias does not capture a path in its body",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "4",
        {|type T = Int in
module y = { type U = T } in
let f : poly T -> (y.U) -> Int = typfun T -> fun x -> x + 1 in
f@<Bool>(3)|},
      )
    ),
    /* Built by hand: the parser does not put an annotation inside a broken
       pattern. */
    test_case(
      "A type application reaches a broken binder's written annotation",
      `Quick,
      () => {
        open Language.IdTagged.FreshGrammar;
        let body = ty => {
          let annotated =
            Pat.asc(
              Pat.var("x"),
              Typ.sig_([Sig.sig_let(Pat.asc(Pat.var("y"), ty))]),
            );
          Exp.let_(
            Pat.multi_hole([Language.Grammar.Pat(annotated)]),
            Exp.int(2),
            Exp.int(1),
          );
        };
        /* Observe substitution before the next step discards the let. */
        let applied =
          Exp.typ_ap(
            Exp.typ_fun(TPat.var("T"), body(Typ.var("T")), None),
            Typ.int(),
          );
        check(
          dhexp_typ,
          "the annotation is specialized",
          elaborate(body(Typ.int())),
          Option.value_exn(single_step(elaborate(applied))),
        );
        evaluation_test(
          "the broken binder matches anything",
          parse_exp("1"),
          elaborate(applied),
        );
      },
    ),
    /* The closure records its parameter's type with the alias resolved
       (StaticsBase.embedded_typ), so no other `T` is left in the result. */
    test_case(
      "a result names no alias, so a binder that shadows one prints as written",
      `Quick,
      () => {
        let print = exp =>
          Haz3lcore.ExpToSegment.(
            exp_to_segment(
              ~ctx=in_scope_everywhere,
              ~settings=
                Settings.of_core(~inline=true, Language.CoreSettings.off),
              exp,
            )
          )
          |> EditingPrelude.print_seg;
        check(
          string,
          "printed",
          print(
            parse_exp({|typfun T -> (fun (x : Int) : T -> x, (? : T))|}),
          ),
          print(
            parse_and_evaluate(
              {|type T = Int in let f = fun (x : T) -> x in typfun T -> (f, (? : T))|},
            ),
          ),
        );
      },
    ),
    /* A `T` from outside must not print as the binder's. */
    test_case(
      "a renamed binder prints apart from the name it shadows",
      `Quick,
      () => {
        open Language.IdTagged.FreshGrammar;
        let settings = {
          ...
            Haz3lcore.ExpToSegment.Settings.of_core(
              ~inline=true,
              Language.CoreSettings.off,
            ),
          show_ascriptions: true,
        };
        let hole_of = name =>
          Exp.asc(
            Exp.empty_hole(),
            Language.Typ.temp(Var(name): Language.Typ.term),
          );
        let renamed = TyVar_Util.renamed("T", 1);
        check(
          string,
          "printed",
          "^^fold(typfun T1 -> (?:T, ?:T1))",
          Exp.typ_fun(
            Language.TPat.rename(renamed, TPat.var("T")),
            Exp.tuple([
              hole_of(Language.TyVar.of_written("T")),
              hole_of(renamed),
            ]),
            None,
          )
          |> Haz3lcore.ExpToSegment.exp_to_segment(
               ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
               ~settings,
             )
          |> EditingPrelude.print_seg,
        );
        let src = "type F(b) = poly a -> (b, (a, a Int)) in let g = typfun a -> fun (x : F(a)) -> x in g";
        let compact = String.filter(~f=c => !Char.equal(c, ' '));
        check(
          string,
          "the a in `a Int` still refers to the inner binder",
          compact(
            "typfun a -> fun (x:(poly a1 -> (a, (a1, a1 Int)))):(poly a1 -> (a, (a1, a1 Int))) -> x",
          ),
          compact(printed_with_ascriptions(parse_and_evaluate(src))),
        );
      },
    ),
    /* Both aliases are bound outside the result, which names each by its
       definition: printed by name, both would read `T` (#2971), and printed
       apart by number, the second `T`, Bool, was `T1`, the name of the
       String alias. */
    test_case(
      "a result names each alias bound outside it by its definition",
      `Quick,
      () =>
      check(
        string,
        "printed",
        "(fun (x:Int):Int -> x, fun (y:Bool):Bool -> y)",
        printed_with_ascriptions(
          parse_and_evaluate(
            {|type T1 = String in
type T = Int in
let f = fun (x : T) -> x in
type T = Bool in
let g = fun (y : T) -> y in
(f, g)|},
          ),
        ),
      )
    ),
    /* A constructor has the type it is cast to from there on. */
    test_case("a constructor cast to a more precise type", `Quick, () =>
      List.iter(
        [
          (
            "let eq = typfun a -> fun (x : a, y : a) -> x == y in let v = None in let x : Option(Int -> Int) = v in eq@<Option(Int -> Int)>(x, x)",
            "None == None",
          ),
          (
            "let eq = typfun a -> fun (x : a, y : a) -> x == y in let v = L(1) in let x : Either(Int, Int -> Int) = v in eq@<Either(Int, Int -> Int)>(x, x)",
            "L(1) == L(1)",
          ),
          (
            "type T = + A + B(?) in type U = + A + B(Int -> Int) in let t : T = A in let u : U = t in u == u",
            "A == A",
          ),
          (
            "type DynBox(a) = + DBox(?, a) in let mk : poly a -> (Int, a) -> DynBox(a) = DBox in let f : (Int, Bool) -> DynBox(Bool) = mk@<Bool> in let x : ? = (\"no\", true) in f(x)",
            "DBox(\"no\" : Int, true)",
          ),
          (
            "type Dyn = + D(?) in let f : Int -> Dyn = D in let x : ? = \"no\" in f(x)",
            "D(\"no\" : Int)",
          ),
          ("type Dyn = + D(?) in let f : Int -> Dyn = D in f(1)", "D(1)"),
          /* N is expected to have the type of m, which is neither of the two
             definitions, and keeps what that says. */
          (
            "type S(a) = + N + C((Int, ?)) + D(S(a)) in type T(a) = + N + C((?, Bool)) + D(T(a)) in let x : S(Int) = N in let z : T(Int) = N in let m = if true then x else z in case m :: [N] | _ :: h :: _ => let y : + N + C((Bool, Bool)) + D(?) = (h : ?) in y | _ => ? end",
            "N:(N+C(Bool,Bool)+D(?))",
          ),
        ],
        ~f=((src, value)) => {
          let printed = printed_with_ascriptions(parse_and_evaluate(src));
          let without_spaces = String.filter(~f=c => !Char.equal(c, ' '));
          check(
            string,
            src,
            without_spaces(value),
            without_spaces(printed),
          );
        },
      )
    ),
    /* Each has an Int where a Bool comes in through `?`. No mark, so the cast to
       Int fails there and not the `+`. */
    test_case("a value has the type it is taken for", `Quick, () =>
      List.iter(
        [
          "let f : poly a -> ? -> Option(a) = Some in case f@<Int>(true) | Some(n) => n + 1 | None => 0 end",
          "let f : ? -> Option(Int) = Some@<Int> in case f(true) | Some(n) => n + 1 | None => 0 end",
          "type Box = + Box(Int) in let f : ? -> Box = Box in case f(true) | Box(n) => n + 1 end",
          "type P(a) = + Pair(a, Int) in let x = Pair@<Int>(true : ?, _)(1) in case x | Pair(n, _) => n + 1 end",
          "type P = + Pair(Int, Int) in case Pair(true : ?, _)(1) | Pair(n, _) => n + 1 end",
          "let v : [?] = [0 : ?, true : ?] in case v | [0, x] => x + 1 | _ => 0 end",
          "let v : [?] = [0 : ?, true : ?] in case v | 0 :: x :: _ => x + 1 | _ => 0 end",
          "type S1 = + B(Bool) in type S2 = + B(Int) in let f : ? -> Int = fun B(x) -> x + 1 in let v : ? = (B(true) : S1) in f(v)",
          "type W = + W(Int -> Int) in let v : ? = true in case W(fun x -> x + 1) | W(f) => f(v) end",
        ],
        ~f=src => {
          check(
            int,
            src,
            0,
            List.length(Test_Statics_TypeFunctions.static_errors(src)),
          );
          check(
            string,
            src,
            "true:Int+1",
            printed_with_ascriptions(parse_and_evaluate(src))
            |> String.filter(~f=c => !Char.equal(c, ' ')),
          );
        },
      )
    ),
    /* A constructor is no tuple, so it is the entry of a tuple of one, at type
       arguments too. */
    test_case("a constructor where one label is expected", `Quick, () =>
      List.iter(
        [
          ("let x : (l=Option(Int)) = None@<Int> in x", "(l=None)"),
          ("let x : (l=Option(Int)) = Some@<Int>(3) in x", "(l=Some(3))"),
          (
            "module M = { type T(a) = + K(a) + J } in let x : (l=M.T(Int)) = J in x",
            "(l=J)",
          ),
        ],
        ~f=((src, value)) => {
          let without_spaces = String.filter(~f=c => !Char.equal(c, ' '));
          check(
            string,
            src,
            without_spaces(value),
            without_spaces(
              printed_with_ascriptions(parse_and_evaluate(src)),
            ),
          );
        },
      )
    ),
    test_case("`_=` in a tuple of a type with parameters", `Quick, () =>
      List.iter(
        [
          (
            "type P(a) = (_=a, b=Int) in let x : P(Bool) = (_=true, b=2) in x",
            "(true, b=2)",
          ),
          (
            "let f = typfun a -> fun x : a -> (_=x, _=x) in f@<Int>(3)",
            "(3, 3)",
          ),
          (
            "let f = typfun a -> fun x : a -> Some((_=x, 2)) in f@<Bool>(true)",
            "Some(true, 2)",
          ),
          /* The mark makes it a tuple. */
          (
            "let f : poly a -> a -> (_=a) = typfun a -> fun x -> (_=x) in f@<Int>(3)",
            "(_=3)",
          ),
        ],
        ~f=((src, value)) => {
          let without_spaces = String.filter(~f=c => !Char.equal(c, ' '));
          check(
            string,
            src,
            without_spaces(value),
            without_spaces(
              printed_with_ascriptions(parse_and_evaluate(src)),
            ),
          );
        },
      )
    ),
    /* By whatever name and type a constructor is called, what it holds is of the
       type it takes. */
    test_case("a constructor called by a name", `Quick, () =>
      List.iter(
        [
          (
            "let mk : poly a -> ? = Some in let v : (+ None + ?) = mk@<Int>(true) in v",
            "Some(true:Int)",
          ),
          (
            "type T = + C(Int) + N in let mk : ? = C in let v : (+ N + ?) = mk(true) in v",
            "C(true:Int)",
          ),
          (
            "type T = + C(Int) + N in let f : ? = C in let g : Bool -> (+ N + ?) = f in g(true)",
            "C(true:Int)",
          ),
          (
            "type T = + C(Int, Bool) + N in let mk : ? -> (+ N + ?) = C(1, _) in mk(2)",
            "C(1, 2:Bool)",
          ),
          (
            "type T = + C(Int) + N in let app = fun f -> f(true) in app(C)",
            "C(true:Int)",
          ),
          /* It takes none. */
          (
            "type T = + N in let f : ? = N in let g : Bool -> ? = f in g(true)",
            "(N:Bool -> ?)(true)",
          ),
          (
            "type T = + C([Int]) in let f : [?] -> ? = fun (0 :: xs) -> C(xs) in f([0, true])",
            "C([true:Int])",
          ),
          /* At a wrong number of types, marked. */
          ("type T(a) = + C(Int) in C@<Int, Bool>(true)", "C(true:Int)"),
          (
            "type T(a) = + C(Int) in let f = C@<Int, Bool> in f(true)",
            "C(true:Int)",
          ),
          (
            "let f : poly a, b -> a -> ? = (Some : ?) in f@<Int, Bool>",
            "(Some:(poly a, b -> a -> ?))@<Int, Bool>",
          ),
          /* By a pipe. */
          (
            "let x : Option(Int) = 1 |> Some in case x | Some(n) => n + 1 | None => 0 end",
            "2",
          ),
          (
            "type T = + C(Int) in let x : (+ C(Int) + D) = 1 |> C in case x | C(n) => n + 1 | D => 0 end",
            "2",
          ),
          /* It is no value of the sum yet. */
          (
            "type T = + C(Int) + N in case (C : ?) | C(_) => 1 | N => 2 | _ => 3 end",
            "3",
          ),
          /* It takes none, and matches no pattern with one. */
          (
            "type T = + N in case N(1) | N(x) => x | _ => 0 end",
            "case N(1) | N(x) => x:Int | _ => 0 end",
          ),
          /* Its cast to another type is shown. */
          ("type T = + C(Int) in (C : Int -> T)", "C"),
          ("type T = + C(Int) in (C : Int -> String)", "C:Int -> String"),
          ("type T = + C(Int) in (C : Bool -> T)", "C:Bool -> (+ C(Int))"),
          /* No value of this `poly` type as it is, so under an implicit
             `typfun`, which is not shown. */
          (
            "(Some : poly a -> Bool -> Option(Int))",
            "Some:Int -> Option(Int):Bool -> Option(Int)",
          ),
          (
            "let x : poly a -> a -> Option(a) = Some in let f : ? = x in let g : poly b -> b -> Option(b) = f in g",
            "Some",
          ),
          /* At `?` it was given a type, so this cast has failed. */
          (
            "let x : ? = Some in let f : poly b -> b -> ? = x in f",
            "Some:(poly b -> b -> ?)",
          ),
          (
            "type L = + Nil + Cons(Int, L) in let x : ? = Cons in let f : (Int, L) -> (+ Nil + Cons(Int, L)) = x in f",
            "Cons",
          ),
          /* This one takes no argument, and has no cast of its own. */
          ("type T = + N in fun x -> (N : T)", "fun x:? -> (N : (+ N))"),
          /* A function that is written is no constructor. */
          (
            "module M = { module C = fun (x : Int) -> (type T = + C(Int) in C(x)) } in M.C",
            "fun (x:Int):Int -> (C(x))",
          ),
          /* Not applied, it is shown as it is written. */
          ("type T = + C(Int) + N in let f = C in [f, C]", "[C, C]"),
          ("let f : poly a -> a -> Option(a) = Some in f", "Some"),
          /* Nor is one that waits for the rest of its argument. */
          ("type P = + Pair(Int, Int) in Pair(1, _)", "Pair(1, _)"),
          /* Its type is shown if the rest can take a label from it. */
          (
            "type P = + Pair(Int, b=Int) in Pair(1, b=_)",
            "Pair(1, b=_):(b=Int) -> (+ Pair(Int, b=Int))",
          ),
        ],
        ~f=((src, value)) => {
          let without_spaces = String.filter(~f=c => !Char.equal(c, ' '));
          check(
            string,
            src,
            without_spaces(value),
            without_spaces(
              printed_with_ascriptions(parse_and_evaluate(src)),
            ),
          );
        },
      )
    ),
    /* The value gets no labels from the one beside it, nor from the pattern, so
       the next rule is taken. */
    test_case("labels beside a value that has none", `Quick, () =>
      List.iter(
        [
          "let r1 : ? = (a=1, b=2) in let r2 : ? = (3, 4) in case [r1, r2] | (a=1, b=2) :: (a=x, b=y) :: _ => x | _ => 0 end",
          "let r1 : ? = [(a=1, b=2)] in let r2 : ? = [(3, 4)] in case [r1, r2] | [[(a=1, b=2)], [(a=x, b=y)]] => x | _ => 0 end",
          "type R = (a=Int, b=[R]) in let r1 : ? = (a=1, b=[]) in let r2 : ? = (3, []) in case [r1, r2] | [(_ : R), (a=x, b=y)] => x | _ => 0 end",
          "type R(t) = (a=t, b=[R(t)]) in let r1 : ? = (a=1, b=[]) in let r2 : ? = (3, []) in case [r1, r2] | [(_ : R(Int)), (a=x, b=y)] => x | _ => 0 end",
        ],
        ~f=src =>
        check(
          string,
          src,
          "0",
          printed_with_ascriptions(parse_and_evaluate(src)),
        )
      )
    ),
    /* The cast fails on the pair, and not on its entries. */
    test_case("a pair cast to a type with labels", `Quick, () =>
      List.iter(
        [
          (
            "let v : ? = (0, true) in let w : (a=Int, b=Bool) = v in w",
            "(0, true):(a=Int, b=Bool)",
          ),
          (
            "type R = + Mk(a=Int, b=Bool) in let f : ? = Mk in f(1, true)",
            "Mk((1, true):(a=Int, b=Bool))",
          ),
        ],
        ~f=((src, value)) =>
        check(
          string,
          src,
          value,
          printed_with_ascriptions(parse_and_evaluate(src)),
        )
      )
    ),
    test_case("a constructor that a hole in the sum stands for", `Quick, () =>
      check(
        string,
        "D(1)",
        "D(1)",
        printed_with_ascriptions(
          parse_and_evaluate(
            "type T = + N + D(Int) in let x : ? = D(1) in let y : (+ N + ?) = x in y",
          ),
        ),
      )
    ),
    /* None of these has a body to put the cast in. */
    test_case("a function cast to a recursive function type", `Quick, () =>
      List.iter(
        [
          (
            "type F(a) = a -> F(a) in let h : ? = string_of_int in let g : F(Int) = h in g(1)",
            "\"1\" : (rec F -> abs a -> a -> F(a))(Int)",
          ),
          (
            "type F = Int -> [F] in let mk = fun (x : Int, y : Int) -> [] in let h : ? = mk(1, _) in let g : F = h in g(2)",
            "[]",
          ),
          (
            "type F(a) = a -> [F(a)] in let mk = fun (x : Int, y : ?) -> [y] in let h : ? = mk(1, _) in let g : F(Int) = h in g(2)",
            "[2 : (rec F -> abs a -> a -> [F(a)])(Int)]",
          ),
        ],
        ~f=((src, value)) => {
          let without_spaces = String.filter(~f=c => !Char.equal(c, ' '));
          check(
            string,
            src,
            without_spaces(value),
            without_spaces(
              printed_with_ascriptions(parse_and_evaluate(src)),
            ),
          );
        },
      )
    ),
    /* `poly ? -> …` does not say how many types it takes, and `typfun ? -> …`
       not what it calls them. */
    test_case(
      "a type function cast to one with a hole for its types", `Quick, () =>
      List.iter(
        [
          (
            "type P(a, b) = + K(a, ?) in let id = fun (x : poly ? -> (?, Int) -> ?) -> x in let g : poly a, b -> (a, Int) -> P(a, b) = id(K) in g@<String, Bool>(\"hi\", 1)",
            "K(\"hi\", 1)",
          ),
          (
            "let f : poly ? -> ? = typfun a, b -> fun (x : a, y : b) -> x in f@<Int>(1, \"hi\")",
            "1",
          ),
          (
            "let f : poly ? -> ? = typfun a, b -> fun (x : a, y : b) -> x in f@<Int, String>(1, \"hi\")",
            "1",
          ),
          (
            "let f : poly ? -> ? = typfun a, b -> fun (x : a) -> x in let g : poly a, b -> a -> a = f in let x : ? = 1 in g@<String, Bool>(x)",
            "1 : String",
          ),
          (
            "let f : ? = typfun ? -> fun x -> x in let g : poly a -> ? -> a = f in g@<String>(1)",
            "1 : String",
          ),
          (
            "let f : ? = typfun ?, b -> fun x -> x in let g : poly b, c -> ? -> (b, c) = f in g@<Int, String>((1, 2))",
            "(1, 2 : String)",
          ),
          (
            "let f : ? = typfun ?, b -> fun x -> x in let g : poly b, c -> ? -> (b, c) = f in g",
            "typfun b, b1 -> (fun x : ? -> x) : ? -> (b, b1)",
          ),
        ],
        ~f=((src, value)) => {
          let without_spaces = String.filter(~f=c => !Char.equal(c, ' '));
          check(
            int,
            src,
            0,
            List.length(Test_Statics_TypeFunctions.static_errors(src)),
          );
          check(
            string,
            src,
            without_spaces(value),
            without_spaces(
              printed_with_ascriptions(parse_and_evaluate(src)),
            ),
          );
        },
      )
    ),
    test_case(
      "a type function cast to one of another number of types is stuck",
      `Quick,
      () => {
        let f = "let f : ? = typfun a -> fun (x : a) -> x in let g : poly a, b -> a -> b = f in ";
        let evaluated = src =>
          printed_with_ascriptions(parse_and_evaluate(f ++ src));
        /* The cast that failed is still there, so its result is no Int. */
        check(
          bool,
          evaluated("g@<Int, String>(1)"),
          true,
          String.is_substring(
            evaluated("g@<Int, String>(1)"),
            ~substring="poly a, b",
          ),
        );
      },
    ),
    /* 2254/F218. The cast is kept in the body until the type is applied:
       before, `b` could be any type. */
    test_case(
      "a value cast to a type variable is cast to what it becomes", `Quick, () =>
      List.iter(
        [
          (
            "let f : ? = typfun a -> 1 + 2 in let g : poly b -> b = f in g@<Bool>",
            "3 : Bool",
          ),
          (
            "let f : ? = typfun a -> 3 in let g : poly b -> b = f in g@<Bool>",
            "3 : Bool",
          ),
          (
            "let f : ? = typfun a -> 1 + 2 in let g : poly b -> b = f in g@<Int>",
            "3",
          ),
        ],
        ~f=((src, value)) => {
          let printed = printed_with_ascriptions(parse_and_evaluate(src));
          let without_spaces = String.filter(~f=c => !Char.equal(c, ' '));
          check(
            string,
            src,
            without_spaces(value),
            without_spaces(printed),
          );
        },
      )
    ),
    /* An ill-kinded type stands for `?`, which holds the type for its
       constructors (Typ.ill_kinded). Nothing is checked against the type it
       holds, so a result must not show that one. */
    test_case("a result prints an ill-kinded type as `?`", `Quick, () =>
      List.iter(
        [
          "type R = Option(Int, Int) in let f : Int -> R = fun x -> x in f",
          "let f : [Option(Int, Int)] -> [?] = fun x -> x in f",
          "type R = Option in let g : R -> R = fun r -> r in g",
        ],
        ~f=src => {
          let printed = printed_with_ascriptions(parse_and_evaluate(src));
          check(
            list(string),
            src ++ " prints " ++ printed,
            [],
            List.filter(["Some", "None", "Option"], ~f=name =>
              String.is_substring(printed, ~substring=name)
            ),
          );
        },
      )
    ),
    /* Elaboration makes a type name nothing binds the unknown type
       (Typ.normalize, through Ctx.lookup_alias), so no elaborated term
       holds the name for a type function variable to capture. Captured,
       each `1` below would be cast to Bool. */
    test_case(
      "an unbound type argument is not captured by a type function variable of its name",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "1",
        {|(typfun A -> typfun T -> fun y -> (y : A))@<T>@<Bool>(1)|},
      )
    ),
    test_case(
      "an unbound name in an ascription is not captured by a type function its function is substituted into",
      `Quick,
      () =>
      steps_to("1", {|let f = fun y -> (y : T) in (typfun T -> f(1))@<Bool>|})
    ),
    test_case(
      "an unbound name in a pattern annotation is not captured by a type function its function is substituted into",
      `Quick,
      () =>
      steps_to("1", {|let f = fun (y : T) -> y in (typfun T -> f(1))@<Bool>|})
    ),
    /* Regression (2254/F34): implicit polymorphic constructor instantiation
       must normalize type arguments in elaboration so local type aliases
       do not escape their TyAlias scope as unbound Var(...) references
       and fool DHExp.ty_comparable. */
    test_case(
      "implicit polymorphic constructor instantiation normalizes local type aliases for dynamic comparability",
      `Quick,
      () => {
        let check_matches_unaliased = (name, aliased_src, unaliased_src) => {
          let aliased = parse_and_evaluate(aliased_src);
          let unaliased = parse_and_evaluate(unaliased_src);
          check(
            testable_exp(~ignore_constructor_types=true, ()),
            name ++ " matches unaliased Int -> Int",
            unaliased,
            aliased,
          );
          switch (aliased.term) {
          | Atom(Bool(_)) =>
            fail(
              name
              ++ ": unexpectedly reduced to a Bool instead of staying indeterminate",
            )
          /* Only reducing to a boolean is this failure; the comparison above
             covers every other result. */
          | _ => ()
          };
        };
        check_matches_unaliased(
          "Option(MyFn)",
          {|type MyFn = Int -> Int in let x : Option(MyFn) = None in (x : ?) == (None : ?)|},
          {|let x : Option(Int -> Int) = None in (x : ?) == (None : ?)|},
        );
        check_matches_unaliased(
          "Either(MyFn, Int)",
          {|type MyFn = Int -> Int in let x : Either(MyFn, Int) = R(1) in (x : ?) == (R(1) : ?)|},
          {|let x : Either(Int -> Int, Int) = R(1) in (x : ?) == (R(1) : ?)|},
        );
        check_matches_unaliased(
          "StringResult(MyFn) partial curried alias (2254/F36)",
          {|type Result = abs err -> abs ok -> + Error(err) + Ok(ok) in type StringResult = Result(String) in type MyFn = Int -> Int in let r : StringResult(MyFn) = Error("a") in (r : ?) == (Error("a") : ?)|},
          {|type Result = abs err -> abs ok -> + Error(err) + Ok(ok) in let r : Result(String)(Int -> Int) = Error("a") in (r : ?) == (Error("a") : ?)|},
        );
        check_matches_unaliased(
          "IntEither(MyFn) partial alias (2254/F36)",
          {|type IntEither(b) = Either(Int, b) in type MyFn = Int -> Int in let x : IntEither(MyFn) = L(1) in (x : ?) == (L(1) : ?)|},
          {|let x : Either(Int, Int -> Int) = L(1) in (x : ?) == (L(1) : ?)|},
        );
        check_matches_unaliased(
          "Flip through two modules",
          {|module M1 = { type Flip(a, b) = Either(b, a) } in module M2 = { type Flip = M1.Flip } in type MyFn = Int -> Int in let x : M2.Flip(Int, MyFn) = R(1) in (x : ?) == (R(1) : ?)|},
          {|let x : Either(Int -> Int, Int) = R(1) in (x : ?) == (R(1) : ?)|},
        );
        check_matches_unaliased(
          "Flip(Int, MyFn) reordering alias (2254/F36)",
          {|type Flip(a, b) = Either(b, a) in type MyFn = Int -> Int in let x : Flip(Int, MyFn) = R(1) in (x : ?) == (R(1) : ?)|},
          {|let x : Either(Int -> Int, Int) = R(1) in (x : ?) == (R(1) : ?)|},
        );
      },
    ),
    slide_tests_pass("ADTs"),
    slide_tests_pass("Polymorphism"),
    /* Specialization names the function before it takes its environment. */
    test_case(
      "type application keeps the specialized function name",
      `Quick,
      () => {
        let result =
          parse_and_evaluate(
            "let id = typfun a -> fun (x : a) -> x in id@<Int>",
          );
        check(
          option(string),
          "specialized name",
          Some("id@<Int>"),
          Exp.get_fn_name(result),
        );
      },
    ),
    /* A typfun's environment can't mention its binder, so type application
       must not walk it: when it did, each len@<A> rewrote both captured
       lists, and this took tens of seconds (2493/F26). */
    test_case(
      "type application doesn't rewrite the typfun's environment",
      `Quick,
      () => {
        let n = QuickAndSlow.is_quick_run ? 40 : 200;
        let program =
          Printf.sprintf(
            {|
let mk : Int -> [Int] = fun k -> if k == 0 then [] else k :: mk(k - 1) in
let xs = mk(%d) in
let ys = mk(%d) in
let len : poly A -> [A] -> Int =
  typfun A -> fun l -> case l | [] => 0 | hd :: t => 1 + len@<A>(t) end in
let f = fun (u : Int) -> len@<Int>(xs) + len@<Int>(ys) + u in
f(1) + f(2) + f(3) + f(4)|},
            n,
            n,
          );
        let elaborated = elaborate(parse_exp(program));
        let (result, nodes) =
          WorkCount.nodes_built(() => evaluate(elaborated));
        check(
          dhexp_typ,
          "result",
          parse_exp(Int.to_string(8 * n + 10)),
          result,
        );
        /* About 300 nodes per element for the two lists and eight calls
           to len. Rewriting the environment builds over 850,000 at n=40. */
        let budget = 375 * n;
        check(
          bool,
          Printf.sprintf(
            "type application built %d nodes (budget %d)",
            nodes,
            budget,
          ),
          true,
          nodes > 0 && nodes <= budget,
        );
      },
    ),
    ...captured_member_law,
  ],
);
