open Test_Statics_Prelude;
open Alcotest;
open Language;

let parse_menhir_exp = (src: string): TermBase.Exp.t =>
  Haz3lcore.FastParse.parse_program(src)
  |> MenhirParser.Conversion.Exp.of_menhir_ast
  |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.mk_internal([Id.mk()]));

let static_errors = src => {
  let exp = parse_menhir_exp(src);
  statics(exp) |> errors |> List.map(~f=snd) |> List.concat;
};

/* Run the elaborator and visit every expression in the result. */
let walk_elaboration = (src, visit) => {
  let exp = parse_menhir_exp(src);
  let (_info_map, elab) =
    Statics.mk(CoreSettings.on, Language.Builtins.ctx_init(Some(Int)), exp);
  iter_exp(visit, elab);
};

let elaboration_contains = (src, predicate) => {
  let found = ref(false);
  walk_elaboration(src, e =>
    if (predicate(e)) {
      found := true;
    }
  );
  found^;
};

/* The type of each use of the constructor [name] in [src], an expression's
   or a pattern's, as shown to the user, once each. */
let types_of_constructor = (src, name): list(string) =>
  Id.Map.fold(statics(parse_exp(src)), ~init=[], ~f=(~key as _, ~data, acc) =>
    switch ((data: Info.t)) {
    | InfoExp({ user_term: { term: Constructor(c, _), _ }, syn_ty, _ })
    | InfoPat({ user_term: { term: Constructor(c, _), _ }, syn_ty, _ })
        when String.equal(c, name) => [
        QCheck_Util.show_core_typ(syn_ty),
        ...acc,
      ]
    /* Only the uses of the one constructor are sought. */
    | _ => acc
    }
  )
  |> List.dedup_and_sort(~compare=String.compare);

/* A "fallback" constructor is a `Constructor` node that appears in the
   elaboration *without* a surrounding `TypAp` wrapper. The TypAp spine
   is what records the constructor's implicit type instantiation, so a
   constructor that should be polymorphic but lacks a TypAp wrapper is
   considered a fallback. We count by walking the elaboration but
   skipping any `Constructor` directly inside a `TypAp`. */
let count_fallback_constructors = (src, name): int => {
  let count = ref(0);
  let exp = parse_menhir_exp(src);
  let (_info_map, elab) =
    Statics.mk(CoreSettings.on, Language.Builtins.ctx_init(Some(Int)), exp);
  ignore(
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          /* This constructor is wrapped, so it is not visited. */
          | TypAp({ term: Constructor(_), _ }, _) => e
          | Constructor(c, Some(Some(_))) when String.equal(c, name) =>
            incr(count);
            e;
          /* Any other form may hold an unwrapped constructor inside it. */
          | _ => continue(e)
          },
      elab,
    ),
  );
  count^;
};

let is_typ_ap_of_constructor = (name, e: TermBase.Exp.t): bool =>
  switch (e.term) {
  | TypAp({ term: Constructor(c, _), _ }, _) => String.equal(c, name)
  /* Only a type application can apply a constructor to a type. */
  | _ => false
  };

let has_mark = (expected: Mark.t, marks: list(Mark.t)): bool =>
  List.exists(~f=mark => equal_mark(mark, expected), marks);

let tests = (
  "Statics.ParameterizedTypes",
  List.map(RecursiveFamilyEquality.cases, ~f=((name, src, expected)) =>
    test_case("recursive equality: " ++ name, `Quick, () =>
      switch (static_errors(src), expected) {
      | ([], Some(_))
      | ([CompareFun(_)], None) => ()
      /* A case expects no errors or a lone `CompareFun`, so any other outcome
         is a failure. */
      | (marks, _) =>
        failf("Unexpected static errors for %s: %d", src, List.length(marks))
      }
    )
  )
  @ [
    test_case(
      "a function is found in nested families",
      `Quick,
      () => {
        let levels = 12;
        let check_leaf = (leaf, expected) => {
          let map =
            RecursiveFamilyEquality.nested(levels, leaf)
            |> parse_menhir_exp
            |> statics;
          let info =
            info_where(
              map,
              fun
              | Var("x") => true
              /* Only the variable `x` is sought. */
              | _ => false,
            );
          check(
            bool,
            leaf,
            expected,
            Typ.has_fun_up_to_aliases(info.ctx, info.syn_ty),
          );
        };
        check_leaf("Int", false);
        check_leaf("Int -> Int", true);
      },
    ),
    test_case("growing recursive record stops implicit wrapping", `Quick, () =>
      check(
        bool,
        "mismatch",
        false,
        List.is_empty(
          static_errors(
            {|type R(a) = (x=R([a])) in let r : R(Int) = 1 in r|},
          ),
        ),
      )
    ),
    test_case(
      "a scrutinee of polymorphic sum type gets a fresh instance", `Quick, () =>
      check(
        bool,
        "the pattern matches that instance",
        true,
        List.is_empty(
          static_errors(
            {|let x : poly a -> Option(a) = typfun a -> None in case x | None => 1 | _ => 0 end|},
          ),
        ),
      )
    ),
    test_case("curried recursive family is exhaustively matched", `Quick, () =>
      check(
        list(testable_issue),
        "Static Errors",
        [],
        List.map(
          ~f=ms => Marks([ms]),
          static_errors(
            {|type R = abs a -> abs b -> + Nil + Cons(a, b, R(a)(b)) in let r : R(Int)(Bool) = Cons(1, true, Nil) in case r | Nil => 0 | Cons(n, _, _) => n end|},
          ),
        ),
      )
    ),
    /* A constructor pattern on an unannotated scrutinee is used at unknown
       type arguments, as `Some` was before `Option` was parameterized. */
    test_case(
      "constructor pattern at an unknown scrutinee type",
      `Quick,
      () => {
        let marks =
          static_errors(
            {|
type Opt(a) = + No + Yes(a) in
let f = fun o -> case o | Some(n) => n | None => 0 end in
let g = fun o -> case o | Yes(n) => n | No => 0 end in
(f(Some(5)), g(Yes(5)))
|},
          );
        Alcotest.check(
          list(testable_issue),
          "Static Errors",
          [],
          List.map(~f=ms => Marks([ms]), marks),
        );
      },
    ),
    test_case(
      "applied type constructor has kind Type",
      `Quick,
      () => {
        let marks =
          static_errors(
            {|
type Option(a) = + None + Some(a) in
let x : Option(Int) = ? in x
|},
          );

        Alcotest.check(
          list(testable_issue),
          "Static Errors",
          [],
          List.map(~f=ms => Marks([ms]), marks),
        );
      },
    ),
    test_case(
      "wrong parameterized constructor payload is rejected",
      `Quick,
      () => {
        let marks =
          static_errors(
            {|
type Option(a) = + None + Some(a) in
let x : Option(Int) = Some(true) in x
|},
          );

        check(bool, "payload mismatch", true, !List.is_empty(marks));
      },
    ),
    test_case(
      "recursive List(Int) constructor payload checks",
      `Quick,
      () => {
        let marks =
          static_errors(
            {|
type List(a) = + Nil + Cons(a, List(a)) in
let xs : List(Int) = Cons((1, Nil)) in xs
|},
          );

        Alcotest.check(
          list(testable_issue),
          "Static Errors",
          [],
          List.map(~f=ms => Marks([ms]), marks),
        );
      },
    ),
    test_case(
      "kind mismatch is reported only at the offending node",
      `Quick,
      () => {
        /* `List` appears unapplied inside `Cons(Int, List)`. The
           `Type -> Type` kind mismatch should mark only the `List`
           reference; ancestor nodes (the surrounding `Sum`, `Prod`,
           etc.) shouldn't accumulate the same mark. */
        let marks =
          static_errors({|
type List(a) = + Nil + Cons(Int, List) in ?
|});
        let kind_mismatch_count =
          List.length(
            List.filter(
              ~f=
                fun
                | Mark.TypKindMismatch(_) => true
                /* Only kind mismatch marks are counted. */
                | _ => false,
              marks,
            ),
          );
        check(int, "exactly one TypKindMismatch", 1, kind_mismatch_count);
      },
    ),
    test_case(
      "non-uniform recursive parameterized type checks",
      `Quick,
      () => {
        /* `List(a) = + Nil + Cons(a, List((Int, a)))` is non-uniform:
           the recursive occurrence of `List` is applied to a *different*
           type (`(Int, a)`) than the outer parameter `a`. Each `Cons` in
           the example below sits at a different type instantiation, so
           every nested constructor needs its own `TypAp(Cons, …)` wrap
           with the correct argument:
             - outermost Cons :: `Int -> List((Int, Int)) -> List(Int)`
             - middle Cons    :: `(Int, Int) -> List((Int, (Int, Int))) -> List((Int, Int))`
             - inner Cons     :: `(Int, (Int, Int)) -> List((Int, (Int, (Int, Int)))) -> List((Int, (Int, Int)))`
             - innermost Nil  :: at `List((Int, (Int, (Int, Int))))` */
        let src = {|
type List(a) =
  + Nil
  + Cons(a, List((Int, a))) in
let x : List(Int) = Cons(3, Cons((4, 4), Cons((5, (6, 7)), Nil))) in x
|};
        Alcotest.check(
          list(testable_issue),
          "no static errors",
          [],
          List.map(~f=ms => Marks([ms]), static_errors(src)),
        );
      },
    ),
    test_case(
      "non-uniform recursive type wraps every constructor in TypAp",
      `Quick,
      () => {
        let src = {|
type List(a) =
  + Nil
  + Cons(a, List((Int, a))) in
let x : List(Int) = Cons(3, Cons((4, 4), Cons((5, (6, 7)), Nil))) in x
|};
        check(
          int,
          "no Cons should fall back to the type-ascribed form",
          0,
          count_fallback_constructors(src, "Cons"),
        );
        check(
          int,
          "no Nil should fall back to the type-ascribed form",
          0,
          count_fallback_constructors(src, "Nil"),
        );
        let typ_ap_cons_count = ref(0);
        let typ_ap_nil_count = ref(0);
        walk_elaboration(src, e =>
          switch (e.term) {
          | TypAp({ term: Constructor("Cons", _), _ }, _) =>
            incr(typ_ap_cons_count)
          | TypAp({ term: Constructor("Nil", _), _ }, _) =>
            incr(typ_ap_nil_count)
          /* Only applications of `Cons` and `Nil` are counted. */
          | _ => ()
          }
        );
        check(
          int,
          "all three Cons constructors are wrapped in TypAp",
          3,
          typ_ap_cons_count^,
        );
        check(int, "Nil is wrapped in TypAp", 1, typ_ap_nil_count^);
      },
    ),
    test_case(
      "non-uniform List.Cons reports Type -> Type kind error when unapplied",
      `Quick,
      () => {
        /* Sanity: the kind of `List` is `Type -> Type` even when the
           payload nests it non-uniformly. */
        let marks =
          static_errors(
            {|
type List(a) =
  + Nil
  + Cons(a, List((Int, a))) in
let x : List = ? in x
|},
          );
        check(
          bool,
          "kind mismatch on unapplied List",
          true,
          has_mark(
            Mark.TypKindMismatch({
              expected: TypKind.Type,
              actual: TypKind.Arrow([TypKind.Type], TypKind.Type),
            }),
            marks,
          ),
        );
      },
    ),
    test_case("elaboration wraps Some in TypAp for Option(Int)", `Quick, () => {
      check(
        bool,
        "TypAp(Some, ...) appears in elab",
        true,
        elaboration_contains(
          {|
type Option(a) = + None + Some(a) in
let x : Option(Int) = Some(3) in x
|},
          is_typ_ap_of_constructor("Some"),
        ),
      )
    }),
    test_case("elaboration wraps recursive Cons/Nil in TypAp", `Quick, () => {
      check(
        bool,
        "TypAp(Cons, ...) appears in elab",
        true,
        elaboration_contains(
          {|
type List(a) = + Nil + Cons(a, List(a)) in
let xs : List(Int) = Cons((1, Nil)) in xs
|},
          is_typ_ap_of_constructor("Cons"),
        ),
      )
    }),
    test_case(
      "elaboration wraps every nested Cons/Nil, not just the outermost",
      `Quick,
      () => {
        let src = {|
type List(a) = + Nil + Cons(a, List(a)) in
let xs : List(Int) = Cons(0, Cons(1, Cons(2, Nil))) in xs
|};
        check(
          int,
          "no Cons should fall back to the type-ascribed form",
          0,
          count_fallback_constructors(src, "Cons"),
        );
        check(
          int,
          "no Nil should fall back to the type-ascribed form",
          0,
          count_fallback_constructors(src, "Nil"),
        );
        /* Verify there are actually multiple TypAp(Cons, Int) wrappers in
           the elaboration — the fallback count being 0 could be vacuous
           if no constructors existed at all. */
        let count_typ_ap_cons = ref(0);
        walk_elaboration(src, e =>
          switch (e.term) {
          | TypAp({ term: Constructor("Cons", _), _ }, _) =>
            incr(count_typ_ap_cons)
          /* Only applications of `Cons` are counted. */
          | _ => ()
          }
        );
        check(
          int,
          "three Cons constructors are each wrapped in TypAp",
          3,
          count_typ_ap_cons^,
        );
      },
    ),
    test_case(
      "elaboration wraps constructor via Type-kinded alias", `Quick, () => {
      check(
        bool,
        "TypAp(Some, ...) appears via IntOption alias",
        true,
        elaboration_contains(
          {|
type Option(a) = + None + Some(a) in
type IntOption = Option(Int) in
let x : IntOption = Some(3) in x
|},
          is_typ_ap_of_constructor("Some"),
        ),
      )
    }),
    test_case(
      "non-constructor type application rejected",
      `Quick,
      () => {
        let marks = static_errors({|let x : Int(Bool) = ? in x|});

        check(
          bool,
          "apply non-arrow kind",
          true,
          has_mark(Mark.TypParamApplyNonArrowKind(TypKind.Type), marks),
        );
      },
    ),
    test_case("multi-parameter Either(Int, Bool) is well-kinded", `Quick, () => {
      Alcotest.check(
        list(testable_issue),
        "no static errors",
        [],
        static_errors(
          {|
type Either(a, b) = + A(a) + B(b) in
let x : Either(Int, Bool) = A(3) in x
|},
        )
        |> List.map(~f=ms => Marks([ms])),
      )
    }),
    test_case(
      "Either(Int) reports arity mismatch (expected 2, got 1)",
      `Quick,
      () => {
        let marks =
          static_errors(
            {|
type Either(a, b) = + A(a) + B(b) in
let x : Either(Int) = A(3) in x
|},
          );
        check(
          bool,
          "Either applied to 1 argument is rejected with arity mismatch",
          true,
          List.exists(
            ~f=
              fun
              | Mark.TypParamApplyArityMismatch({ expected: 2, actual: 1, _ }) =>
                true
              /* Only an arity mismatch with these counts satisfies this. */
              | _ => false,
            marks,
          ),
        );
      },
    ),
    /* Each type of the chain mentions the one before it twice, so the last,
       written out, holds every definition over and over. Its size doubles
       with each type; looking for the names free in it again at each of its
       binders made the time grow by the square of that (a regression makes
       this test take minutes). */
    test_case(
      "a match on the last of a chain of recursive types is checked in time",
      `Quick,
      () => {
        let count = 12;
        let last = count - 1;
        let prev = last - 1;
        let program = (~params, ~args, ~at) => {
          let def = i => {
            let before =
              i == 0
                ? ""
                : Printf.sprintf(", A%d%s, A%d%s", i - 1, args, i - 1, args);
            Printf.sprintf(
              "type A%d%s = + X%d(A%d%s%s) + E%d in ",
              i,
              params,
              i,
              i,
              args,
              before,
              i,
            );
          };
          String.concat(List.init(count, ~f=def))
          ++ Printf.sprintf(
               "let x : A%d%s = X%d(E%d, E%d, E%d) in case x | X%d(_, b, _) => b | E%d => E%d end",
               last,
               at,
               last,
               last,
               prev,
               prev,
               last,
               last,
               prev,
             );
        };
        let checks = src =>
          check(
            int,
            src,
            0,
            List.length(errors(statics_unchecked(parse_menhir_exp(src)))),
          );
        checks(program(~params="", ~args="", ~at=""));
        checks(program(~params="(k)", ~args="(k)", ~at="(Int)"));
      },
    ),
    test_case(
      "a module's ill-kinded type still has its constructors",
      `Quick,
      () => {
        let m = "module M = { type Res(a, b) = + Fail(a) + Done(b) } in ";
        /* The names marked as no constructor, and how many other errors. */
        let errors = src =>
          List.partition_map(static_errors(m ++ src), ~f=mark =>
            switch (mark) {
            | Mark.FreeConstructor(name) => Either.First(name)
            /* Any other error is counted. */
            | _ => Either.Second()
            }
          )
          |> (((free, others)) => (free, List.length(others)));
        let shows = (expected, src) =>
          check(pair(list(string), int), src, expected, errors(src));
        let once = shows(([], 1));
        once("let x : M.Res(Int) = Done(3) in x");
        once("let x : M.Res = Done(3) in x");
        once("let x : (M.Res(Int), Int) = (Done(3), 4) in x");
        once("let f : Int -> M.Res(Int) = fun n -> Done(n) in f");
        once("type T = M.Res(Int) in let x : T = Done(3) in x");
        once(
          "let f : poly t -> t -> M.Res(t) = typfun t -> fun z -> Done(z) in f",
        );
        once("(Done(3) : M.Res(Int))");
        /* In a signature, the module's item is checked against it. */
        once(
          "module N : { let x : M.Res(Int) } = { let x = Done(3) } in N.x",
        );
        once(
          "let n : { let x : M.Res(Int); let i : a -> a } = { let x = Done(3); let i = fun y -> y } in n",
        );
        once(
          "let n : { type F(b) = + N + C(b); let x : F(Int, Int) } = { type F(b) = + N + C(b); let x = C(3) } in n",
        );
        once(
          "fun r : M.Res(Int) -> case r | Done(x) => x | Fail(_) => 0 end",
        );
        /* It is still consistent with any type. */
        once("let x : M.Res(Int) = 3 in x");
        /* A name the type does not declare is unknown all the same. */
        shows((["Dnoe"], 1), "let x : M.Res(Int) = Dnoe(3) in x");
        shows((["Done"], 0), "let x : ? = Done(3) in x");
        /* `R(a, a)` holds `R(?)`, which is `R(a, a)` once more. */
        shows(
          (["Foo"], 1),
          "type R(a) = R(a, a) in let x : R(Int) = Foo(1) in x",
        );
      },
    ),
    test_case(
      "Either((Int, Bool)) reports arity mismatch, not partial application",
      `Quick,
      () => {
        /* The user's parens make `(Int, Bool)` a *single* tuple argument,
           but Either expects two type arguments. The error should clearly
           say "expected 2, got 1" — not the curried-application kind
           mismatch "Expected Type, found Type -> Type". */
        let marks =
          static_errors(
            {|
type Either(a, b) = + A(a) + B(b) in
let x : Either((Int, Bool)) = A(0) in x
|},
          );
        check(
          bool,
          "single-tuple-arg application is an arity mismatch",
          true,
          List.exists(
            ~f=
              fun
              | Mark.TypParamApplyArityMismatch({ expected: 2, actual: 1, _ }) =>
                true
              /* Only an arity mismatch with these counts satisfies this. */
              | _ => false,
            marks,
          ),
        );
        /* And specifically, no `TypKindMismatch` should be emitted on
           this node — the arity error fully explains the problem. */
        check(
          bool,
          "no spurious kind mismatch from currying",
          false,
          List.exists(
            ~f=
              fun
              | Mark.TypKindMismatch(_) => true
              /* Only a kind mismatch is ruled out here. */
              | _ => false,
            marks,
          ),
        );
      },
    ),
    test_case(
      "List(Int, Bool) is rejected as wrong arity, not as a list of pairs",
      `Quick,
      () => {
        let marks =
          static_errors(
            {|
type List(a) = + Nil + Cons(a, List(a)) in
let x : List(Int, Bool) = ? in x
|},
          );
        let arity_marks =
          List.filter(
            ~f=
              fun
              | Mark.TypParamApplyArityMismatch(_) => true
              /* Only arity mismatch marks are collected. */
              | _ => false,
            marks,
          );
        check(
          int,
          "List(Int, Bool) reports an arity mismatch (List takes 1 arg)",
          1,
          List.length(arity_marks),
        );
      },
    ),
    test_case(
      "List((Int, Bool)) — extra parens — is a list of pairs", `Quick, () => {
      /* The user can disambiguate: `List((Int, Bool))` is a single-arg
         type application whose argument is the `Prod[Int, Bool]`
         tuple, i.e. a list of pairs. This should type-check cleanly. */
      Alcotest.check(
        list(testable_issue),
        "no static errors",
        [],
        static_errors(
          {|
type List(a) = + Nil + Cons(a, List(a)) in
let x : List((Int, Bool)) = Nil in x
|},
        )
        |> List.map(~f=ms => Marks([ms])),
      )
    }),
    test_case(
      "Free variables nested inside a TypParamAp callee are all reported",
      `Quick,
      () => {
        /* The callee position can hold a compound form like
           `A(B)(a)` (parsed as `TypParamAp(TypParamAp(A, B), a)`). All
           unbound names — A and B in this example — should be marked
           as free type variables, and every nested node should have
           its own info entry (so cursor lookups don't fall through to
           "Whitespace or comment"). */
        let marks =
          static_errors({|
type List(a) = + Nil + Cons(a, A(B)(a)) in ?
|});
        let unbound_names =
          List.filter_map(
            ~f=
              fun
              | Mark.TypFreeTypeVariable(n) => Some(n)
              /* Only free type variable marks name a variable. */
              | _ => None,
            marks,
          );
        check(
          bool,
          "A is reported as free",
          true,
          List.mem(unbound_names, "A", ~equal=String.equal),
        );
        check(
          bool,
          "B is reported as free",
          true,
          List.mem(unbound_names, "B", ~equal=String.equal),
        );
      },
    ),
    test_case(
      "Free variable in TypParamAp callee position is reported",
      `Quick,
      () => {
        /* Writing `L(a)` where `L` is not bound should mark `L` as a
           free type variable, not silently give it kind `Type`. The
           callee position of a type parameter application bypasses
           the ordinary `(TypeExpected, Var(_))` status check, so we
           need to report unbound names there explicitly. The callee's
           kind is `Unknown` (not assumed `Type`), so the surrounding
           `TypParamAp` doesn't pile a spurious "cannot apply" or
           arity-mismatch mark on top of the free-variable error. */
        let marks =
          static_errors({|
type List(a) = + Nil + Cons(a, L(a)) in ?
|});
        check(
          bool,
          "L is reported as a free type variable",
          true,
          List.exists(
            ~f=
              fun
              | Mark.TypFreeTypeVariable("L") => true
              /* Only the mark that says `L` is free counts. */
              | _ => false,
            marks,
          ),
        );
        check(
          bool,
          "no spurious cannot-apply mark on the surrounding TypParamAp",
          false,
          List.exists(
            ~f=
              fun
              | Mark.TypParamApplyNonArrowKind(_)
              | Mark.TypParamApplyArityMismatch(_) => true
              /* Only the two cannot-apply marks are ruled out here. */
              | _ => false,
            marks,
          ),
        );
      },
    ),
    test_case(
      "Multi-param Either elaborates to a constructor applied to both arguments",
      `Quick,
      () => {
        /* Declare `Either(a, b)`, build a value at
           `Either(Int, Bool)`, and check that the elaboration wraps the
           constructor in a `TypAp` that consumes the entire argument
           tuple at once via a `TypTuple` payload. */
        let src = {|
type Either(a, b) = + A(a) + B(b) in
let x : Either(Int, Bool) = A(3) in x
|};
        let typ_ap_with_tuple = ref(0);
        walk_elaboration(src, e =>
          switch (e.term) {
          | TypAp({ term: Constructor("A", _), _ }, ty) =>
            switch (Language.Typ.written_term(ty)) {
            | TypTuple([a, b]) =>
              switch (
                Language.Typ.written_term(a),
                Language.Typ.written_term(b),
              ) {
              | (Atom(Int), Atom(Bool)) => incr(typ_ap_with_tuple)
              | _ => ()
              }
            | _ => ()
            }
          /* Only `A` applied to `Int` and `Bool`, in order, is counted. */
          | _ => ()
          }
        );
        check(
          int,
          "A is wrapped in TypAp(_, TypTuple([Int, Bool]))",
          1,
          typ_ap_with_tuple^,
        );
      },
    ),
    test_case(
      "Multi-binder poly parses as a single Poly with TPat.Tuple binder",
      `Quick,
      () => {
        /* `poly a, b -> ...` should be a SINGLE `Poly` whose binder is
           a `TPat.Tuple([a, b])` — not a curried chain `Poly(a, Poly(b,
           …))`. Explicit nesting (`poly a -> poly b -> …`) remains
           structurally distinct as a chain. */
        let src = {|
let pair : poly a, b -> a -> b -> (a, b) =
  typfun a, b -> fun x : a -> fun y : b -> (x, y) in pair
|};
        let exp =
          Haz3lcore.Parser.to_term(src, ~root=Exp) |> Option.value_exn;
        /* Search the whole AST, including every type in it, for the user's
           `poly a, b -> …` annotation and `typfun a, b -> …` value. Both
           should have a single `Poly`/`TypFun` node whose binder is a
           `TPat.Tuple([_, _])`, not a chain of two `Poly`/`TypFun`s. */
        let poly_tuple_binders = ref(0);
        let abs_tuple_binders = ref(0);
        let nested_poly = ref(0);
        let nested_abs = ref(0);
        ignore(
          Exp.map_term(
            ~f_typ=
              (continue, t) => {
                switch (Typ.written_term(t)) {
                | Poly({ term: Tuple([_, _]), _ }, _) =>
                  incr(poly_tuple_binders)
                /* Only a `Poly` with a pair of binders is counted. */
                | _ => ()
                };
                switch (Typ.written_term(t)) {
                | Poly(_, body) =>
                  switch (Language.Typ.written_term(body)) {
                  | Poly(_) => incr(nested_poly)
                  | _ => ()
                  }
                /* Only a `Poly` directly under another makes a chain. */
                | _ => ()
                };
                continue(t);
              },
            ~f_exp=
              (continue, e) => {
                switch (e.term) {
                | TypFun({ term: Tuple([_, _]), _ }, _, _) =>
                  incr(abs_tuple_binders)
                /* Only a `TypFun` with a pair of binders is counted. */
                | _ => ()
                };
                switch (e.term) {
                | TypFun(_, { term: TypFun(_), _ }, _) => incr(nested_abs)
                /* Only a `TypFun` directly under another makes a chain. */
                | _ => ()
                };
                continue(e);
              },
            exp,
          ),
        );
        check(
          int,
          "exactly one Poly with a TPat.Tuple binder",
          1,
          poly_tuple_binders^,
        );
        check(
          int,
          "no curried Poly chains for the multi-binder form",
          0,
          nested_poly^,
        );
        check(
          int,
          "exactly one TypFun with a TPat.Tuple binder",
          1,
          abs_tuple_binders^,
        );
        check(
          int,
          "no curried TypFun chains for the multi-binder form",
          0,
          nested_abs^,
        );
      },
    ),
    test_case(
      "a signature's type item is a type declaration",
      `Quick,
      () => {
        let mark = testable(Mark.pp, equal_mark);
        let marks = (expected, items) => {
          let src = "let x : { " ++ items ++ "; let v : Int } = ? in x";
          check(list(mark), src, expected, static_errors(src));
        };
        marks([], "type T(a) = (a, a)");
        marks([], "type (T(a)) = [a]");
        marks([], "type F = abs a -> [a]");
        /* Its parameters and definition are checked as any other's are. */
        let duplicate: Mark.t =
          DuplicateVar("a", Unknown(Internal) |> Typ.temp);
        marks([duplicate, duplicate], "type T(a, a) = a");
        marks(
          [
            TypParamApplyArityMismatch({
              callee: Var(TyVar.of_written("Option")) |> Typ.temp,
              callee_kind: Arrow([Type], Type),
              expected: 1,
              actual: 2,
            }),
          ],
          "type T(a) = Option(a, a)",
        );
      },
    ),
    test_case(
      "T(a) form is rejected as a poly binder",
      `Quick,
      () => {
        /* `poly A(a) -> ...` writes a `Param` tpat (`A(a)`) in a
           binder position. Only type-alias *heads* (`type A(a) = ...`)
           accept the parameter-list form; binders should reject it
           with `TPatParamNotAtAliasHead`. */
        let marks = static_errors({|
let f : poly A(a) -> Int = ? in f
|});
        check(
          bool,
          "poly A(a) -> reports TPatParamNotAtAliasHead on the binder",
          true,
          List.exists(
            ~f=
              fun
              | Mark.TPatParamNotAtAliasHead("A") => true
              /* Only the mark on the binder `A` satisfies the check. */
              | _ => false,
            marks,
          ),
        );
      },
    ),
    test_case(
      "T(a) form is rejected as a typfun binder",
      `Quick,
      () => {
        let marks = static_errors({|
let f = typfun A(a) -> ? in f
|});
        check(
          bool,
          "typfun A(a) -> reports TPatParamNotAtAliasHead on the binder",
          true,
          List.exists(
            ~f=
              fun
              | Mark.TPatParamNotAtAliasHead("A") => true
              /* Only the mark on the binder `A` satisfies the check. */
              | _ => false,
            marks,
          ),
        );
      },
    ),
    test_case(
      "T(a) form is rejected nested inside a type-alias head",
      `Quick,
      () => {
        /* The outermost tpat of a type alias may be `T(a, b)`, but
           `T(B(a)) = …` nests another `Param` *inside* the head — the
           inner `B(a)` is not at an alias head and should be flagged
           as `TPatParamNotAtAliasHead`. The outer `T(_)` itself
           remains valid. */
        let marks = static_errors({|
type T(B(a)) = a in ?
|});
        check(
          bool,
          "inner B(a) reports TPatParamNotAtAliasHead",
          true,
          List.exists(
            ~f=
              fun
              | Mark.TPatParamNotAtAliasHead("B") => true
              /* Only the mark on the binder `B` satisfies the check. */
              | _ => false,
            marks,
          ),
        );
      },
    ),
    test_case(
      "Parenthesized binder list `poly (a, b) -> ...` is accepted",
      `Quick,
      () => {
        /* Optional parens around the comma-separated binder list are
           supported and parse to the same `Poly(TPat.Tuple([a, b]),
           …)` shape as the bare comma form. */
        Alcotest.check(
          list(testable_issue),
          "no static errors on poly (a, b) -> ...",
          [],
          static_errors({|
let f : poly (a, b) -> a -> b -> Int = ? in f
|})
          |> List.map(~f=ms => Marks([ms])),
        );
        Alcotest.check(
          list(testable_issue),
          "no static errors on typfun (a, b) -> ...",
          [],
          static_errors({|
let g = typfun (a, b) -> ? in g
|})
          |> List.map(~f=ms => Marks([ms])),
        );
        /* And the recursive map example with parenthesized binders
           round-trips correctly through the dynamics too: a single-
           binder parens form `(a)` collapses to a bare tpat. */
        Alcotest.check(
          list(testable_issue),
          "no static errors on parenthesized single-binder",
          [],
          static_errors({|
let h = typfun (a) -> ? in h
|})
          |> List.map(~f=ms => Marks([ms])),
        );
      },
    ),
    test_case(
      "Top-level type alias T(a, b) is still accepted",
      `Quick,
      () => {
        /* Sanity check: a well-formed parameterized type alias
           (`type T(a, b) = …`) has no `TPatParamNotAtAliasHead`
           mark on its head. */
        let marks = static_errors({|
type T(a, b) = (a, b) in ?
|});
        check(
          bool,
          "no TPatParamNotAtAliasHead on the alias head",
          false,
          List.exists(
            ~f=
              fun
              | Mark.TPatParamNotAtAliasHead(_) => true
              /* Only the alias-head mark is ruled out here. */
              | _ => false,
            marks,
          ),
        );
      },
    ),
    test_case(
      "Recursive map@<a, b> specializes both binders in one statics step",
      `Quick,
      () => {
      /* The user's example: a recursive `map` declared with the
         multi-binder `poly a, b -> ...` annotation. The recursive
         call `map@<a, b>(tl, f)` must specialize BOTH binders in a
         single `TypAp` step; otherwise a residual `poly b -> …`
         leaks out and the subsequent ordinary application
         `(tl, f)` would fail with an arrow-vs-poly mismatch. */
      Alcotest.check(
        list(testable_issue),
        "no static errors on the recursive multi-binder map",
        [],
        static_errors(
          {|
let map : poly a, b -> ([a], a -> b) -> [b] =
  typfun a, b -> fun (xs, f) ->
    case xs
    | [] => []
    | hd::tl => f(hd)::map@<a, b>(tl, f)
    end in
map@<Int, Int>([1, 2, 3], fun x -> x * 2)
|},
        )
        |> List.map(~f=ms => Marks([ms])),
      )
    }),
    /* Type-level type function as the body of a type alias.
       `type T = abs a -> body` is the prefix-binder form of
       `type T(a) = body` and should produce the same kind /
       elaboration shape: `T` has kind `Type -> Type` and
       `T(Int)` normalizes through the existing higher-kinded
       reduction. */
    test_case(
      "type T = abs a -> body parses + checks like type T(a) = body",
      `Quick,
      () => {
      Alcotest.check(
        list(testable_issue),
        "no static errors on type-level abs alias body",
        [],
        static_errors(
          {|
type Option = abs a -> + None + Some(a) in
let x : Option(Int) = Some(3) in x
|},
        )
        |> List.map(~f=ms => Marks([ms])),
      )
    }),
    test_case(
      "type-level multi-binder abs: type Either = abs a, b -> ...", `Quick, () => {
      Alcotest.check(
        list(testable_issue),
        "no static errors on type-level multi-binder abs",
        [],
        static_errors(
          {|
type Either = abs a, b -> + Left(a) + Right(b) in
let x : Either(Int, Bool) = Right(true) in x
|},
        )
        |> List.map(~f=ms => Marks([ms])),
      )
    }),
    /* Curried `abs a -> abs b -> body` keeps each unary
       `TypAbs` distinct: the alias has the *curried* kind
       `Type -> Type -> kind(body)` (rather than the tuple-arrow
       `(Type, Type) -> Type` of the multi-binder form
       `abs a, b -> body`). Applying it one argument at a time
       must succeed at every prefix:
         T(String) :: Type -> Type
         T(String)(Exp) :: Type
       The previous implementation aggressively flattened the
       curried chain into a multi-binder `TypAbs(Tuple([a, b]), body)`,
       which gave `T` kind `(Type, Type) -> Type` and rejected the
       partial application `T(String)` as an arity error. */
    test_case(
      "type-level curried abs: type T = abs a -> abs b -> ...", `Quick, () => {
      Alcotest.check(
        list(testable_issue),
        "no static errors on curried abs and curried application",
        [],
        static_errors(
          {|
type PResult = abs err -> abs ok -> + Error(err) + Ok(ok) in
type R = PResult(String)(Bool) in
let x : R = Ok(true) in x
|},
        )
        |> List.map(~f=ms => Marks([ms])),
      )
    }),
    /* Regression: applying a multi-binder type abstraction
       `e@<Int>` (one arg) when its `Poly` expects two reports a
       focused error on the *type application* with result type
       `Unknown(Internal)`, not a leaked free-variable type body.

       Before the fix, `Statics.TypAp` silently returned the body
       unchanged (with the binders' names still free), so e.g.
       `B@<Int>` for `B : poly a, b -> b -> Either(a, b)` had
       result type `b -> Either(a, b)` with `b` free, and the
       surrounding `(0)` reported a meaningless `Int inconsistent
       with expected type b`. */
    test_case(
      "TypAp arity mismatch marks the @<...> and gives Unknown result",
      `Quick,
      () => {
        let marks =
          static_errors(
            {|
type MyEither(a, b) = + A(a) + B(b) in
B@<Int>(0)
|},
          );
        Alcotest.check(
          int,
          "exactly one TypFunApplyArityMismatch on the program",
          1,
          List.count(
            ~f=
              (m: Mark.t) =>
                switch (m) {
                | TypFunApplyArityMismatch({ expected: 2, actual: 1 }) => true
                /* Only an arity mismatch with these counts satisfies this. */
                | _ => false
                },
            marks,
          ),
        );
        Alcotest.check(
          bool,
          "no ExpectationMismatch on the value argument",
          false,
          List.exists(
            ~f=
              (m: Mark.t) =>
                switch (m) {
                | ExpectationMismatch(_) => true
                /* Only an expectation mismatch is ruled out here. */
                | _ => false
                },
            marks,
          ),
        );
      },
    ),
    /* Regression: the result type stored on a parameterized
       constructor's polymorphic schema is the alias name applied to
       its parameters in *one* `TypParamAp(name, TypTuple([a, b]))`
       step — not a curried chain `TypParamAp(TypParamAp(name, a),
       b)`. The context inspector renders the curried shape as
       `Either(a)(b)` and the uncurried shape as `Either(a, b)`. */
    test_case(
      "parameterized constructor result type is uncurried",
      `Quick,
      () => {
        let src = {|
type MyEither(a, b) = + A(a) + B(b) in
A
|};
        let exp = parse_menhir_exp(src);
        let (info_map, _elab) =
          Statics.mk(
            CoreSettings.on,
            Language.Builtins.ctx_init(Some(Int)),
            exp,
          );
        let ctr_schema = ref(None);
        Id.Map.iter(info_map, ~f=info =>
          if (Option.is_none(ctr_schema^)) {
            switch (info) {
            | Info.InfoExp({ ctx, _ }) =>
              switch (Ctx.lookup_ctr(ctx, "A")) {
              | Some({ typ, _ }) => ctr_schema := Some(typ)
              | None => ()
              }
            /* An expression's context holds the constructor, so no other info
               is needed. */
            | _ => ()
            };
          }
        );
        switch (ctr_schema^) {
        | None => Alcotest.fail("constructor A not found in ctx")
        | Some(t) =>
          /* Schema shape: `Poly(Tuple([a, b]), Arrow(a, result_type))`.
             Result type = the rightmost component of the arrow. */
          let result =
            switch (Typ.written_term(t)) {
            | Poly(_, body) =>
              switch (Typ.written_term(body)) {
              | Arrow(_, out) => out
              /* A constructor without an argument has the result type as its
                 whole body. */
              | _ => body
              }
            /* Without a `Poly` the whole type is inspected, and the shape check
               below still applies. */
            | _ => t
            };
          switch (Typ.written_term(result)) {
          | TypParamAp(callee, arg) =>
            switch (Typ.written_term(callee), Typ.written_term(arg)) {
            | (Var(_), TypTuple(args)) =>
              Alcotest.check(
                int,
                "result type's TypTuple holds both args",
                2,
                List.length(args),
              )
            /* A curried callee is the regression under test, whatever its
               argument. */
            | (TypParamAp(_, _), _) =>
              Alcotest.fail(
                "result type is curried (TypParamAp(TypParamAp(_, _), _)) "
                ++ "instead of uncurried (TypParamAp(_, TypTuple([_, _])))",
              )
            /* Any other callee and argument pair is not the uncurried form. */
            | _ =>
              Alcotest.fail("result type's TypParamAp arg is not a TypTuple")
            }
          /* The constructor must build an application, so any other type is a
             failure. */
          | _ => Alcotest.fail("result type is not a TypParamAp")
          };
        };
      },
    ),
    /* Regression: a multi-parameter type alias is stored as a single
       `TypAbs(TPat.Tuple([a, b, …]), body)` — *not* a curried
       `TypAbs(a, TypAbs(b, body))` chain. The context inspector
       displays the stored alias type, so a curried form would render
       as `abs a -> (abs b -> body)` instead of the expected
       `abs a, b -> body`.

       Walks the entire elaboration looking for the `Either` alias
       in any captured ctx and asserts the stored type's outermost
       `TypAbs` carries both binders directly. */
    test_case(
      "multi-binder type alias is stored uncurried (single Tuple binder)",
      `Quick,
      () => {
        /* Use `MyEither` (not `Either`) — the latter is a builtin ADT
           shadowing the user's alias, so `lookup_alias` would find
           the builtin's type instead of ours. */
        let src = {|
type MyEither(a, b) = + A(a) + B(b) in
A
|};
        let exp = parse_menhir_exp(src);
        let (info_map, _elab) =
          Statics.mk(
            CoreSettings.on,
            Language.Builtins.ctx_init(Some(Int)),
            exp,
          );
        let alias_ty = ref(None);
        Id.Map.iter(info_map, ~f=info =>
          if (Option.is_none(alias_ty^)) {
            switch (info) {
            | Info.InfoExp({ ctx, _ }) =>
              switch (
                Ctx.lookup_in_term(ctx, TyVar.of_written("MyEither"))
                |> Option.bind(~f=Ctx.lookup_tvar(ctx))
              ) {
              | Some(Singleton(t)) => alias_ty := Some(t)
              | Some(Abstract | Called(_))
              | None => ()
              }
            /* An expression's context holds the alias, so no other info is
               needed. */
            | _ => ()
            };
          }
        );
        switch (alias_ty^) {
        | None => Alcotest.fail("MyEither alias not found in ctx")
        | Some(t) =>
          /* The stored alias type may be wrapped in `Rec` (when the
             alias body references the alias name). For `Either`
             there's no self-reference, so we expect a bare
             `TypAbs(Tuple([a, b]), body)`. */
          let inner =
            switch (Typ.written_term(t)) {
            | Rec(_, body) => body
            /* Only a `Rec` wraps the alias body. */
            | _ => t
            };
          let n_top_binders =
            switch (Typ.written_term(inner)) {
            | TypAbs(p, body) =>
              switch (Typ.written_term(body)) {
              | TypAbs(_, _) =>
                Alcotest.fail(
                  "alias body is curried `TypAbs(a, TypAbs(b, _))` "
                  ++ "instead of uncurried `TypAbs(Tuple([a, b]), _)`",
                )
              /* Only a nested `TypAbs` is currying; any other body belongs to
                 this one binder list. */
              | _ => List.length(TPat.binders_of(p))
              }
            /* The alias must elaborate to a type function, so any other form is
               a failure. */
            | _ =>
              Alcotest.fail("alias body is not a TypAbs: " ++ Typ.show(t))
            };
          Alcotest.check(
            int,
            "TypAbs's binder lists both `a` and `b`",
            2,
            n_top_binders,
          );
        };
      },
    ),
    test_case(
      "type-level recursive abs: type List = abs a -> + Nil + Cons(a, List(a))",
      `Quick,
      () => {
      /* Self-reference inside a type-level abs body: the alias
         name `List` is captured as a recursive reference (the
         `Var` branch of TyAlias detects it via `free_vars` and
         wraps in `Rec`), and `List(Int)` normalizes via the
         higher-kinded reduction.

         `+ Cons(a, List(a))` declares Cons with a single tuple
         payload `(a, List(a))`, so applications are
         `Cons((1, Nil))`. Same shape as the prefix-binder form
         `type List(a) = …` test elsewhere in this file. */
      Alcotest.check(
        list(testable_issue),
        "no static errors on recursive type-level abs",
        [],
        static_errors(
          {|
type List = abs a -> + Nil + Cons(a, List(a)) in
let xs : List(Int) = Cons((1, Nil)) in xs
|},
        )
        |> List.map(~f=ms => Marks([ms])),
      )
    }),
    test_case(
      "sum type reusing prelude constructor names (None/Some/L/R)",
      `Quick,
      () => {
        let no_errs = (label, src) =>
          Alcotest.check(
            list(testable_issue),
            label,
            [],
            static_errors(src) |> List.map(~f=ms => Marks([ms])),
          );
        no_errs(
          "anonymous sum reusing None",
          {|let x : + None + Other = None in x|},
        );
        no_errs(
          "anonymous sum reusing Some",
          {|let x : + Some(Int) + Nada = Some(1) in x|},
        );
        no_errs(
          "anonymous sum reusing L and R",
          {|let x : + L(Int) + R(Bool) = L(1) in x|},
        );
        no_errs(
          "module monomorphic sum reusing None",
          {|module M = { type T = + None + Other } in let x : M.T = None in x|},
        );
        let no_errs_editor = (label, src) =>
          Alcotest.check(
            list(testable_issue),
            label,
            [],
            statics(parse_exp(src))
            |> errors
            |> List.map(~f=snd)
            |> List.concat
            |> List.map(~f=ms => Marks([ms])),
          );
        no_errs_editor(
          "module parameterized sum reusing None",
          {|module M = { type T(a) = + None + Other(a) } in let x : M.T(Int) = None in x|},
        );
        no_errs(
          "anonymous sum reusing None when multiple None entries exist in ctx",
          {|type A(a) = + None + A1(a) in let x : + None + Other = None in x|},
        );
        no_errs(
          "alias to arrow returning anonymous sum reusing Some",
          {|type F = Int -> (+ Some(Int) + Nada) in let f : F = Some in f(1)|},
        );
        no_errs(
          "prelude Option(Int) still resolves None when another None is in scope",
          {|type A(a) = + None + A1(a) in let x : Option(Int) = None in x|},
        );
        /* Wrong constructor name for an anonymous sum still errors via prelude fallback */
        check(
          bool,
          "wrong constructor None against + Some(Int) + Nada still errors",
          true,
          !
            List.is_empty(
              static_errors({|let x : + Some(Int) + Nada = None in x|}),
            ),
        );
      },
    ),
    test_case(
      "parenthesized type alias heads and rec binders bind transparently",
      `Quick,
      () => {
        let editor_errors = src =>
          statics(parse_exp(src))
          |> errors
          |> List.map(~f=snd)
          |> List.concat;
        let no_errs = (label, src) =>
          Alcotest.check(
            list(testable_issue),
            label,
            [],
            editor_errors(src) |> List.map(~f=ms => Marks([ms])),
          );
        no_errs("type (T) = Int", {|type (T) = Int in let x : T = 1 in x|});
        no_errs(
          "type (T(a)) = a",
          {|type (T(a)) = a in let x : T(Int) = 1 in x|},
        );
        no_errs(
          "type ((T)(a)) = a",
          {|type ((T)(a)) = a in let x : T(Int) = 1 in x|},
        );
        no_errs(
          "recursive type (L(a)) = + Nil + Cons(a, L(a))",
          {|type (L(a)) = + Nil + Cons(a, L(a)) in let x : L(Int) = Cons(1, Nil) in x|},
        );
        no_errs(
          "rec (L) -> + Nil + Cons(Int, L)",
          {|type T = rec (L) -> + Nil + Cons(Int, L) in let x : T = Cons(1, Nil) in x|},
        );
        no_errs(
          "module M = { type (T) = Int }",
          {|module M = { type (T) = Int } in let x : M.T = 1 in x|},
        );
        no_errs(
          "module M = { type (T(a)) = (a, a) }",
          {|module M = { type (T(a)) = (a, a) } in let x : M.T(Int) = (1, 2) in x|},
        );
        check(
          bool,
          "type (Int) = Bool still marks TPatShadowsType",
          true,
          List.exists(
            ~f=
              fun
              | Mark.TPatShadowsType("Int", BaseTyp) => true
              /* Only the shadowing mark on `Int` counts. */
              | _ => false,
            editor_errors({|type (Int) = Bool in 1|}),
          ),
        );
        /* `rec (L) -> L` is still an error. */
        let info_map = statics(parse_exp({|type T = rec (L) -> L in ?|}));
        let is_marked =
          Id.Map.exists(info_map, ~f=info =>
            switch (info) {
            | Info.InfoTyp({ marks, _ }) =>
              List.exists(
                ~f=
                  fun
                  | Mark.TypOnlyItself("L") => true
                  /* Only that error on `L` counts. */
                  | _ => false,
                marks,
              )
            /* Only type infos are searched. */
            | _ => false
            }
          );
        check(bool, "rec (L) -> L is an error", true, is_marked);
      },
    ),
    test_case(
      "rec (L) binding site resolves to inner Var(L), not Parens",
      `Quick,
      () => {
        let info_map =
          statics(
            parse_exp(
              {|type T = rec (L) -> + Nil + Cons(Int, L) in let x : T = Cons(1, Nil) in x|},
            ),
          );
        let id_opt_testable =
          option(testable(Fmt.using(Id.to_string, Fmt.string), Id.equal));
        let inner_var_ids =
          Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
            switch (info) {
            | Info.InfoTPat({ user_term: { term: Var(v), _ }, _ })
                when
                  Id.equal(id, Info.id_of(info))
                  && String.equal(TyVar.written(v), "L") => [
                id,
                ...acc,
              ]
            /* Only binders named `L` are collected. */
            | _ => acc
            }
          );
        let parens_ids =
          Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
            switch (info) {
            | Info.InfoTPat({
                user_term: { term: Parens({ term: Var(v), _ }), _ },
                _,
              })
                when
                  Id.equal(id, Info.id_of(info))
                  && String.equal(TyVar.written(v), "L") => [
                id,
                ...acc,
              ]
            /* Only parenthesized binders of `L` are collected. */
            | _ => acc
            }
          );
        let l_refs =
          Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
            switch (info) {
            | Info.InfoTyp({ user_term, _ })
                when
                  Id.equal(id, Info.id_of(info))
                  && Option.exists(Language.Typ.var_of(user_term), ~f=v =>
                       String.equal(TyVar.written(v), "L")
                     ) => [
                info,
                ...acc,
              ]
            /* Only type references to `L` are collected. */
            | _ => acc
            }
          );
        check(int, "1 inner Var(L) binder", 1, List.length(inner_var_ids));
        check(int, "1 Parens(Var(L)) binder", 1, List.length(parens_ids));
        check(int, "1 Var(L) reference", 1, List.length(l_refs));
        let inner_var_id = List.hd_exn(inner_var_ids);
        let parens_id = List.hd_exn(parens_ids);
        let l_ref = List.hd_exn(l_refs);
        check(
          bool,
          "inner Var(L) id differs from Parens id",
          false,
          Id.equal(inner_var_id, parens_id),
        );
        check(
          id_opt_testable,
          "Info.get_binding_site resolves to inner Var(L)",
          Some(inner_var_id),
          Info.get_binding_site(l_ref),
        );
        check(
          id_opt_testable,
          "Statics.Map.binding_site_of resolves to inner Var(L)",
          Some(inner_var_id),
          Statics.Map.binding_site_of(info_map, l_ref),
        );
      },
    ),
    /* Regression (2254/F34): implicit polymorphic constructor instantiation
       normalizes and erases kind errors on type_args in elab_term while
       preserving surface alias names in syn_ty. */
    test_case(
      "implicit polymorphic constructor elaboration has no escaping local type aliases",
      `Quick,
      () => {
        let check_closed_elab = (name, src) => {
          let exp = parse_exp(src);
          let (m_user, elab) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
          check(
            int,
            name ++ ": user program has no static errors",
            0,
            List.length(Statics.Map.error_ids(m_user)),
          );
          let (m_elab, _) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), elab);
          check(
            int,
            name ++ ": re-running statics on elab has no errors",
            0,
            List.length(Statics.Map.error_ids(m_elab)),
          );
          check(
            bool,
            name ++ ": the elaboration has a type to compare",
            true,
            Test_Statics_Properties.check_elaboration_preserves_type(
              ~exactly=true,
              exp,
            ),
          );
        };
        check_closed_elab(
          "single-arg Option(MyInt)",
          {|type MyInt = Int in (None : Option(MyInt))|},
        );
        check_closed_elab(
          "let-annotated Option(MyFn)",
          {|type MyFn = Int -> Int in let x : Option(MyFn) = None in x|},
        );
        check_closed_elab(
          "multi-arg Either(MyInt, Bool)",
          {|type MyInt = Int in let x : Either(MyInt, Bool) = L(1) in x|},
        );
        /* Surface syn_ty still retains the user-written alias name `MyInt`. */
        let info_map =
          statics(parse_exp({|type MyInt = Int in (None : Option(MyInt))|}));
        let none_infos =
          Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
            switch (info) {
            | Info.InfoExp(
                { user_term: { term: Constructor("None", _), _ }, _ } as exp_info,
              )
                when Id.equal(id, Info.id_of(info)) => [
                exp_info,
                ...acc,
              ]
            /* Only the `None` expression is collected. */
            | _ => acc
            }
          );
        check(int, "1 None info", 1, List.length(none_infos));
        let none_syn = List.hd_exn(none_infos).syn_ty;
        let has_myint =
          switch (Typ.written_term(none_syn)) {
          | TypParamAp(_, arg) =>
            Option.exists(Language.Typ.var_of(arg), ~f=v =>
              String.equal(TyVar.written(v), "MyInt")
            )
          /* The argument must be `MyInt` under an application, so any other
             type is a failure. */
          | _ => false
          };
        check(
          bool,
          "surface syn_ty preserves Option(MyInt) alias name",
          true,
          has_myint,
        );
      },
    ),
    /* Regression (2254/F35): implicitly instantiated polymorphic constructors
       produce deterministic exp and typ IDs across uncached Statics runs (no
       Exp.fresh or Typ.fresh in elaboration). */
    test_case(
      "implicit polymorphic constructor elaboration IDs are stable across runs",
      `Quick,
      () => {
        let all_elab_exp_and_typ_ids = (exp: Exp.t): list(string) => {
          let (_, elab, _) =
            Statics.uexp_to_info_map(
              ~ana=Typ.temp(Unknown(SynSwitch)),
              ~ctx=Builtins.ctx_init(Some(Int)),
              ~ancestors=[],
              exp,
              Id.Map.empty,
            );
          let ids = ref([]);
          let _ =
            Exp.map_term(
              ~f_exp=
                (cont, e) => {
                  ids := IdTagged.ids(e) @ ids^;
                  cont(e);
                },
              ~f_typ=
                (cont, t) => {
                  ids := Typ.ids(t) @ ids^;
                  cont(t);
                },
              elab,
            );
          ids^
          |> List.dedup_and_sort(~compare=Id.compare)
          |> List.map(~f=Id.to_string);
        };
        let check_stable = (name, src) => {
          let exp = parse_exp(src);
          check(
            list(string),
            name ++ ": stable exp & typ ids",
            all_elab_exp_and_typ_ids(exp),
            all_elab_exp_and_typ_ids(exp),
          );
        };
        check_stable("Option None", {|let x : Option(Int) = None in x|});
        check_stable("Option Some", {|let x : Option(Int) = Some(1) in x|});
        check_stable(
          "Either L (multi-arg TypTuple)",
          {|let x : Either(Int, Bool) = L(1) in x|},
        );
        check_stable(
          "Synthetic fallback unknown args",
          {|let f = fun x -> Some(x) in f(1)|},
        );
        check_stable(
          "User-defined parameterized constructor",
          {|type Box(a) = + Mk(a) in let x : Box(Int) = Mk(1) in x|},
        );
        check_stable(
          "Unannotated constructor pattern (2254/F37)",
          {|let f = fun o -> case o | Some(n) => n | None => 0 end in f(Some(5))|},
        );
        check_stable(
          "User-defined unannotated constructor pattern (2254/F37)",
          {|type Box(a) = + Mk(a) in let f = fun x -> case x | Mk(n) => n end in f(Mk(1))|},
        );
      },
    ),
    /* Regression (2254/F36): instantiation_args_for unfolds non-owner
       parameterized/partial/module aliases to the owning alias's spine and
       never steals type arguments from unrelated expected types. */
    test_case(
      "implicit polymorphic constructor instantiation unfolds non-owner aliases and checks spine head",
      `Quick,
      () => {
        let check_ok_and_restatics = (name, src) => {
          let exp = parse_exp(src);
          let (m_user, elab) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
          check(
            int,
            name ++ ": user program has no static errors",
            0,
            List.length(Statics.Map.error_ids(m_user)),
          );
          let (m_elab, _) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), elab);
          check(
            int,
            name ++ ": re-running statics on elab has no errors",
            0,
            List.length(Statics.Map.error_ids(m_elab)),
          );
          check(
            bool,
            name ++ ": the elaboration has a type to compare",
            true,
            Test_Statics_Properties.check_elaboration_preserves_type(
              ~exactly=true,
              exp,
            ),
          );
        };
        check_ok_and_restatics(
          "Flip(Int, Bool) with L(true)",
          {|type Flip(a, b) = Either(b, a) in let x : Flip(Int, Bool) = L(true) in x|},
        );
        check_ok_and_restatics(
          "Id(Option(Int)) with Some(1)",
          {|type Id(a) = a in let x : Id(Option(Int)) = Some(1) in x|},
        );
        check_ok_and_restatics(
          "Id(Option(Int)) with None",
          {|type Id(a) = a in let x : Id(Option(Int)) = None in x|},
        );
        check_ok_and_restatics(
          "Box(Bool) = Option(Int) with Some(1)",
          {|type Box(a) = Option(Int) in let x : Box(Bool) = Some(1) in x|},
        );
        check_ok_and_restatics(
          "Module parameterized alias M.Flip(Int, Bool)",
          {|module M = { type Flip(a, b) = Either(b, a) } in let x : M.Flip(Int, Bool) = L(true) in case x | L(b) => b | R(_) => false end|},
        );
        check_ok_and_restatics(
          "Partially applied curried StringResult(Int)",
          {|type Result = abs err -> abs ok -> + Error(err) + Ok(ok) in type StringResult = Result(String) in let r : StringResult(Int) = Error("a") in r|},
        );
        /* Unrelated expected type Foo(Bool) must not donate Bool to None. */
        let foo_map =
          statics(
            parse_exp(
              {|type Foo(a) = + A(a) in let x : Foo(Bool) = None in x|},
            ),
          );
        let none_infos =
          Id.Map.fold(foo_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
            switch (info) {
            | Info.InfoExp(
                { user_term: { term: Constructor("None", _), _ }, _ } as exp_info,
              )
                when Id.equal(id, Info.id_of(info)) => [
                exp_info,
                ...acc,
              ]
            /* Only the `None` expression is collected. */
            | _ => acc
            }
          );
        check(int, "1 None info", 1, List.length(none_infos));
        let none_arg_is_unknown =
          switch (Grammar.written(List.hd_exn(none_infos).syn_ty).term) {
          | TypParamAp(_, arg) => Language.Typ.written_unknown(arg)
          /* The argument must be unknown under an application, so any other
             type is a failure. */
          | _ => false
          };
        check(
          bool,
          "None against unrelated Foo(Bool) instantiates at ? (not Bool)",
          true,
          none_arg_is_unknown,
        );
        /* Shadowed same-name alias T must not donate Bool to outer T's A. */
        let shadow_map =
          statics(
            parse_exp(
              {|type T(a) = + A(a) in type T(a) = + B(a) in let x : T(Bool) = A(1) in x|},
            ),
          );
        let a_infos =
          Id.Map.fold(
            shadow_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
            switch (info) {
            | Info.InfoExp(
                { user_term: { term: Constructor("A", _), _ }, _ } as exp_info,
              )
                when Id.equal(id, Info.id_of(info)) => [
                exp_info,
                ...acc,
              ]
            /* Only the `A` expression is collected. */
            | _ => acc
            }
          );
        check(int, "1 A info", 1, List.length(a_infos));
        let a = List.hd_exn(a_infos);
        check(
          bool,
          "A takes Int from its payload despite the shadowing T(Bool)",
          true,
          switch (Language.Typ.view(a.typ_ctx, a.syn_ty)) {
          | Arrow(arg, _) =>
            Language.Typ.equal_up_to_aliases(
              a.typ_ctx,
              arg,
              parse_typ("Int"),
            )
          /* Only an arrow takes an argument. */
          | _ => false
          },
        );
      },
    ),
    /* Regression (2254/F37): Pat.Constructor elaboration stores the
       instantiated (non-Poly) normalized type with temp IDs when a
       polymorphic constructor pattern matches an unannotated scrutinee. */
    test_case(
      "polymorphic constructor pattern on unannotated scrutinee elaborates cleanly for re-statics",
      `Quick,
      () => {
        let check_pat_elab = (name, src) => {
          let exp = parse_exp(src);
          let (m_user, elab) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
          check(
            int,
            name ++ ": user program has no static errors",
            0,
            List.length(Statics.Map.error_ids(m_user)),
          );
          let (m_elab, _) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), elab);
          check(
            int,
            name ++ ": re-running statics on elab has no errors",
            0,
            List.length(Statics.Map.error_ids(m_elab)),
          );
          check(
            bool,
            name ++ ": the elaboration has a type to compare",
            true,
            Test_Statics_Properties.check_elaboration_preserves_type(
              ~exactly=true,
              exp,
            ),
          );
        };
        check_pat_elab(
          "unannotated Option match",
          {|let f = fun o -> case o | Some(n) => n | None => 0 end in f(Some(5))|},
        );
        check_pat_elab(
          "unannotated user multi-param constructor match",
          {|type Pair(a, b) = + Mk(a, b) in let f = fun p -> case p | Mk(x, y) => x end in f(Mk(1, true))|},
        );
      },
    ),
    test_case(
      "A constructor sees the result of an arrow through recursion",
      `Quick,
      () => {
        let accepts = src =>
          check(int, src, 0, List.length(static_errors(src)));
        accepts("let f : rec R -> R -> (+ Wrap(R)) = Wrap in 1");
        accepts(
          "type Box(t) = + Wrap(t) in type X = + Wrap(Bool) in let f : rec R -> Int -> Box(Int) = Wrap in 1",
        );
        accepts(
          "type A = (f=rec R -> R -> (+ Wrap(R)), rest=[A]) in let f : A..f = Wrap in 1",
        );
        let loop = "type Box(t) = + Wrap(t) in let f : rec R -> Int -> R = Wrap in 1";
        check(int, loop, 1, List.length(static_errors(loop)));
      },
    ),
    test_case(
      "a recursive type's nested constructors get its arguments",
      `Quick,
      () => {
        let tree = "type Tree(a) = + Leaf + Node(Tree(a), a, Tree(a)) in ";
        let gets = (name, expected, src) => {
          check(
            list(string),
            src,
            expected,
            types_of_constructor(src, name),
          );
          check(
            bool,
            src ++ " elaborates with no unknown type argument",
            false,
            elaboration_contains(src, e =>
              switch (e.term) {
              | TypAp({ term: Constructor(_), _ }, arg) =>
                String.is_substring(
                  QCheck_Util.show_core_typ(arg),
                  ~substring="?",
                )
              /* Only instantiated constructors have type arguments. */
              | _ => false
              }
            ),
          );
        };
        gets(
          "Leaf",
          ["Tree(Int)"],
          tree
          ++ "let t : Tree(Int) = Node(Node(Leaf, 1, Node(Leaf, 2, Leaf)), 3, Leaf) in t",
        );
        /* The argument of a non-uniform family differs at each depth. */
        gets(
          "N",
          ["P((Int, Int))"],
          "type P(a) = + N + C(a, P((a, a))) in let p : P(Int) = C(1, N) in p",
        );
        gets(
          "Leaf",
          ["Tree(Int)"],
          tree
          ++ "fun (t : Tree(Int)) -> case t | Node(Node(_, _, Leaf), _, Leaf) => 1 | _ => 0 end",
        );
        gets(
          "Nil",
          ["L(Rose(Int))"],
          "type L(a) = + Nil + Cons(a, L(a)) in type Rose(a) = + Rose(a, L(Rose(a))) in let r : Rose(Int) = Rose(1, Cons(Rose(2, Nil), Nil)) in r",
        );
        /* Naming the family again also reintroduces Wrap. Both names
           and a field that selects it give Wrap the same argument. */
        let box = "type Box(t) = + Wrap(t) in type B = Box in ";
        List.iter(
          [
            "B(Int)",
            "Box(Int)",
            "(rec R -> (a=Box(Int), b=R))..a",
            "((rec R -> (a=Box(Int), b=R)) ... (c=Bool))..a",
          ],
          ~f=annotation =>
          gets(
            "Wrap",
            ["Int -> B(Int)"],
            box ++ "let x : " ++ annotation ++ " = Wrap(1) in x",
          )
        );
        gets(
          "Wrap",
          ["Int -> B(Int)"],
          box
          ++ "type T(a) = (x=Box(a), y=T(a)..x) in let v : T(Int)..y = Wrap(1) in v",
        );
        /* The type is named otherwise than by the constructors' owner. */
        gets(
          "Leaf",
          ["T(Int)"],
          tree
          ++ "type T = Tree in let t : Tree(Int) = Node(Leaf, 1, Leaf) in t",
        );
        gets(
          "Leaf",
          ["T(Int)"],
          "module M = { type Tree(a) = + Leaf + Node(Tree(a), a, Tree(a)) } in type T = M.Tree in let t : M.Tree(Int) = Node(Leaf, 1, Leaf) in t",
        );
      },
    ),
  ],
);
