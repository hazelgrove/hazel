open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let id_testable = testable(Fmt.using(Id.show, Fmt.string), Id.equal);

let offered_steps = (exp: Exp.t): list(EvaluatorStep.step) =>
  switch (
    EvaluatorStep.get_status(
      ~settings=CoreSettings.on,
      exp,
      Environment.empty,
    )
  ) {
  | AutoStep(step) => [step]
  | AvailableSteps(steps) => steps
  };

let module_bind_steps = (x: string, exp: Exp.t) =>
  offered_steps(exp)
  |> List.filter(~f=step =>
       Transition.equal_step_kind(
         EvaluatorStep.get_step_kind(step),
         ModuleBind(x),
       )
     );

/* The binder sites the types in [exp] name, in order */
let named_sites = (exp: Exp.t): list(Id.t) => {
  let sites = ref([]);
  ignore(
    Exp.map_term(
      ~f_typ=
        (cont, ty: Typ.t) => {
          switch (ty.term) {
          | Var(x) =>
            switch (TyVar.site(x)) {
            | Some(Binder(site)) => sites := [site, ...sites^]
            | Some(Builtin | Opened(_))
            | None => ()
            }
          | Unknown(_)
          | Atom(_)
          | DrvQuoteTy(_)
          | List(_)
          | Arrow(_)
          | Sum(_)
          | Prod(_)
          | ExplicitNonlabel
          | Label(_)
          | TupLabel(_)
          | Parens(_)
          | Projector(_)
          | Rec(_)
          | Poly(_)
          | ProofOf(_)
          | ProdProjection(_)
          | ProdExtension(_)
          | TypeMember(_)
          | Sig(_) => ()
          };
          cont(ty);
        },
      exp,
    ),
  );
  List.rev(sites^);
};

/* The types written in [exp], outermost first, printed */
let written_types = (exp: Exp.t): list(string) => {
  let found = ref([]);
  ignore(
    Exp.map_term(
      ~f_typ=
        (_, ty: Typ.t) => {
          found := [Typ.pretty_print(ty), ...found^];
          ty;
        },
      exp,
    ),
  );
  List.rev(found^);
};

/* The ids of the binders in [exp] a site can name: type patterns, and the
   value binders paths are rooted at (patterns, module items, signature
   items) */
let binders = (exp: Exp.t): list(Id.t) => {
  let found = ref([]);
  let add = (rep_id, cont, x) => {
    found := [rep_id(x), ...found^];
    cont(x);
  };
  ignore(
    Exp.map_term(
      ~f_tpat=add(TPat.rep_id),
      ~f_pat=add(Pat.rep_id),
      ~f_mod=add(Mod.rep_id),
      ~f_sig=add(Sig.rep_id),
      exp,
    ),
  );
  found^;
};

/* The sites [exp]'s types name that no binder in it has */
let dangling = (exp: Exp.t): list(Id.t) => {
  let bound = binders(exp);
  List.filter(named_sites(exp), ~f=site =>
    !List.mem(bound, site, ~equal=Id.equal)
  );
};

/* The type binder of each type function in [exp], with the binder sites
   its body's types name, in order. */
let type_functions = (exp: Exp.t): list((Id.t, list(Id.t))) => {
  let found = ref([]);
  ignore(
    Exp.map_term(
      ~f_exp=
        (cont, e: Exp.t) => {
          switch (e.term) {
          | TypFun(tp, body, _) =>
            found := [(TPat.rep_id(tp), named_sites(body)), ...found^]
          | Fun(_)
          | FixF(_)
          | Parens(_)
          | Projector(_)
          | Asc(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_)
          | DynamicErrorHole(_)
          | Deferral(_)
          | Undefined
          | Atom(_)
          | DrvQuote(_)
          | ListLit(_)
          | Constructor(_)
          | Tuple(_)
          | Label(_)
          | ExplicitNonlabel
          | TupLabel(_)
          | Dot(_)
          | LivelitName(_)
          | Var(_)
          | Let(_)
          | Theorem(_)
          | ProofObject(_)
          | Forall(_)
          | TyAlias(_)
          | Use(_)
          | Ap(_)
          | TypAp(_)
          | DeferredAp(_)
          | If(_)
          | Seq(_)
          | Test(_)
          | HintedTest(_)
          | Filter(_)
          | Closure(_)
          | Cons(_)
          | ListConcat(_)
          | UnOp(_)
          | BinOp(_)
          | BuiltinFun(_)
          | Match(_)
          | TupleExtension(_)
          | Module(_)
          | ModuleExp(_) => ()
          };
          cont(e);
        },
      exp,
    ),
  );
  List.rev(found^);
};

let rec step_to_end = (fuel, exp) =>
  switch (offered_steps(exp)) {
  | [first, ..._] when fuel > 0 =>
    EvaluatorStep.take_step(first)
    |> Option.value_map(~default=exp, ~f=step_to_end(fuel - 1))
  | _ => exp
  };

/* The path roots in [exp] written apart from the value binder they name:
   (written, binder's name) for each */
let misnamed_roots = (exp: Exp.t): list((string, string)) => {
  let names = ref([]);
  let roots = ref([]);
  ignore(
    Exp.map_term(
      ~f_pat=
        (cont, p: Pat.t) => {
          Pat.is_var(p)
          |> Option.iter(~f=x => names := [(Pat.rep_id(p), x), ...names^]);
          cont(p);
        },
      ~f_typ=
        (cont, ty: Typ.t) => {
          switch (ty.term) {
          | ProdProjection(left, _) =>
            Typ.path_root(left)
            |> Option.iter(~f=({ name: y, _ }: Typ.path_root) =>
                 switch (TyVar.site(y)) {
                 | Some(Binder(site)) =>
                   roots := [(site, TyVar.written(y)), ...roots^]
                 | Some(Builtin | Opened(_))
                 | None => ()
                 }
               )
          | Unknown(_)
          | Atom(_)
          | DrvQuoteTy(_)
          | Var(_)
          | List(_)
          | Arrow(_)
          | Sum(_)
          | Prod(_)
          | ExplicitNonlabel
          | Label(_)
          | TupLabel(_)
          | Parens(_)
          | Projector(_)
          | Rec(_)
          | Poly(_)
          | ProofOf(_)
          | ProdExtension(_)
          | TypeMember(_)
          | Sig(_) => ()
          };
          cont(ty);
        },
      exp,
    ),
  );
  List.filter_map(roots^, ~f=((site, written)) =>
    switch (List.Assoc.find(names^, site, ~equal=Id.equal)) {
    | Some(name) when !String.equal(name, written) => Some((written, name))
    | Some(_)
    | None => None
    }
  );
};

/* Evaluated and stepped, a program whose result holds two copies of
   something with binders: no site its types name lacks a binder, no two
   binders share an id, and the copies name [sites] different binders. */
let copies_keep_their_binders = (name, ~sites, program) =>
  test_case(name, `Quick, () => {
    List.iter(
      [
        ("evaluated", parse_and_evaluate(program)),
        (
          "stepped",
          elaborate(parse_exp(program))
          |> Exp.replace_all_ids
          |> step_to_end(10),
        ),
      ],
      ~f=((how, result)) => {
        check(
          list(id_testable),
          how ++ ": dangling sites",
          [],
          dangling(result),
        );
        check(
          list(id_testable),
          how ++ ": binders sharing an id",
          [],
          List.find_all_dups(binders(result), ~compare=Id.compare),
        );
        check(
          int,
          how ++ ": the copies name different binders",
          sites,
          List.length(
            List.dedup_and_sort(named_sites(result), ~compare=Id.compare),
          ),
        );
      },
    )
  });

/* A step saved with `persist` must be found again in the state that offered
   it. */
let check_refreshes_to_itself = (exp: Exp.t, step: EvaluatorStep.step) =>
  check(
    option(id_testable),
    Transition.show_step_kind(EvaluatorStep.get_step_kind(step))
    ++ " refreshes to itself",
    Some(EvaluatorStep.get_step_id(step)),
    EvaluatorStep.refresh_step(
      ~settings=CoreSettings.on,
      exp,
      Environment.empty,
      EvaluatorStep.persist(step),
    )
    |> Option.map(~f=((_, step)) => EvaluatorStep.get_step_id(step)),
  );

/* Steps `exp` to completion, always taking the first offered step, and calls
   `on_state(exp, steps)` on every state reached (including the final one)
   with the steps offered there. Returns the final state. */
let step_through =
    (~on_state: (Exp.t, list(EvaluatorStep.step)) => unit, exp: Exp.t): Exp.t => {
  let rec go = (fuel, exp) => {
    let steps = offered_steps(exp);
    on_state(exp, steps);
    switch (steps) {
    | [] => exp
    | [step, ..._] =>
      if (fuel == 0) {
        Alcotest.fail("Step limit exceeded");
      };
      switch (EvaluatorStep.take_step(step)) {
      | Some(exp) => go(fuel - 1, exp)
      | None => Alcotest.fail("take_step failed")
      };
    };
  };
  go(100, exp);
};

/* Elaborates `body` under a recursive `fac` whose calls are wrapped in a
   `pause fac($v)` filter, so the filter sits directly around each redex
   (#2331). */
let pause_fac_program = (body: string): Exp.t =>
  elaborate(
    parse_exp(
      {|let fac : Int -> Int =
          fun n -> if n < 2 then 2 else n * fac(n - 1)
        in
        pause fac($v) in
        |}
      ++ body,
    ),
  );

let tests = (
  "Evaluator.Stepper",
  [
    test_case(
      "Simple arithmetic",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let result =
          full_small_step_reduction(
            bin_op(Float(Plus), float(1.), float(2.)),
          );

        Alcotest.check(
          step_limited,
          "1. +. 2. = 3.",
          LimitedCompleted((float(3.), EvaluatorState.empty)),
          result,
        );
      },
    ),
    test_case(
      "Simple arithmetic with unboxing",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        open Exp;
        let result =
          full_small_step_reduction(
            ap(
              Forward,
              fn(
                Pat.var("x"),
                bin_op(Int(Plus), var("x"), int(1)),
                None,
                None,
              ),
              int(5),
            ),
          );

        Alcotest.check(
          step_limited,
          "(fun x -> x + 1)(5)",
          LimitedCompleted((int(6), EvaluatorState.empty)),
          result,
        );
      },
    ),
    test_case("Single step ascription of list", `Quick, () => {
      check(
        option(dhexp_typ),
        "let x  =[1,2,3,4] : [Int] in x -> let x = [1 : Int, 2 : Int, 3 : Int, 4 : Int] in x",
        Some(
          parse_exp({|let x = [1 : Int, 2 : Int, 3 : Int, 4 : Int] in x|}),
        ),
        single_step(
          elaborate(parse_exp({|let x  =[1,2,3,4] : [Int] in x|})),
        ),
      )
    }),
    /* Stepping substitutes, where the evaluator closes over an environment:
       a module binding has to reach the items that follow it either way. */
    test_case("Module bindings reach the items that follow", `Quick, () => {
      check(
        step_limited,
        "{ let a = 1; let b = a * 2 } -> { let a = 1; let b = 2 }",
        LimitedCompleted((
          elaborate(parse_exp({|{ let a = 1; let b = 2 }|})),
          EvaluatorState.empty,
        )),
        full_small_step_reduction(
          elaborate(parse_exp({|{ let a = 1; let b = a * 2 }|})),
        ),
      )
    }),
    /* As in the evaluator, where an evaluated member's closure never sees
       the bindings after it. */
    test_case(
      "A module binding does not reach the members before it",
      `Quick,
      () => {
        let source = {|{ let g = fun u -> h; let h = 1; let k = 2 }|};
        check(
          step_limited,
          source ++ " is a value as written",
          LimitedCompleted((
            elaborate(parse_exp(source)),
            EvaluatorState.empty,
          )),
          full_small_step_reduction(elaborate(parse_exp(source))),
        );
      },
    ),
    /* The binding rewrites the whole module, but the step belongs to the item:
       that is what the stepper highlights and what the user clicks. */
    test_case(
      "A module binding step is anchored on its item",
      `Quick,
      () => {
        let exp = elaborate(parse_exp({|{ let a = 1; let b = a * 2 }|}));
        let item_id =
          switch (Exp.term_of(exp)) {
          | Module([item, ..._]) => Mod.rep_id(item)
          | _ => fail("expected a module with items")
          };
        switch (module_bind_steps("a", exp)) {
        | [step, ..._] =>
          check(
            id_testable,
            "the item, not the module",
            item_id,
            EvaluatorStep.get_step_id(step),
          )
        | [] => fail("expected a module binding step")
        };
      },
    ),
    /* The item is rendered as its expression, so the step highlights that;
       the stepper refreshes every id after a step, so the comparison is
       within one state. */
    test_case(
      "Discarding a bare expression item is anchored on the expression",
      `Quick,
      () => {
        let discard_step = exp =>
          offered_steps(exp)
          |> List.find(~f=step =>
               switch (EvaluatorStep.get_step_kind(step)) {
               | ModuleDiscardExp => true
               | _ => false
               }
             );
        let rec to_discard = (fuel, exp) =>
          switch (discard_step(exp), offered_steps(exp)) {
          | (Some(step), _) => Some((exp, step))
          | (None, [first, ..._]) when fuel > 0 =>
            Option.bind(
              EvaluatorStep.take_step(first),
              ~f=to_discard(fuel - 1),
            )
          | (None, _) => None
          };
        switch (
          to_discard(
            10,
            elaborate(parse_exp({|{ let a = 1; a + 1; let b = 2 }|})),
          )
        ) {
        | Some((exp, step)) =>
          let expression_id =
            switch (Exp.term_of(exp)) {
            | Module(items) =>
              List.find_map(
                ~f=
                  (item: Mod.t) =>
                    switch (item.term) {
                    | ModExp(e) => Some(Exp.rep_id(e))
                    | _ => None
                    },
                items,
              )
            | _ => None
            };
          check(
            option(id_testable),
            "the expression item",
            expression_id,
            Some(EvaluatorStep.get_step_id(step)),
          );
        | None => fail("expected a discard step")
        };
      },
    ),
    /* Binding `N` and then `z` before `N`'s body is evaluated substitutes
       the body into `z`, so the same pending item appears twice. The stepper
       selects a step by id, so each copy's step needs its own. */
    test_case(
      "Each copy of a substituted module item has its own step",
      `Quick,
      () => {
        let bind = (x, exp) =>
          switch (module_bind_steps(x, exp)) {
          | [step, ..._] =>
            EvaluatorStep.take_step(step)
            |> Util.OptUtil.get_or_fail("expected the binding to step")
          | [] => fail("expected a binding step for " ++ x)
          };
        let exp =
          elaborate(
            parse_exp({|{ module N = { let x = 1 + 1 }; let z = N.x }|}),
          )
          |> bind("N")
          |> bind("z");
        switch (module_bind_steps("x", exp)) {
        | [s1, s2] =>
          check(
            bool,
            "distinct step ids",
            false,
            Id.equal(
              EvaluatorStep.get_step_id(s1),
              EvaluatorStep.get_step_id(s2),
            ),
          )
        | steps =>
          fail(
            Printf.sprintf(
              "expected two binding steps for x, got %d",
              List.length(steps),
            ),
          )
        };
      },
    ),
    /* Every step's id must be in the rendered program, or it can't be
       clicked. replace_all_ids mirrors the stepper's refresh. */
    test_case(
      "Every module step is anchored on rendered syntax",
      `Quick,
      () => {
        let rec go = (fuel, exp) =>
          switch (offered_steps(exp)) {
          | [] => ()
          | [first, ..._] as steps =>
            let rendered =
              exp
              |> Haz3lcore.ExpToSegment.exp_to_segment(
                   ~settings=
                     Haz3lcore.ExpToSegment.Settings.of_core(
                       ~inline=false,
                       CoreSettings.on,
                     ),
                 )
              |> Haz3lcore.Segment.ids;
            List.iter(
              ~f=
                step =>
                  check(
                    bool,
                    Transition.show_step_kind(
                      EvaluatorStep.get_step_kind(step),
                    )
                    ++ " is anchored on rendered syntax",
                    true,
                    List.exists(
                      ~f=Id.equal(EvaluatorStep.get_step_id(step)),
                      rendered,
                    ),
                  ),
              steps,
            );
            if (fuel > 0) {
              EvaluatorStep.take_step(first) |> Option.iter(~f=go(fuel - 1));
            };
          };
        List.iter(
          ~f=
            source =>
              go(20, elaborate(parse_exp(source)) |> Exp.replace_all_ids),
          [
            {|{ (); let x = 1 + 1; let y = x * 2 }|},
            {|{ let x = 1 + 1; (); let y = x * 2 }|},
          ],
        );
      },
    ),
    /* Substitution copies a type function once per mention. Each copy
       binds its own type variable, and its mentions (the parameter's
       annotation and the function's type) name that copy's binder: an
       id-keyed view (jump to binding, highlighting) then stays within one
       copy. */
    test_case(
      "Each copy of a type function has its own binder, linked to its mentions",
      `Quick,
      () => {
        let result =
          elaborate(
            parse_exp("let f = typfun t -> fun (x : t) -> x in (f, f)"),
          )
          |> Exp.replace_all_ids
          |> step_to_end(10);
        switch (type_functions(result)) {
        | [(first, first_sites), (second, second_sites)] =>
          check(
            neg(id_testable),
            "the copies' binders differ",
            first,
            second,
          );
          check(
            list(id_testable),
            "the first copy's mentions",
            [first, first],
            first_sites,
          );
          check(
            list(id_testable),
            "the second copy's mentions",
            [second, second],
            second_sites,
          );
        | found =>
          fail(
            Printf.sprintf(
              "expected two type functions, got %d",
              List.length(found),
            ),
          )
        };
      },
    ),
    /* A copy is re-idded after its closures are expanded, so what they hold
       is re-idded with it (#2493/F31) */
    test_case(
      "A module's type mentions stay linked through its closures", `Quick, () =>
      check(
        list(id_testable),
        "dangling sites",
        [],
        dangling(
          parse_and_evaluate(
            "let m = { type T = Int; let f = fun (x : T) -> x; let g = fun (y : Int) -> f(y) } in fun (u : Int) -> m",
          ),
        ),
      )
    ),
    /* A path's root names a value binder, which moves with its copy too
       (#2493/F32) */
    copies_keep_their_binders(
      "Each copy's path roots name its own value binder",
      ~sites=2,
      "let f = fun (m : { ? }) -> fun (x : m.T) -> x in (f, f)",
    ),
    /* A value used twice is copied, closure or not (#2493/F34) */
    copies_keep_their_binders(
      "Each copy of a module has its own type binder",
      ~sites=2,
      "let m = { type T = Int; let f = fun (x : T) -> x } in (m, m)",
    ),
    /* Unrolling a recursive function puts a copy of it under its own
       binders, which substitution renames away from capture (m to m'). A
       path rooted at a renamed binder still names it, and reads as it:
       `m'.T`, not the outer `m.T` */
    test_case(
      "A path rooted at a binder renamed away from capture follows it",
      `Quick,
      () => {
        /* The renamed binder keeps its ids, so no two binders may share one;
           and a nested path (m.N.T) is renamed at its root */
        let check_result = (how, result) => {
          check(
            list(id_testable),
            how ++ ": binders sharing an id",
            [],
            List.find_all_dups(binders(result), ~compare=Id.compare),
          );
          check(
            list(id_testable),
            how ++ ": dangling sites",
            [],
            dangling(result),
          );
          check(
            list(pair(string, string)),
            how ++ ": roots written apart from their binders",
            [],
            misnamed_roots(result),
          );
        };
        List.iter(
          [
            "let f = fun (m : { ? }) -> fun (x : m.T) -> if false then f(m)(x) else x in f",
            "let f = fun (m : { ? }) -> fun (x : m.N.T) -> if false then f(m)(x) else x in f",
            "let f = fun (m : { ? }) -> fun (x : (m).T) -> if false then f(m)(x) else x in f",
            "let f = fun (m : { ? }) -> fun (x : ^^fold(m).T) -> if false then f(m)(x) else x in f",
            "let f = fun (m : { ? }) -> fun (x : (m.N).T) -> if false then f(m)(x) else x in f",
          ],
          ~f=program => {
            check_result(
              program ++ ", evaluated",
              parse_and_evaluate(program),
            );
            check_result(
              program ++ ", stepped",
              elaborate(parse_exp(program))
              |> Exp.replace_all_ids
              |> step_to_end(10),
            );
          },
        );
      },
    ),
    test_case(
      "A path rooted at a module parameter a call consumed reads as the module's member",
      `Quick,
      () =>
      List.iter(
        [
          (
            "let m = { type T = Bool } in (fun (m : { ? }) -> fun (x : m.T) -> x)({ type T = Int })",
            "Int",
          ),
          (
            "(fun (m : { ? }) -> fun (x : m.T) -> x)({ type T = Int })",
            "Int",
          ),
          (
            "(fun (m : { ? }) -> fun (x : (m).T) -> x)({ type T = Int })",
            "Int",
          ),
          (
            "(fun (m : { ? }) -> fun (x : ^^fold(m).T) -> x)({ type T = Int })",
            "Int",
          ),
          /* Elaboration has already written U's definition out */
          (
            "(fun (m : { ? }) -> fun (x : m.U) -> x)({ type T = Int; type U = T -> T })",
            "Int -> Int",
          ),
          /* A value with no such member, or no module at all: unknown, as
             statics reads the path */
          ("(fun (m : { ? }) -> fun (x : m.T) -> x)({ let y = 2 })", "?"),
          ("(fun (m : ?) -> fun (x : m.T) -> x)(5)", "?"),
          (
            "(fun (m : { ? }) -> fun (x : m.N.T) -> x)({ module N = { let z = 1 } })",
            "?",
          ),
          ("(fun (m : { ? }) -> fun (x : m.N.T) -> x)({ let y = 2 })", "?"),
          /* A type and a sub-module of one name: the last label names the
             type, one before it the sub-module, as statics reads them */
          (
            "(fun (m : { ? }) -> fun (x : m.N) -> x)({ type N = Int; module N = { type S = Bool } })",
            "Int",
          ),
          (
            "(fun (m : { ? }) -> fun (x : m.N.S) -> x)({ type N = Int; module N = { type S = Bool } })",
            "Bool",
          ),
          /* A label of a member's tuple type still projects */
          (
            "(fun (m : { ? }) -> fun (x : m.P.a) -> x)({ type P = (a=Int, b=Bool) })",
            "(a=Int, b=Bool).a",
          ),
          /* A label the member's type does not have: unknown, as statics
             reads the projection */
          (
            "(fun (m : { ? }) -> fun (x : m.P.b) -> x)({ type P = Int })",
            "?",
          ),
          (
            "(fun (m : { ? }) -> fun (x : m.P.c) -> x)({ type P = (a=Int, b=Bool) })",
            "?",
          ),
          /* A member whose type is a signature: its type member projects,
             a label it lacks is unknown */
          (
            "(fun (m : { ? }) -> fun (x : m.P.Q) -> x)({ type P = { type Q = Int } })",
            "{ type Q = Int }.Q",
          ),
          (
            "(fun (m : { ? }) -> fun (x : m.P.R) -> x)({ type P = { type Q = Int } })",
            "?",
          ),
          (
            "(fun (m : { ? }) -> fun (x : m.N.S) -> x)({ module N = { type S = Int } })",
            "Int",
          ),
        ],
        ~f=((program, expected)) =>
        List.iter(
          [
            ("evaluated", parse_and_evaluate(program)),
            (
              "stepped",
              elaborate(parse_exp(program))
              |> Exp.replace_all_ids
              |> step_to_end(10),
            ),
          ],
          ~f=((how, result)) => {
            let how = program ++ ", " ++ how;
            check(
              list(id_testable),
              how ++ ": dangling sites",
              [],
              dangling(result),
            );
            check(
              list(string),
              how ++ ": the types written",
              [expected, "?"],
              written_types(result),
            );
          },
        )
      )
    ),
    /* A type application copies the type for each mention, all ids shared
       (#2493/F36) */
    copies_keep_their_binders(
      "Each copy of a signature a type application makes has its own binder",
      ~sites=0,
      "let id = typfun A -> fun (x : (A, A)) -> x in id@<{ type T = Int; let x : T }>",
    ),
    /* #2331: a `pause` filter directly around a redex made
       EvaluatorStep.persist raise "exp_idx: e1 not found in e2", crashing
       the stepper. Every step offered along the way must persist and
       refresh back to itself. */
    test_case(
      "Steps under a pause filter persist and refresh (#2331)", `Quick, () => {
      check(
        dhexp_typ,
        "fac(3) = 12",
        parse_exp("12"),
        step_through(
          ~on_state=
            (exp, steps) =>
              List.iter(steps, ~f=check_refreshes_to_itself(exp)),
          pause_fac_program("fac(3)"),
        ),
      )
    }),
    /* `nth_exp` must invert `exp_idx` for every subexpression, including
       equal-up-to-wrapper occurrences (siblings, and a `pause` filter
       directly around a redex, #2331). Checked on every state along the
       evaluation of a program with a `pause` filter. */
    test_case(
      "nth_exp inverts exp_idx on every subexpression (#2331)",
      `Quick,
      () => {
        let check_all = (e: Exp.t) => {
          let subs = ref([]);
          let _ =
            Exp.map_term(
              ~f_exp=
                (cont, sub) => {
                  subs := [sub, ...subs^];
                  cont(sub);
                },
              e,
            );
          List.iter(subs^, ~f=sub =>
            check(
              bool,
              "nth_exp (exp_idx sub e) returns sub",
              true,
              switch (ProofHacks.nth_exp(sub, ProofHacks.exp_idx(sub, e), e)) {
              | Some(found) => Id.equal(Exp.rep_id(found), Exp.rep_id(sub))
              | None => false
              },
            )
          );
        };
        let _ =
          step_through(
            ~on_state=(exp, _) => check_all(exp),
            pause_fac_program("fac(3) + fac(3)"),
          );
        ();
      },
    ),
    /* Issue #2790: substituting into a mismatched annotation leaves the
       copied term under an Asc wrapper that equals it up to ascriptions.
       Every offered step must still persist and refresh to itself. */
    test_case(
      "Steps inside a substituted ascription persist",
      `Quick,
      () => {
        let exp = elaborate(parse_exp("let x : Bool = 1 + 1 in x"));
        let exp =
          switch (
            List.find(
              ~f=
                (step: EvaluatorStep.step) =>
                  String.equal(
                    Transition.stepper_justification(
                      EvaluatorStep.get_step_kind(step),
                    ),
                    Transition.stepper_justification(LetBind("x")),
                  ),
              offered_steps(exp),
            )
            |> Option.bind(~f=EvaluatorStep.take_step)
          ) {
          | Some(exp) => exp
          | None => fail("expected a LetBind(x) step")
          };
        let steps = offered_steps(exp);
        check(bool, "steps are offered", false, List.is_empty(steps));
        List.iter(steps, ~f=check_refreshes_to_itself(exp));
      },
    ),
    /* exp_idx and nth_exp must stay inverse on nested occurrences: in
       `(1 : Int) : Int`, both ascriptions, the parentheses and the literal
       all equal `1` up to ascriptions, and are indexed in pre-order. */
    test_case(
      "exp_idx and nth_exp round-trip on nested ascriptions",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let literal = Exp.int(1);
        let inner = Exp.asc(literal, Typ.int());
        let parens = Exp.parens(inner);
        let root = Exp.asc(parens, Typ.int());
        let pre_order = [root, parens, inner, literal];
        let nth_id = i =>
          ProofHacks.nth_exp(literal, i, root)
          |> Option.map(~f=Language.Exp.rep_id);
        List.iteri(
          pre_order,
          ~f=(i, node) => {
            check(int, "exp_idx", i, ProofHacks.exp_idx(node, root));
            check(
              option(id_testable),
              "nth_exp returns the same node",
              Some(Language.Exp.rep_id(node)),
              nth_id(i),
            );
          },
        );
        check(
          option(id_testable),
          "there are no other occurrences",
          None,
          nth_id(List.length(pre_order)),
        );
      },
    ),
  ],
);
