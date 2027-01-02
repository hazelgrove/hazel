open Language;
open Test_Evaluator_Prelude;
open Alcotest;
open Poly;

let replace_int_lit = Test_Evaluator_Incremental.replace_int_lit;

let qcheck_evaluator_does_not_crash_test = {
  let limited = QuickAndSlow.aim("evaluations reaching the step limit");
  QuickAndSlow.law(
    ~aims=[limited],
    ~quick=30,
    ~count=1000,
    ~slow_cases=QCheck_Util.arb_exp_full(),
    "Evaluator does not crash",
    QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
    exp => {
      let (_, elab) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
      switch (
        Evaluator.evaluate_and_limit(
          ~env=Builtins.env_init,
          ~step_limit=10000,
          elab,
        )
      ) {
      | LimitedCompleted(_) => true
      /* Arbitrary expressions can diverge. A clean stop is a result. */
      | StepLimitExceeded =>
        QuickAndSlow.reach(limited);
        true;
      };
    },
  );
};

/* Results compared up to alpha-equivalence and leftover ascriptions. The two
   forms agree on neither: a let ascribes the value once more than an
   ascription does (`():T:T` against `():T`), and substituting its binder can
   rename binders inside the value. */
let testable_ignoring_ascriptions =
  testable(
    Fmt.using(QCheck_Util.show_core_exp, Fmt.string),
    Equality.ignoring_ascriptions.exp,
  );

type stepped = {
  elaborated: Exp.t,
  /* None if the evaluator took too many steps */
  evaluated: option(Exp.t),
  /* None if the stepper did, or the evaluator with no fault; alone if the
     evaluator runs on where the stepper does not */
  stepped: option(Exp.t),
};

/* The results of the evaluator and of the stepper, if the evaluator needs at
   most `max_steps`: the stepper takes far longer for each. */
let evaluated_and_stepped = (~max_steps, ~choose=?, uexp: Exp.t): stepped => {
  let elaborated = elaborate(uexp);
  let evaluate = (~step_limit) =>
    Evaluator.evaluate_and_limit(
      ~env=Builtins.env_init,
      ~step_limit,
      elaborated,
    );
  let step = (~max_size=?, ~step_limit, ()) => {
    /* As StepperView does. */
    let program = Substitution.in_exp(Builtins.env_init, elaborated);
    switch (
      full_small_step_reduction(~step_limit, ~max_size?, ~choose?, program)
    ) {
    | LimitedCompleted((stepped, _)) => Some(stepped)
    | StepLimitExceeded => None
    };
  };
  let too_long = {
    elaborated,
    evaluated: None,
    stepped: None,
  };
  /* The evaluator's limit is of its bounces, many for each step. */
  let step_limit = 100 * max_steps;
  switch (evaluate(~step_limit)) {
  | LimitedCompleted((evaluated, { step_count, _ }))
      when step_count <= max_steps => {
      elaborated,
      evaluated: Some(evaluated),
      /* The two do not count alike, but neither takes many times as many. */
      stepped: step(~step_limit=10 * max_steps, ()),
    }
  | LimitedCompleted(_) => too_long
  /* With CHOOSE the stepper may well finish where the evaluator does not, as a
     definition that runs on may not be needed. */
  | StepLimitExceeded when Option.is_some(choose) => too_long
  | StepLimitExceeded =>
    /* Fewer steps, as most of these programs have no end, and many grow. */
    switch (step(~max_size=10000, ~step_limit=max_steps, ())) {
    | None => too_long
    | Some(_) as stepped =>
      /* It may only have needed more bounces for a step than most. */
      switch (evaluate(~step_limit=10 * step_limit)) {
      | LimitedCompleted(_) => too_long
      | StepLimitExceeded => {
          elaborated,
          evaluated: None,
          stepped,
        }
      }
    }
  };
};

/* How many programs a law of the stepper compared, and how many took too long
   to; of each, those that leave a quantifier out. */
type compared = {
  aims: list(QuickAndSlow.aim),
  count: stepped => unit,
};
let count_compared = (): compared => {
  let both = (~minimum=0, what) => (
    QuickAndSlow.aim(~minimum, what),
    QuickAndSlow.aim(what ++ " with a quantifier left out"),
  );
  let (compared, compared_left_out) = both(~minimum=100, "compared");
  let (too_long, too_long_left_out) = both("too long");
  {
    aims: [compared, compared_left_out, too_long, too_long_left_out],
    count: ({ elaborated, stepped, _ }) => {
      let (all, left_out) =
        Option.is_some(stepped)
          ? (compared, compared_left_out) : (too_long, too_long_left_out);
      QuickAndSlow.reach(all);
      if (Test_ImplicitQuantificationLaws.inserts(elaborated)) {
        QuickAndSlow.reach(left_out);
      };
    },
  };
};

/* With the casts that are left, as they are. */
let check_same_result = (~parts=Fn.id, stepped, evaluated) =>
  check(
    testable_core_exp,
    "Small step reduction and big step reduction are equal",
    parts(stepped),
    parts(evaluated),
  );

/* The result without the parts that are not evaluated: the bodies of functions
   and what is left out as long as something is undecided. */
let evaluated_parts = (result: Exp.t): Exp.t => {
  let not_run: Exp.t = Exp.fresh(EmptyHole);
  let f_exp = (continue: Exp.t => Exp.t, e: Exp.t): Exp.t =>
    switch (e.term) {
    | Fun(p, _, t, name) => {
        ...e,
        term: Fun(p, not_run, t, name),
      }
    | TypFun(tp, _, name) => {
        ...e,
        term: TypFun(tp, not_run, name),
      }
    | FixF(p, _, env) => {
        ...e,
        term: FixF(p, not_run, env),
      }
    /* These propositions have no step. An earlier substitution can
       have put a definition or its value into one. */
    | Theorem(p, _, _) => {
        ...e,
        term: Theorem(p, not_run, not_run),
      }
    | Forall(p, _) => {
        ...e,
        term: Forall(p, not_run),
      }
    | If(condition, _, _) =>
      continue({
        ...e,
        term: If(condition, not_run, not_run),
      })
    | Match(scrutinee, rules) =>
      continue({
        ...e,
        term:
          Match(scrutinee, List.map(rules, ~f=((p, _)) => (p, not_run))),
      })
    | Let(p, definition, _) =>
      continue({
        ...e,
        term: Let(p, definition, not_run),
      })
    | BinOp(Bool(_) as op, left, _) =>
      continue({
        ...e,
        term: BinOp(op, left, not_run),
      })
    /* The parts of any other form that is left are evaluated. */
    | _ => continue(e)
    };
  Exp.map_term(~f_exp, result);
};

/* A type function of these programs is always one, so each application is taken.
   Without this the laws would hold if no `typfun` were put in where a quantifier
   is left out: both forms would stop at the application. */
let check_type_applications_taken = (result: Exp.t): unit => {
  let f_exp = (continue, e: Exp.t) =>
    switch (e.term) {
    | TypAp(_) =>
      failf(
        "a type application is left in %s",
        QCheck_Util.show_core_exp(result),
      )
    /* No other form is one. */
    | _ => continue(e)
    };
  ignore(Exp.map_term(~f_exp, evaluated_parts(result)));
};

/* The evaluator keeps what variables stand for in environments, the stepper
   puts it in their place: they agree only if every part of a program sees the
   variables that it was written among. */
let stepper_law =
    (~quick, ~count, ~slow_cases=?, ~check_result=ignore, name, programs) => {
  let compared = count_compared();
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~slow_cases?,
    ~aims=compared.aims,
    "Evaluator and stepper are consistent: " ++ name,
    programs,
    exp => {
      let result = evaluated_and_stepped(~max_steps=300, exp);
      compared.count(result);
      switch (result) {
      | { evaluated: Some(evaluated), stepped: Some(stepped), _ } =>
        check_same_result(stepped, evaluated);
        check_result(evaluated);
      | { evaluated: Some(_), stepped: None, _ } =>
        fail("the stepper took too many steps")
      | { evaluated: None, stepped: Some(_), _ } =>
        fail("the evaluator took too many steps, and the stepper did not")
      | { evaluated: None, stepped: None, _ } => ()
      };
      true;
    },
  );
};

/* The user can take any of the steps that are offered: also put a definition in
   the place of its name before it has its value. Then it is evaluated at each
   use, and one that is in a function's body is not, so the results are compared
   without these; `stepper_law` compares them. The steps are drawn from `seed`. */
let any_step_law =
    (~quick, ~count, ~slow_programs=?, ~check_result=ignore, name, programs) => {
  let compared = count_compared();
  let other =
    QuickAndSlow.aim(~minimum=5, "took a step that is not the first");
  let cases = programs =>
    QCheck.(
      pair(programs, make(~print=Print.int, Gen.int_bound(1_000_000)))
    );
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~slow_cases=?Option.map(slow_programs, ~f=cases),
    ~aims=compared.aims @ [other],
    "Whichever offered step is taken, the result is the evaluator's: " ++ name,
    cases(programs),
    ((exp, seed)) => {
      let others = ref(0);
      let choose = choose_step(seed, others);
      let result = evaluated_and_stepped(~max_steps=300, ~choose, exp);
      compared.count(result);
      switch (result) {
      | { evaluated: Some(evaluated), stepped: Some(stepped), _ } =>
        if (others^ > 0) {
          QuickAndSlow.reach(other);
        };
        check_same_result(~parts=evaluated_parts, stepped, evaluated);
        check_result(evaluated);
      /* What is put in many places before it has its value can take any number
         of steps. */
      | { evaluated: None, _ }
      | { stepped: None, _ } => ()
      };
      true;
    },
  );
};

/* The two reductions can choose different names for a repeated binder.
   Make the body read that name, with a single binder as a control. */
let binding_uses = {
  open IdTagged.FreshGrammar;
  open QCheck.Gen;
  let gen = {
    let* name = MenhirParser.AST.gen_ident;
    let pat = () => Pat.var(name);
    let use = Exp.var(name);
    oneof_list([
      Exp.forall(pat(), use),
      Exp.forall(Pat.ap(pat(), pat()), use),
      Exp.fn(Pat.cons(pat(), pat()), use, None, None),
    ]);
  };
  QCheck.make(~print=QCheck_Util.show_core_exp, gen);
};

/* Start the stepper at the elaboration itself. Substituting the builtins
   first can rename the binder before either reduction is compared. */
let agrees_on_binders = program => {
  check_evaluator_stepper_consistent(
    ~step_limit=20,
    ~testable=testable_core_exp,
    ~msg="the reductions agree up to renaming",
    ~require_comparison=true,
    program,
  );
  true;
};

let stepper_laws = {
  let programs =
    Programs.arb({
      ...Programs.running,
      shadows: true,
      size: 2,
    });
  /* A result that waits for a value keeps the variables of what is left. Among
     expressions of every form such a part seldom reads a bound name. */
  let stuck_programs =
    Programs.arb({
      ...Programs.running,
      shadows: true,
      stuck: true,
      size: 2,
    });
  /* Mostly ill typed, and with a name twice in a pattern (#2128) */
  let expressions = QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ());
  let deep_expressions = QCheck_Util.arb_exp_full();
  /* About one in 100 shows it where a recursive call sees the variables of its
     caller (#3182). */
  stepper_law(
    ~quick=1,
    ~count=600,
    ~check_result=check_type_applications_taken,
    "programs that run",
    programs,
  )
  @ QuickAndSlow.law(
      ~quick=10,
      ~count=100,
      "Evaluator and stepper agree on uses of single and repeated binders",
      binding_uses,
      agrees_on_binders,
    )
  @ stepper_law(
      ~quick=1,
      ~count=300,
      "programs with parts that get no value",
      stuck_programs,
    )
  @ stepper_law(
      ~quick=30,
      ~count=1000,
      ~slow_cases=deep_expressions,
      "any expressions",
      expressions,
    )
  @ any_step_law(
      ~quick=1,
      ~count=600,
      ~check_result=check_type_applications_taken,
      "programs that run",
      programs,
    )
  @ any_step_law(
      ~quick=40,
      ~count=1000,
      ~slow_programs=deep_expressions,
      "any expressions",
      expressions,
    );
};

let known_faults = {
  let steps_to_its_value = src =>
    switch (evaluated_and_stepped(~max_steps=100, parse_exp(src))) {
    | { evaluated: Some(evaluated), stepped: Some(stepped), _ } =>
      Alcotest.equal(testable_core_exp, stepped, evaluated)
    | { evaluated: None, _ }
    | { stepped: None, _ } => false
    };
  [
    regression("a theorem without a name keeps its variables", () =>
      steps_to_its_value("let y = 1 in theorem _ = y in y")
    ),
    regression("a forall keeps its variables", () =>
      steps_to_its_value("let y = 1 in forall x -> y")
    ),
  ];
};

/* Besides the type on the term itself, recheck what the editor
   shows after a step on these incomplete programs. */
let recheck_steps = [
  test_case("A hole stepped into an argument stays a hole", `Quick, () =>
    one_step_preserves("()(_, fix _ -> _, _, `a`)")
  ),
  test_case("a hole in a tuple keeps its explicit nonlabel", `Quick, () =>
    List.iter(
      [
        "_=?, ()",
        "_=?, _=1",
        "_=?, _=?",
        "_=?, a=1",
        "_=1, ?",
        "(_=?) ... (_=1)",
        "(a=1) ... (_=?)",
      ],
      ~f=one_step_preserves,
    )
  ),
  test_case("a step keeps the list type in a column projection", `Quick, () =>
    List.iter(
      [
        "[(), []].x",
        "[(), [1]].x",
        "[(), 1].x",
        "[true, []].x",
        "[(x=1), []].x",
      ],
      ~f=one_step_preserves,
    )
  ),
];

type pattern_equivalence = {
  ascription: Exp.t,
  let_form: Exp.t,
  ascription_result: Evaluator.limited_result,
  let_result: Evaluator.limited_result,
};

/* Evaluate `e : T` and `let x : T = e in x`, for an x not free in e, each
   where `around` puts it, below the definitions that T reads. A let
   whose definition is function-shaped (e.g. `(fun ...). (...)`) at an
   arrow-like or unknown type is recursive, so binding a name e mentions would
   turn e's free reference into a self-reference: the let form then loops where
   the ascription stops on the free variable (#3339). */
let evaluate_pattern_equivalence =
    (~around=Fn.id, e: Exp.t, typ: Typ.t): pattern_equivalence => {
  let x = Var.free_name("x", Exp.free_vars(e));
  let (ascription, let_form) =
    IdTagged.FreshGrammar.(
      around(Exp.asc(e, typ)),
      around(Exp.let_(Pat.asc(Pat.var(x), typ), e, Exp.var(x))),
    );
  // The let-bound form only needs a constant number of extra steps over
  // the ascription, so the second evaluation gets the first's limit plus
  // a fixed allowance. Anything the first completes within the limit must
  // then complete here too, so overhead that grew with the value or type
  // size would show up as a failure. The small limit avoids retaining up
  // to a million steps of intermediates per case (which pushed the run
  // toward node's heap limit; #2397).
  let step_limit = 10000;
  let let_overhead_steps = 100;
  let evaluate = (~step_limit, elab) =>
    Evaluator.evaluate_and_limit(~env=Builtins.env_init, ~step_limit, elab);
  let elaborated_ascription = elaborate(ascription);
  let let_result =
    evaluate(
      ~step_limit=step_limit + let_overhead_steps,
      elaborate(let_form),
    );
  let ascription_result =
    switch (evaluate(~step_limit, elaborated_ascription), let_result) {
    // The let form may finish using the allowance the ascription never
    // got. The ascription needs at most a constant number of steps more
    // than the let form (its casts can stack where the let's merge), so
    // give it the let form's budget plus the same allowance and compare
    // rather than skip: if it still runs out, the two diverge.
    | (StepLimitExceeded, LimitedCompleted(_)) =>
      evaluate(
        ~step_limit=step_limit + 2 * let_overhead_steps,
        elaborated_ascription,
      )
    | (StepLimitExceeded as result, StepLimitExceeded)
    | (LimitedCompleted(_) as result, LimitedCompleted(_) | StepLimitExceeded) => result
    };
  {
    ascription,
    let_form,
    ascription_result,
    let_result,
  };
};

/* Check that `e : T` and `let x : T = e in x` agree. Nothing is caught here:
   a mismatch, or an exception from either form, fails the caller. When both
   forms run out of steps there is nothing to compare, which
   `require_comparison` makes a failure too. */
let check_pattern_equivalence =
    (
      ~on_limit=() => (),
      ~around=?,
      ~require_comparison: bool,
      e: Exp.t,
      typ: Typ.t,
    )
    : unit => {
  let { ascription, let_form, ascription_result, let_result } =
    evaluate_pattern_equivalence(~around?, e, typ);
  let inputs =
    Printf.sprintf(
      "`%s` and `%s`",
      QCheck_Util.show_core_exp(ascription),
      QCheck_Util.show_core_exp(let_form),
    );
  switch (ascription_result, let_result) {
  | (
      LimitedCompleted((ascription_value, _)),
      LimitedCompleted((let_value, _)),
    ) =>
    check(
      testable_ignoring_ascriptions,
      inputs ++ " evaluate to the same result",
      ascription_value,
      let_value,
    )
  | (StepLimitExceeded, StepLimitExceeded) =>
    on_limit();
    if (require_comparison) {
      failf("%s both exceeded the step limit: nothing was compared", inputs);
    };
  | (LimitedCompleted(_), StepLimitExceeded) =>
    failf(
      "%s: the let form exceeded the step limit the ascription completed within",
      inputs,
    )
  | (StepLimitExceeded, LimitedCompleted(_)) =>
    failf(
      "%s: the ascription exceeded the step limit the let form completed within",
      inputs,
    )
  };
};

/* Whether `let x : typ = e` quantifies `typ` over its free lowercase names, as
   the ascription `e : typ` does not. */
let is_quantified_by_let = (typ: Typ.t): bool =>
  switch (
    ImplicitQuantification.bound_here(
      ~ctx=Ctx.empty,
      ~def=None,
      Pat.fresh(Asc(Pat.fresh(Var("x")), typ)),
    )
  ) {
  | Annotation(_) => true
  | Nothing
  | Definition(_) => false
  };

let qcheck_pattern_equivalence_test = {
  let quantified = QuickAndSlow.aim("annotations generalized only by let");
  let limited = QuickAndSlow.aim("both evaluations reached their limit");
  QuickAndSlow.law(
    ~quick=10,
    ~count=1000,
    ~aims=[quantified, limited],
    ~slow_cases=
      QCheck.pair(QCheck_Util.arb_exp_full(), QCheck_Util.arb_typ_full()),
    "Pattern equivalence",
    QCheck.pair(
      QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
      QCheck_Util.arb_typ_full(~fuel=2, ~size=5, ()),
    ),
    ((e, typ)) => {
      /* Generalization changes the meaning of the annotation. */
      if (is_quantified_by_let(typ)) {
        QuickAndSlow.discard(quantified);
      };
      check_pattern_equivalence(
        ~on_limit=() => QuickAndSlow.discard(limited),
        ~require_comparison=false,
        e,
        typ,
      );
      true;
    },
  );
};

/* `form` where the program made of `definitions` ends. */
let below = (definitions: string, form: Exp.t): Exp.t => {
  let here = "here";
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | Var(x) when String.equal(x, here) => form
        /* Every other expression is one of the definitions. */
        | _ => continue(e)
        },
    Programs.parse(definitions ++ here),
  );
};

/* A value ascribed a type that it has is what a let with that annotation gives. */
let ascription_is_annotated_let = ({ types, typ, value, _ }: Programs.typed) => {
  check_pattern_equivalence(
    ~around=below(types),
    ~require_comparison=true,
    Programs.parse(value),
    Test_Statics_Prelude.parse_typ(typ),
  );
  true;
};

/* An arbitrary type seldom fits an arbitrary expression, and then the cast to it
   has little to do. Here the type is one of the value's, by an alias or not. */
let typed_pattern_equivalence =
  QuickAndSlow.law(
    ~quick=2,
    ~count=300,
    "Pattern equivalence: typed values",
    QCheck.make(
      ~print=
        ({ types, typ, value, _ }: Programs.typed) =>
          types ++ value ++ " : " ++ typ,
      Programs.gen_typed({
        ...Programs.running,
        shadows: true,
        quantifiers: false,
      }),
    ),
    ascription_is_annotated_let,
  );

/* #3339: the definition is function-shaped and mentions `x`, so a let binding
   `x` itself would capture it and loop. */
let pattern_equivalence_free_variable_test =
  test_case(
    "Pattern equivalence: the let does not capture the definition's free variable",
    `Quick,
    () =>
    check_pattern_equivalence(
      ~require_comparison=true,
      parse_exp("(fun () -> ()). (eval() in x)"),
      IdTagged.FreshGrammar.Typ.(arrow(prod([]), prod([]))),
    )
  );

/* A let's definition and an ascription's body are lifted alike into a tuple
   type of one labeled entry, or, where it is a recursive type, are not. */
let pattern_equivalence_singleton_label_test =
  test_case(
    "Pattern equivalence at a singleton labeled tuple type",
    `Quick,
    () => {
      open IdTagged.FreshGrammar;
      let field = Typ.labeled("i", Typ.int());
      let labeled = Typ.prod_entries([field]);
      List.iter(
        [
          ("1", labeled),
          ("1", Typ.prod_entries([field, field])),
          ("1", Typ.rec_(TPat.var("t"), labeled)),
          ("(1 : ?)", labeled),
          ("((i=1) : ?)", labeled),
          ("y", labeled),
          ("?", labeled),
        ],
        ~f=((e, typ)) =>
        check_pattern_equivalence(
          ~require_comparison=true,
          parse_exp(e),
          typ,
        )
      );
    },
  );

/* 2782/F114: the let put a definition without parentheses in the order of its
   type before statics did, which then took the other of two entries with one
   label for the one that is not a repeat. */
let pattern_equivalence_repeated_label_test =
  test_case("Pattern equivalence with a label twice", `Quick, () =>
    IdTagged.FreshGrammar.(
      check_pattern_equivalence(
        ~require_comparison=true,
        parse_exp("(), y=[], y=[1], ()"),
        Typ.prod_entries([
          Unlabeled(Typ.prod([])),
          Unlabeled(Typ.prod([])),
          Unlabeled(Typ.prod([])),
          Typ.labeled("y", Typ.prod([])),
        ]),
      )
    )
  );

/* #3405: at a projection that has no field, recursive or not, both forms give
   the fix's body in the tuple that the fix's binder says it is. The let used to
   leave it out, with the cast around it. */
let pattern_equivalence_projection_test =
  test_case(
    "Pattern equivalence at a projection without a known field", `Quick, () => {
    IdTagged.FreshGrammar.(
      List.iter(
        [
          Label.empty_hole(),
          Label.invalid("()"),
          Label.explicit_non_label(),
          Label.label("x"),
        ],
        ~f=label => {
          let projection = Typ.prod_projection(Typ.prod([]), label);
          List.iter(
            [projection, Typ.rec_(TPat.var("x"), projection)], ~f=typ =>
            check_pattern_equivalence(
              ~require_comparison=true,
              parse_exp("fix (x=_) -> []"),
              typ,
            )
          );
        },
      )
    )
  });

/* An ill-kinded annotation that names no type function is `?`, as one written
   `?` is. The let took it for no annotation, and analyzed the rest of the list
   at the type of its head: with a hole there, both forms give the fix's body in
   the tuple that its binder says it is. */
let pattern_equivalence_ill_kinded_test =
  test_case("Pattern equivalence at an ill-kinded annotation", `Quick, () =>
    List.iter(["(+ A)(())", "Int(Int)", "?"], ~f=typ =>
      check_pattern_equivalence(
        ~require_comparison=true,
        parse_exp("? :: (fix (x=()) -> ())"),
        Test_Statics_Prelude.parse_typ(typ),
      )
    )
  );

/* Neither form runs casts inside an undecided branch, so both leave the
   pushed casts in place under a let, sequence, or case. */
let pattern_equivalence_undecided_test =
  test_case(
    "Pattern equivalence with casts under a let that is never run", `Quick, () =>
    List.iter(
      [
        "let _ = ? in typfun ? -> ?",
        "?; typfun ? -> ?",
        "case ? | _ => typfun ? -> ? end",
      ],
      ~f=body =>
      check_pattern_equivalence(
        ~require_comparison=true,
        parse_exp("if [] then " ++ body ++ " else []"),
        Test_Statics_Prelude.parse_typ("poly (?, ?) -> ()"),
      )
    )
  );

/* A branch of unknown type is cast to the type the branches meet at, which
   the program may know by an alias. The cast must do what it does under the
   type the alias stands for, which for a value of that type is nothing: the
   evaluator has no context to look an alias up in, so one left in a cast
   leaves the value stuck behind it. */
let cast_to_alias_law = {
  let compared = QuickAndSlow.aim(~minimum=100, "compared");
  let named = QuickAndSlow.aim(~minimum=20, "with an alias in the type");
  let of_module = QuickAndSlow.aim(~minimum=1, "with one of a module");
  /* One that is stuck, as at a label that is a hole, can have casts in it, and
     keeps another around it. */
  let has_cast =
    Programs.has(
      fun
      | Asc(_) => true
      /* No other form is a cast. */
      | _ => false,
    );
  QuickAndSlow.law(
    ~quick=2,
    ~count=300,
    ~aims=[compared, named, of_module],
    "A branch cast to a type alias gives the branch's value",
    QCheck.make(
      ~print=
        ({ types, typ, value, other, _ }: Programs.typed) =>
          types ++ value ++ " and " ++ other ++ " : " ++ typ,
      Programs.gen_typed({
        ...Programs.running,
        shadows: true,
        quantifiers: false,
      }),
    ),
    ({ types, typ, value, other, alone }) => {
      let result = src => evaluate(elaborate(Programs.parse(src)));
      let expected = result(alone);
      if (!has_cast(expected)) {
        QuickAndSlow.reach(compared);
        if (Str.string_match(Str.regexp(".*[TU][0-9]*"), typ, 0)) {
          QuickAndSlow.reach(named);
        };
        if (String.is_substring(typ, ~substring="L.")) {
          QuickAndSlow.reach(of_module);
        };
        check(
          testable_exp(~ignore_constructor_types=true, ()),
          "the branch's value",
          expected,
          result(
            Printf.sprintf(
              "%slet known : %s = %s in\nlet unknown : ? = %s in\nif true then unknown else known",
              types,
              typ,
              other,
              value,
            ),
          ),
        );
      };
      true;
    },
  );
};

/* The literals and the unary and binary operators in a term, in order. */
let kinds_decided = (exp: Exp.t): list(string) => {
  let found = ref([]);
  let note = decided => found := [decided, ...found^];
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          | Atom(atom) => note(Atom.show(atom))
          | UnOp(op, _) => note(Operators.show_op_un(op))
          | BinOp(op, _, _) => note(Operators.show_op_bin(op))
          /* nothing else has a kind of number */
          | _ => ()
          };
          continue(e);
        },
      ~f_pat=
        (continue, p) => {
          switch (p.term) {
          | Atom(atom) => note(Atom.show(atom))
          /* as in an expression */
          | _ => ()
          };
          continue(p);
        },
      exp,
    );
  List.rev(found^);
};

/* What kind of number a literal or an operator is of, is decided once, when
   the program is elaborated. Checking the elaboration again, or what steps
   make of it, decides nothing. In each random program the variables stand for
   `number`, and Float is written for Int, so a step puts literals where
   another type is expected of them. */
let numbers_are_decided_once_test =
    (~speed_level, ~count, ~number, ~steps, name, bodies) => {
  let number = lazy(parse_exp(number));
  QCheck_alcotest.to_alcotest(
    ~speed_level,
    QCheck.Test.make(
      ~name,
      ~count,
      bodies,
      body => {
        let body =
          Exp.map_term(
            ~f_exp=
              (continue, e) =>
                switch (e.term) {
                | Var(_) => IdTagged.FreshGrammar.Exp.var("n")
                /* any other expression is kept */
                | _ => continue(e)
                },
            ~f_typ=
              (continue, ty) =>
                switch (ty.term) {
                | Atom(Int) => IdTagged.FreshGrammar.Typ.float()
                /* any other type is kept */
                | _ => continue(ty)
                },
            body,
          );
        let program =
          IdTagged.FreshGrammar.(
            Exp.let_(Pat.var("n"), Lazy.force(number), body)
          );
        let rec keeps_kinds = (~steps, term: Exp.t) => {
          let (_, again) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(None), term);
          let before = kinds_decided(term);
          let after = kinds_decided(again);
          if (!List.equal(String.equal, before, after)) {
            failf(
              "kinds in %s changed from [%s] to [%s]",
              QCheck_Util.show_core_exp(term),
              String.concat(~sep=", ", before),
              String.concat(~sep=", ", after),
            );
          };
          if (steps > 0) {
            Option.iter(
              single_step(term),
              ~f=keeps_kinds(~steps=steps - 1),
            );
          };
        };
        keeps_kinds(~steps, elaborate(program));
        true;
      },
    ),
  );
};

/* The first draw of the deeper programs takes more than a second. */
let numbers_are_decided_once_tests = [
  numbers_are_decided_once_test(
    ~speed_level=`Quick,
    ~count=40,
    ~number="1",
    ~steps=1,
    "Checking a term again changes no literal and no operator",
    QCheck_Util.arb_exp_full(~fuel=2, ()),
  ),
  numbers_are_decided_once_test(
    ~speed_level=`Slow,
    ~count=500,
    ~number="1",
    ~steps=1,
    "Checking a term again changes no literal and no operator, in deeper programs",
    QCheck_Util.arb_exp_full(),
  ),
  /* Of a number of unknown type, a cast says the kind, and steps move it. */
  numbers_are_decided_once_test(
    ~speed_level=`Slow,
    ~count=500,
    ~number="1.5 : ?",
    ~steps=12,
    "Checking a term again after each step changes no literal and no operator",
    QCheck_Util.arb_exp_full(),
  ),
];

/* The incremental evaluator: evaluating an edited program with the cache of the
   run before gives what evaluating it from scratch does. Both sides use the
   same elaboration, so that a difference is one of reuse. The edit keeps the
   ids of what it does not touch, as the editor does; without that nothing would
   be reused. */

let eval_limited =
    (~prev=IncrEval.empty, ~eval_info, ~step_limit, elab: Exp.t) =>
  Evaluator.evaluate_and_limit(
    ~step_limit,
    ~prev,
    ~eval_info,
    ~env=Builtins.env_init,
    elab,
  );

let no_comparison = (~require_comparison: bool, reason: string): unit =>
  if (require_comparison) {
    failf(
      "%s, so nothing was compared; re-minimize the counterexample",
      reason,
    );
  };

/* Every report belongs to the written test, including after reuse. */
let run_of = (ids, (result, state: EvaluatorState.t)): SameResults.run => {
  result,
  tests:
    List.map(TestMap.to_list(state.tests), ~f=((id, reports)) =>
      (
        {
          SameResults.key:
            Id.Set.mem(ids, id)
              ? Id.show(id) : fail("a test report has no source site"),
          name: () => "the test " ++ Id.show(id),
        },
        reports,
      )
    ),
};

/* An expression has the same depth, and the names it reads the same
   bindings, whether its entry is new or was reused. */
let same_dependencies =
    (fresh: IncrEval.dependencies, kept: IncrEval.dependencies): bool => {
  let read = ({ scope, names }: IncrEval.dependencies) =>
    Util.Maps.StringMap.filteri(scope.bindings, ~f=(~key as name, ~data as _) =>
      Util.VarMap.contains(names, name)
    )
    |> Util.Maps.StringMap.map(~f=(p: IncrEval.provenance) =>
         {
           ...p,
           flag: Clean,
         }
       );
  Int.equal(fresh.scope.depth, kept.scope.depth)
  && IncrEval.equal_reuse_map(
       ~same_typ=Equality.syntactic_with_annotations.typ,
       read(fresh),
       read(kept),
     );
};

/* The entries of two caches for one program */
let check_same_dependencies =
    (msg, ~fresh: EvaluatorState.incr_eval, kept: EvaluatorState.incr_eval) =>
  Id.Map.iteri(kept.entries, ~f=(~key as id, ~data as entry) =>
    switch (Id.Map.find(fresh.entries, id)) {
    | Some(now)
        when
          !same_dependencies(now.prev_dependencies, entry.prev_dependencies) =>
      failf(
        "%s: the kept entry of %s has other dependencies than a new one",
        msg,
        QCheck_Util.show_core_exp(entry.prev_program_term),
      )
    | Some(_)
    | None => ()
    }
  );

/* Runs the programs in turn, each with the cache of the run before it, and
   checks that each after the first gives what it gives from scratch, its test
   reports, probe samples and the dependencies in its cache included. Skips and `require_comparison` as above. */
let check_incremental_runs =
    (
      ~step_limit: int=10000,
      ~compared: option(ref(int))=?,
      ~same: option((Exp.t, Exp.t) => bool)=?,
      ~msg: string,
      ~require_comparison: bool,
      /* The programs are random. If the first takes more steps than the limit,
         there is nothing to compare, and the law draws another. An edit may
         make a program that does not end: then the programs after it are not
         run. */
      ~may_diverge=false,
      ~on_limit=() => (),
      /* Adjacent programs, the elaboration and state actually compared. */
      ~on_compared=(_, _, _, _) => (),
      runs: list((probes, Exp.t)),
    )
    : unit => {
  let no_comparison = no_comparison(~require_comparison);
  /* The previous program and its cache, if there was a previous run. */
  let rec go = (~prev, runs) =>
    switch (runs) {
    | [] => ()
    | [(probes, exp), ...rest] =>
      let (info_map, elab) =
        statics_with_probes(~check_entries=false, probes, exp);
      ProgramEntries.check_in_full_run(exp);
      let eval_info = eval_info_with_probes(probes, exp, info_map);
      let evaluate = (~prev=?, ()) =>
        eval_limited(~prev?, ~eval_info, ~step_limit, elab);
      switch (prev) {
      | None =>
        switch (evaluate()) {
        | StepLimitExceeded when may_diverge =>
          on_limit();
          QCheck.assume_fail();
        | StepLimitExceeded =>
          no_comparison("the unedited program did not evaluate to a result")
        | LimitedCompleted((_, state)) =>
          go(~prev=Some((exp, state.incr_eval)), rest)
        }
      | Some((before, prev)) =>
        switch (evaluate(), evaluate(~prev, ())) {
        | (
            LimitedCompleted((_, state_fresh) as fresh),
            LimitedCompleted((_, state_incr) as incremental),
          ) =>
          Option.iter(compared, ~f=incr);
          let ids = written_ids(exp);
          switch (
            SameResults.difference(
              ~same?,
              ~scratch=run_of(ids, fresh),
              run_of(ids, incremental),
            )
          ) {
          | None => ()
          | Some({ what, detail }) => failf("%s: %s: %s", msg, what, detail)
          };
          check_same_samples(
            msg,
            ids,
            EvaluatorState.get_probes(state_fresh),
            EvaluatorState.get_probes(state_incr),
          );
          check_same_dependencies(
            msg,
            ~fresh=state_fresh.incr_eval,
            state_incr.incr_eval,
          );
          on_compared(before, exp, elab, state_incr);
          go(~prev=Some((exp, state_incr.incr_eval)), rest);
        | (StepLimitExceeded, StepLimitExceeded) when may_diverge =>
          on_limit()
        | (StepLimitExceeded, StepLimitExceeded) =>
          no_comparison("neither evaluation finished after the edit")
        /* A reused result costs one step, so this run can end first. */
        | (StepLimitExceeded, LimitedCompleted(_)) =>
          on_limit();
          no_comparison("only the run that reuses results finished");
        | (LimitedCompleted(_), StepLimitExceeded) =>
          failf("%s: only the run from scratch finished", msg)
        }
      };
    };
  go(~prev=None, runs);
};

/* The same for one edit of `exp` */
let check_incremental_against_fresh =
    (
      ~step_limit=?,
      ~compared=?,
      ~same=?,
      ~msg,
      ~require_comparison,
      ~probes_before=no_probes,
      ~probes_after=no_probes,
      exp: Exp.t,
      edited: Exp.t,
    )
    : unit =>
  check_incremental_runs(
    ~step_limit?,
    ~compared?,
    ~same?,
    ~msg,
    ~require_comparison,
    [(probes_before, exp), (probes_after, edited)],
  );

/* The limit is one step less than the edited program takes from scratch. */
let reuse_ends_within_the_limit = () => {
  let exp =
    parse_exp(
      "let f = fun n -> if n == 0 then 0 else f(n - 1) in f(8) + f(3)",
    );
  let edited = replace_int_lit(~from=3, ~to_=7, exp);
  let work =
    Evaluator.evaluate_counting_work_limited(
      ~step_limit=10_000,
      ~env=Builtins.env_init,
      elaborate(edited),
    )
    |> Option.value_map(~default=0, ~f=snd);
  let limited = ref(0);
  check_incremental_runs(
    ~step_limit=work - 1,
    ~msg="a run that reuses results",
    ~require_comparison=false,
    ~on_limit=() => incr(limited),
    [(no_probes, exp), (no_probes, edited)],
  );
  check(int, "stopped at the limit once", 1, limited^);
};

/* Recursive lets, where incremental reuse needs the most care: a recursive definition's own name
   is bound by its fixpoint, while every other name it reads must still be
   tracked (an outer variable, an outer binding it shadows, a module's
   recursive member). Each template's literals take distinctive values so
   that each edit lands on the literal meant; every comparison must happen. */
let recursive_templates = [
  (
    "a recursive function",
    "let f = fun n -> if n == 0 then {a} else f(n - 1) + {b} in f({c})",
  ),
  (
    "an outer variable read inside the recursion",
    "let k = {a} in let go = fun i -> if i == 0 then k else go(i - 1) in go({c}) + {b}",
  ),
  (
    "an outer variable read in the base case",
    "let outer = {a} in let go = fun i -> if i == 0 then outer + {b} else go(i - 1) in go({c})",
  ),
  (
    "a recursive name shadowing an outer binding",
    "let go = {a} in let go = fun i -> if i == 0 then {b} else go(i - 1) in go({c})",
  ),
  (
    "a recursive helper inside a recursive function",
    "let f = fun n -> let g = fun m -> if m == 0 then {a} else g(m - 1) + 1 in if n == 0 then g({b}) else f(n - 1) in f({c})",
  ),
  (
    "a module's recursive member",
    "module M = { let sum = fun n -> if n == 0 then {a} else n + sum(n - 1); let k = {b} } in M.sum({c}) + M.k",
  ),
];

let fill = (template: string, a: int, b: int, c: int): string =>
  List.fold_left(
    [("{a}", a), ("{b}", b), ("{c}", c)],
    ~init=template,
    ~f=(s, (hole, v)) =>
    Str.global_replace(Str.regexp_string(hole), string_of_int(v), s)
  );

let incremental_recursive_lets_tests =
  List.map(recursive_templates, ~f=((name, template)) =>
    test_case(
      "Incremental eval agrees with fresh eval after a literal edit: " ++ name,
      `Quick,
      () =>
      List.iter(
        [(17, 23, 3), (17, 5, 4), (41, 23, 4), (41, 5, 3)],
        ~f=((a, b, c)) => {
          let exp = parse_exp(fill(template, a, b, c));
          List.iter([a, b, c], ~f=v =>
            check_incremental_against_fresh(
              ~msg=
                Printf.sprintf(
                  "%s, editing %d: incremental and fresh agree",
                  fill(template, a, b, c),
                  v,
                ),
              ~require_comparison=true,
              exp,
              replace_int_lit(~from=v, ~to_=v + 1, exp),
            )
          );
        },
      )
    )
  );

let literal_edit_test = (name, src) =>
  test_case(
    "Incremental eval agrees with fresh eval " ++ name,
    `Quick,
    () => {
      let exp = parse_exp(src);
      check_incremental_against_fresh(
        ~msg="Incremental eval and fresh eval agree",
        ~require_comparison=true,
        exp,
        Option.value_exn(ProgramEdits.increment_integer(-1, exp)),
      );
    },
  );

let literal_edit_tests = [
  /* Reusing the function must still reduce the call to a hole. */
  literal_edit_test(
    "when calling the function returned by an incomplete let",
    "(let ? = a in fun x -> ?)(0)",
  ),
  /* Only the cons head changes. Its tail stays stuck with the list cast. */
  literal_edit_test(
    "beside a cast pushed into a stuck cons tail",
    "(0, 0::(let true = ? in ?))",
  ),
  /* #2457: the program gets stuck on `let true = A`. The residual keeps `x`'s
     binding, which reuse must not lose. */
  literal_edit_test(
    "on a stuck result after a literal edit",
    "{ let x = (); let _ = 4; let true = A }",
  ),
  /* The two results are the same, but a comparison of literals that takes NaN
     as unequal to itself, as IEEE equality does, reports a disagreement. */
  literal_edit_test("beside a NaN after a literal edit", "(0, nan)"),
];

let rec finish_yielding = (~remaining_slices: int, evaluation) => {
  if (remaining_slices <= 0) {
    fail("Yielding evaluation did not complete");
  };
  switch (Evaluator.run_yielding_slice(~step_budget=1, evaluation)) {
  | EvaluationCompleted(value) => value
  | EvaluationYielded(evaluation) =>
    finish_yielding(~remaining_slices=remaining_slices - 1, evaluation)
  };
};

let rec finish_yielding_with_stream =
        (~remaining_slices: int, ~stream, evaluation) => {
  if (remaining_slices <= 0) {
    fail("Yielding evaluation did not complete");
  };
  switch (Evaluator.run_yielding_slice(~step_budget=1, evaluation)) {
  | EvaluationCompleted(value) =>
    let stream =
      IncrEval.add_stream(
        Evaluator.drain_streaming_outbox(evaluation).completed,
        stream,
      );
    (value, stream);
  | EvaluationYielded(evaluation) =>
    let stream =
      IncrEval.add_stream(
        Evaluator.drain_streaming_outbox(evaluation).completed,
        stream,
      );
    finish_yielding_with_stream(
      ~remaining_slices=remaining_slices - 1,
      ~stream,
      evaluation,
    );
  };
};

let yielding_evaluation_test =
  test_case(
    "Yielding evaluation resumes to the synchronous result",
    `Quick,
    () => {
      let (_, exp) =
        Statics.mk(
          CoreSettings.on,
          Builtins.ctx_init(Some(Int)),
          parse_exp("let x = 1 in let y = 2 in x + y"),
        );
      let (sync_exp, _) = Evaluator.evaluate(~env=Builtins.env_init, exp);
      let evaluation =
        Evaluator.start_yielding_evaluation(~env=Builtins.env_init, exp);
      let evaluation =
        switch (Evaluator.run_yielding_slice(~step_budget=1, evaluation)) {
        | EvaluationYielded(evaluation) => evaluation
        | EvaluationCompleted(_) =>
          fail("Expected yielding evaluation to yield with a one-step budget")
        };
      let (yielded_exp, _) =
        finish_yielding(~remaining_slices=1000, evaluation);
      check(dhexp_typ, "yielding evaluation result", sync_exp, yielded_exp);
    },
  );

let yielding_streaming_outbox_test =
  test_case(
    "Yielding evaluation streams completed incremental entries",
    `Quick,
    () => {
      let (info_map, exp) =
        Statics.mk(
          CoreSettings.on,
          Builtins.ctx_init(Some(Int)),
          parse_exp("let x = 1 in let y = x + 2 in y"),
        );
      let eval_info =
        EvalInfo.of_info_map(
          ~targets=Id.Map.empty,
          ~probe_all=false,
          info_map,
        );
      let evaluation =
        Evaluator.start_yielding_evaluation(
          ~eval_info,
          ~env=Builtins.env_init,
          exp,
        );
      let ((_, final_state), stream) =
        finish_yielding_with_stream(
          ~remaining_slices=1000,
          ~stream=IncrEval.empty,
          evaluation,
        );
      check(
        int,
        "streamed entry count matches final entries",
        Id.Map.length(final_state.incr_eval.entries),
        Id.Map.length(stream.entries),
      );
      check(
        bool,
        "every streamed id appears in final entries",
        true,
        Id.Map.for_alli(stream.entries, ~f=(~key as id, ~data as _) =>
          Id.Map.mem(final_state.incr_eval.entries, id)
        ),
      );
    },
  );

let rec yield_until_current = (~remaining_slices: int, evaluation) => {
  if (remaining_slices <= 0) {
    fail("Yielding evaluation did not produce a current outbox state");
  };
  switch (Evaluator.run_yielding_slice(~step_budget=1, evaluation)) {
  | EvaluationCompleted(_) =>
    fail("Expected yielding evaluation to yield before completion")
  | EvaluationYielded(evaluation) =>
    let outbox = Evaluator.drain_streaming_outbox(evaluation);
    switch (outbox.current) {
    | Some(_) => outbox
    | None =>
      yield_until_current(~remaining_slices=remaining_slices - 1, evaluation)
    };
  };
};

let yielding_streaming_current_state_test =
  test_case(
    "Yielding evaluation streams current partial state",
    `Quick,
    () => {
      let (info_map, exp) =
        Statics.mk(
          CoreSettings.on,
          Builtins.ctx_init(Some(Int)),
          parse_exp("let x = 1 + 2 in let y = x + 3 in y"),
        );
      let eval_info =
        EvalInfo.of_info_map(
          ~targets=Id.Map.empty,
          ~probe_all=false,
          info_map,
        );
      let evaluation =
        Evaluator.start_yielding_evaluation(
          ~eval_info,
          ~env=Builtins.env_init,
          exp,
        );
      let outbox = yield_until_current(~remaining_slices=1000, evaluation);
      switch (outbox.current) {
      | Some({ state, _ }) =>
        let collected = StreamCollector.collect_stream_state(outbox, exp);
        check(
          bool,
          "current state has dynamic work",
          true,
          state.step_count > 0,
        );
        check(
          bool,
          "collector includes current state",
          true,
          collected.step_count >= state.step_count,
        );
        check(
          bool,
          "current state does not recursively carry incr_eval",
          true,
          Id.Map.is_empty(state.incr_eval.entries),
        );
      | None => fail("Expected current outbox state")
      };
    },
  );

/* Regression: with probes off, stepped terms share Id.invalid (Exp.temp).
 * If outbox.current is keyed by that id, StreamCollector matches it against
 * its own walk temps and truncates — streamed test counts can go backwards
 * mid-run (e.g. 2 -> 1). current must stay keyed by a real program id. */
let rec check_streaming_tests_monotonic =
        (
          ~remaining_slices: int,
          ~prev_test_count: int,
          ~accumulated: IncrEval.outbox(EvaluatorState.t),
          ~eval_info,
          ~exp,
          evaluation,
        ) =>
  if (remaining_slices <= 0) {
    fail("Yielding evaluation did not complete");
  } else {
    switch (Evaluator.run_yielding_slice(~step_budget=1, evaluation)) {
    | EvaluationCompleted(_) =>
      let accumulated =
        IncrEval.merge_outbox(
          Evaluator.drain_streaming_outbox(evaluation),
          accumulated,
        );
      let collected = StreamCollector.collect_stream_state(accumulated, exp);
      List.length(TestMap.to_list(collected.tests));
    | EvaluationYielded(evaluation) =>
      let update = Evaluator.drain_streaming_outbox(evaluation);
      switch (update.current) {
      | Some({ id, _ }) =>
        check(
          bool,
          "current is never keyed by Id.invalid",
          false,
          Id.equal(id, Id.invalid),
        );
        check(
          bool,
          "current is keyed by a program id",
          true,
          Option.is_some(EvalInfo.find_opt(id, eval_info)),
        );
      | None => ()
      };
      let accumulated = IncrEval.merge_outbox(update, accumulated);
      let collected = StreamCollector.collect_stream_state(accumulated, exp);
      let test_count = List.length(TestMap.to_list(collected.tests));
      check(
        bool,
        "streamed test count is monotonic",
        true,
        test_count >= prev_test_count,
      );
      check_streaming_tests_monotonic(
        ~remaining_slices=remaining_slices - 1,
        ~prev_test_count=test_count,
        ~accumulated,
        ~eval_info,
        ~exp,
        evaluation,
      );
    };
  };

let yielding_streaming_current_id_invalid_race_test =
  test_case(
    "Stream collector current is not keyed by Id.invalid (probes off)",
    `Quick,
    () => {
      let (info_map, exp) =
        Statics.mk(
          CoreSettings.on,
          Builtins.ctx_init(Some(Int)),
          parse_exp(
            "test 1 == 1 end; test 2 == 2 end; test 3 == 3 end; test 4 == 4 end",
          ),
        );
      let eval_info =
        EvalInfo.of_info_map(
          ~targets=Id.Map.empty,
          ~probe_all=false,
          info_map,
        );
      let evaluation =
        Evaluator.start_yielding_evaluation(
          ~eval_info,
          ~env=Builtins.env_init,
          exp,
        );
      let final_count =
        check_streaming_tests_monotonic(
          ~remaining_slices=5000,
          ~prev_test_count=0,
          ~accumulated=IncrEval.empty_outbox,
          ~eval_info,
          ~exp,
          evaluation,
        );
      check(int, "all tests eventually stream", 4, final_count);
    },
  );

let list_label_hole_cast_test =
  test_case(
    "A list carrying a label hole keeps its cast in both evaluator and stepper",
    `Quick,
    () =>
    List.iter(
      [
        (
          "let f1 : (a -> (a -> a)) = fun js -> fun x3 : (a) -> x3 in f1@<[(a=ALFAExp, ?=String)]>([])([(a=of_alfa_exp 2 + 1 end, ?=\"s\")])",
          "[(a=of_alfa_exp 2 + 1 end, ?=\"s\"):(a=ALFAExp, ?=String)]",
        ),
        ("let x : [(?=Int)] = ([(?=1)] : ?) in x", "[(?=1):(?=Int)]"),
        (
          "let x : [(a=?, ?=Int)] = ([(a=1, ?=2)] : ?) in x",
          "[(a=1, ?=2):(a=Int, ?=Int)]",
        ),
      ],
      ~f=((src, expected)) => {
        let { evaluated, stepped, _ } =
          evaluated_and_stepped(~max_steps=300, parse_exp(src));
        switch (evaluated, stepped) {
        | (Some(evaluated), Some(stepped)) =>
          check_same_result(stepped, evaluated);
          check(
            testable_core_exp,
            "the stuck cast stays: " ++ src,
            parse_exp(expected),
            evaluated,
          );
        | (None, _)
        | (Some(_), None) => fail("did not finish: " ++ src)
        };
      },
    )
  );

let tests = (
  "Evaluator.Properties",
  [
    test_case(
      "Reuse may end within a limit that a run from scratch does not",
      `Quick,
      reuse_ends_within_the_limit,
    ),
    test_case(
      "A dynamic error hole keeps bindings that its contents mention",
      `Quick,
      () => {
        let exp =
          IdTagged.FreshGrammar.(
            Exp.let_(
              Pat.var("x"),
              Exp.int(1),
              Exp.dynamic_error_hole(Exp.var("x"), DivideByZero),
            )
          );
        switch (evaluated_and_stepped(~max_steps=20, exp)) {
        | { evaluated: Some(evaluated), stepped: Some(stepped), _ } =>
          check_same_result(stepped, evaluated)
        /* Both machines must finish the single binding and error. */
        | _ => fail("did not finish")
        };
      },
    ),
    test_case(
      "A divide-by-zero hole still wraps parenthesized unit",
      `Quick,
      () => {
        let exp =
          IdTagged.FreshGrammar.(
            Exp.dynamic_error_hole(Exp.parens(Exp.tuple([])), DivideByZero)
          );
        /* Semantic equality ignores parentheses. Check both results against
           the original error, including its wrapper and the division error. */
        let { evaluated, stepped, _ } =
          evaluated_and_stepped(~max_steps=20, exp);
        check(option(Test_DHExp.exp), "evaluator", Some(exp), evaluated);
        check(option(Test_DHExp.exp), "stepper", Some(exp), stepped);
      },
    ),
    test_case(
      "Blocked propositions keep their free variables bound", `Quick, () =>
      List.iter(
        [
          ("let y = ? in theorem _ = y in ()", false),
          ("let y = ? in forall x -> y", false),
          /* A recursive use needs the fixpoint itself in the blocked body. */
          ("fix x -> (theorem ? = y in x)", true),
          ("fix x -> (forall y -> x)", true),
        ],
        ~f=((source, recursive)) =>
        switch (evaluated_and_stepped(~max_steps=20, parse_exp(source))) {
        | { evaluated: Some(evaluated), stepped: Some(stepped), _ } =>
          check_same_result(stepped, evaluated);
          let fix =
            Exp.find_subterm(evaluated, ~f=e =>
              switch (e.term) {
              | FixF(_) => true
              | _ => false
              }
            );
          check(bool, source, recursive, Option.is_some(fix));
        | _ => fail(source)
        }
      )
    ),
    test_case(
      "A list element cast to ? may be an incomplete module", `Quick, () =>
      switch (
        evaluated_and_stepped(
          ~max_steps=25,
          parse_exp("let y = { ? } in [[], y]"),
        )
      ) {
      | { evaluated: Some(evaluated), stepped: Some(stepped), _ } =>
        check_same_result(stepped, evaluated)
      | _ => fail("did not finish")
      }
    ),
    yielding_evaluation_test,
    yielding_streaming_outbox_test,
    yielding_streaming_current_state_test,
    yielding_streaming_current_id_invalid_race_test,
    list_label_hole_cast_test,
  ]
  @ qcheck_evaluator_does_not_crash_test
  @ qcheck_pattern_equivalence_test
  @ typed_pattern_equivalence
  @ [
    pattern_equivalence_free_variable_test,
    pattern_equivalence_ill_kinded_test,
    pattern_equivalence_projection_test,
    pattern_equivalence_undecided_test,
    pattern_equivalence_repeated_label_test,
    pattern_equivalence_singleton_label_test,
  ]
  @ numbers_are_decided_once_tests
  @ cast_to_alias_law
  @ stepper_laws
  @ known_faults
  @ recheck_steps
  @ literal_edit_tests
  @ incremental_recursive_lets_tests,
);
