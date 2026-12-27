/* The central law of Hazel's types: a program without static errors and without
   unknown types never gets stuck. It ends in a value of its type, and on the way
   there each step keeps the type.

   - The program: any that statics finds no error in, whether Programs drew it
     so or an edit left it so. One with a hole, or with a type that is `?` as
     written or as statics leaves it, is left out: a hole may well stop a run,
     and a cast from `?` may fail while it runs, which is what they are for.
   - Its type: what statics says of it. `Test_Statics_ElabTypes.type_of` reads the
     type of an elaborated term, of a step and of a result alike, from what the
     term itself says: a function names its parameter's type, a list that of its
     elements, a constructor its own, and a module is a tuple with labels. The
     type may be more precise than the program's, not less, and no part may be of
     another type than its place takes. No cast may stand between two types that
     cannot agree.
   - A value: check ValueChecker, and also what it takes for done even when
     stuck. A cast that stays must be callable. A partial application needs a
     function and values for the arguments already given. A quotation must
     have resolved its abbreviations. A function body has not run yet.
   - Stuck: a result that is no value. So is what the evaluator, or the stepper
     when it has no step left, stops at. Check the evaluator's samples too,
     so a definition, argument or test that is later discarded still counts.
     Probes see source expressions that ran, not administrative steps.
     Each test must have given a Bool, which can be false.
   - A step: what it gives is of the program's type and has no static error.
     Looked at are the first ones and then some of them.
   - Left out: an operator or a builtin that has no value for some arguments of
     its type. `1 / 0`, `2 ** (-1)`, `int_of_string("a")` and
     `string_sub("abc", 5, 9)` have no static error and are stuck. Programs draws
     no such builtin, and division and powers only by a number that gives a
     value, so the law is not of programs that have one.
   - Left out: what the Known fault tests pin (see [has_known_fault]).
   - A builtin such as `option_bind` has a `?` in its own type. That is not the
     program's and excuses nothing.
   - A program that has not ended after [evaluator_limit] steps says nothing. All
     of Programs do end, but an edit can make a recursive call go on. The stepper
     takes the first steps only.
   - A program that names a builtin function is evaluated and not stepped:
     a step can expose a library function's unelaborated body. */
open Language;
module Types = Test_Statics_ElabTypes;

/* The type that a term has by what is in it, and what is wrong with its parts,
   with nothing from statics */
type said = {
  typ: option(Typ.t),
  /* the first part that its own types do not allow */
  misfit: option(string),
};
let read = (e: Exp.t): said => {
  let misfit = ref(None);
  let note = why =>
    if (Option.is_none(misfit^)) {
      misfit := Some(why());
    };
  let at = (e: Exp.t, said: Types.said) =>
    switch (said) {
    | Type(_) => ()
    | Types(ts) =>
      note(() =>
        Printf.sprintf(
          "in %s there are the types %s",
          Types.text(e),
          String.concat(~sep=" and ", List.map(ts, ~f=Typ.pretty_print)),
        )
      )
    | Cast(from, to_) =>
      /* As in Ascriptions.with_variables, a type variable under a
         typfun stands for its own type, not for an unknown. */
      let ctx =
        List.fold(
          Typ.free_vars(from) @ Typ.free_vars(to_),
          ~init=Ctx.empty,
          ~f=(ctx, x) =>
          Typ.bind_apart(ctx, Var(x) |> TPat.temp)
        );
      if (!Typ.is_consistent(ctx, from, to_)) {
        note(() =>
          Printf.sprintf(
            "a cast from %s to %s can only fail: %s",
            Typ.pretty_print(from),
            Typ.pretty_print(to_),
            Types.text(e),
          )
        );
      };
    };
  let typ = Types.type_of(~at, Lazy.force(Types.builtins), e);
  {
    typ,
    misfit: misfit^,
  };
};

/* Why `e` is not of type `typ`, if it is not */
let not_of_type = (e: Exp.t, typ: Typ.t): option(string) =>
  switch (read(e)) {
  | { misfit: Some(why), _ } => Some(why)
  | { typ: None, _ } => Some("it does not say its type")
  | { typ: Some(t), _ } =>
    Types.at_least(t, typ)
      ? None
      : Some(
          "it is of type "
          ++ Typ.pretty_print(t)
          ++ ", not "
          ++ Typ.pretty_print(typ),
        )
  };

/* What can take an argument. A cast to an arrow says what to do with
   that argument, but its operand must still be callable. */
let rec callable = fn =>
  switch (Ascriptions.cast_function(fn)) {
  | Some((inner, _, _)) => callable(inner)
  | None =>
    switch (Unboxing.unbox(Fun, fn)) {
    | Matches(Constructor(_)) =>
      Option.exists(DHExp.constructor_type(fn), ~f=t =>
        switch (Types.head(t)) {
        | Arrow(_) => true
        /* A nullary constructor takes nothing, a polymorphic one a type. */
        | _ => false
        }
      )
    | Matches(_) => true
    | IndetMatch
    | DoesNotMatch => false
    }
  };

type value_problem =
  | Stuck_cast(Exp.t, Typ.t)
  | Problem(string);

/* Why `e` is not a value, if it is not */
let not_a_value = (e: Exp.t): option(value_problem) => {
  /* ValueChecker considers even a stuck cast or partial application done.
     Check their parts too, including casts inside supplied arguments. */
  let stuck = ref(None);
  let f_exp = (continue, e: Exp.t) =>
    switch (e.term) {
    /* The body has not run. */
    | Fun(_)
    | TypFun(_)
    | FixF(_) => e
    | Asc(operand, target)
        when !callable(e) && Option.is_none(Ascriptions.cast_constructor(e)) =>
      stuck := Some(Stuck_cast(operand, target));
      e;
    | DeferredAp(fn, args)
        when
          !callable(fn)
          || !ValueChecker.is_value(fn)
          || List.exists(
               args,
               ~f=entry => {
                 let arg = TupleEntry.value(entry);
                 !Exp.is_deferral(arg) && !ValueChecker.is_value(arg);
               },
             ) =>
      stuck :=
        Some(Problem("a partial application is stuck: " ++ Types.text(e)));
      e;
    | DrvQuote(drv, _) when !Types.check_quotes(drv) =>
      stuck := Some(Problem("a quotation is stuck"));
      e;
    /* Any other form is what its parts are. */
    | _ => continue(e)
    };
  ignore(Exp.map_term(~f_exp, e));
  ValueChecker.is_value(e) ? stuck^ : Some(Problem("it is not a value"));
};

/* What makes a program one that the law says nothing of. A hole, and a type that
   is `?` as written or as statics leaves it: that of a parameter that nothing
   says, or of an empty list. The `?` in the type of a builtin is not the
   program's. */
type unknown = {
  hole: bool,
  typ: bool,
};
let unknown = (e: Exp.t): unknown => {
  let hole = ref(false);
  let typ = ref(false);
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | EmptyHole
    | MultiHole(_)
    | Invalid(_)
    | Undefined => hole := true
    | DrvQuote(drv, _) when Drv.Any.contains_hole(drv) => hole := true
    | Constructor(_, Some(Some(t)))
    | Fun(_, _, Some(t), _) when Typ.has_unknown(t) => typ := true
    /* No other form is a hole, or has a type that the walk does not visit. */
    | _ => ()
    };
    continue(e);
  };
  let check_hole = (wrap, continue, node) => {
    switch ((wrap(node): Any.t)) {
    | Pat({ term: EmptyHole | MultiHole(_) | Invalid(_), _ })
    | TPat({ term: EmptyHole | MultiHole(_) | Invalid(_), _ })
    | Label({ term: EmptyHole | MultiHole(_) | Invalid(_), _ })
    | Sig({ term: EmptyHole | MultiHole(_) | Invalid(_), _ })
    | Mod({ term: EmptyHole | MultiHole(_) | Invalid(_), _ })
    | MPat({ term: EmptyHole | MultiHole(_) | Invalid(_), _ }) => hole := true
    /* Other forms in these sorts are not holes. */
    | _ => ()
    };
    continue(node);
  };
  let f_typ = (continue, t) => {
    /* A list as the user wrote it has a type that statics is to settle. */
    if (Typ.has_unknown(t) && !Typ.is_syn_switch(t)) {
      typ := true;
    };
    continue(t);
  };
  ignore(
    Exp.map_term(
      ~f_exp,
      ~f_typ,
      ~f_pat=check_hole(p => Pat(p)),
      ~f_tpat=check_hole(p => TPat(p)),
      ~f_label=check_hole(l => Label(l)),
      ~f_sig=check_hole(s => Sig(s)),
      ~f_mod=check_hole(m => Mod(m)),
      ~f_mpat=check_hole(p => MPat(p)),
      e,
    ),
  );
  {
    hole: hole^,
    typ: typ^,
  };
};

type judged =
  /* outside of the law */
  | Marked
  | With_hole
  | With_unknown_type
  | Known_fault
  | Too_long
  /* how many steps were looked at, and whether that is all */
  | Safe(int, bool)
  | Breaks(string);

let errors = (info_map: Statics.Map.t): int =>
  List.length(Statics.Map.error_ids(info_map));

/* The two Option(?)s of option_bind lose the link between the callback
   and the argument and result. Require the very cast that stuck to cross
   the types that disagree at this call. */
let option_bind_cast = (operand, target, arg, fn, expected) => {
  let head = e => Option.map(read(e).typ, ~f=Types.head);
  switch (read(operand).typ, head(arg), head(fn)) {
  | (Some(actual), Some(Sum(opts)), Some(Arrow(input, output)))
      when !Typ.is_consistent(Ctx.empty, actual, target) =>
    switch (ConstructorMap.get_entry("Some", opts), Exp.ctr_name(operand)) {
    | (Some(Some(payload)), _)
        when Typ.fast_equal(actual, payload) && Typ.fast_equal(target, input) =>
      true
    | (_, Some("None")) =>
      Typ.fast_equal(actual, output) && Typ.fast_equal(target, expected)
    | _ => false
    }
  | _ => false
  };
};

/* What Known fault tests pin, here or in Test_Evaluator_Properties, and the new
   modules repair */
let has_known_fault =
    (~cast=?, info_map: Statics.Map.t, exp: Exp.t, elab: Exp.t): bool => {
  let found = ref(false);
  let info = e => Statics.Map.lookup_exp(Exp.rep_id(e), info_map);
  /* The end of the program, whose type nothing takes anything for */
  let rec is_end = (e: Exp.t, of_: Exp.t) =>
    phys_equal(e, of_)
    || (
      switch (of_.term) {
      | Let(_, _, body)
      | ModuleExp(_, _, body)
      | TyAlias(_, _, body)
      | Use(_, body)
      | Seq(_, body)
      | Parens(body) => is_end(e, body)
      /* No other form ends in an expression that is all of its value. */
      | _ => false
      }
    );
  /* A type of a module, `M.T`, says nothing where the module's scope ends, but
     is still the definition's. */
  let leaves_scope = (continue, e: Exp.t) => {
    switch (e.term) {
    | Let(_, _, body)
    | ModuleExp(_, _, body) when !is_end(e, exp) =>
      switch (info(e), info(body)) {
      | (Some({ elab_syn_ty: ty, ctx: outer, _ }), Some({ ctx: inner, _ })) =>
        if (!
              Typ.fast_equal(
                Typ.normalize(outer, ty),
                Typ.normalize(inner, ty),
              )) {
          found := true;
        }
      | (None, _)
      | (_, None) => ()
      }
    /* No other form defines a module. */
    | _ => ()
    };
    continue(e);
  };
  /* A member with the name of its value's only field is taken out of the
     tuple. ModuleHelpers reclassifies these bindings in the statics map,
     so an ordinary let with the same pattern does not count.
     This misses an annotated member, as in
     `module M = { let a : (a=Int) = (a=3) } in M.a.a`.
     The random law excludes members with their own label. */
  let member = e =>
    switch (info(e)) {
    | Some({ cls: Mod(ModLet | ModuleMod), _ }) => true
    | _ => false
    };
  let in_elab = (continue, e: Exp.t) => {
    switch (e.term) {
    | Let(
        { term: Tuple([Labeled(_, { term: Label(l), _ }, p)]), _ },
        _,
        _,
      )
        when member(e) =>
      switch (Pat.strip_wrappers(p).term) {
      | Var(x) when String.equal(x, l) => found := true
      /* No other pattern is a name. */
      | _ => ()
      }
    | Ap(
        _,
        { term: Var("option_bind"), _ },
        { term: Tuple([Unlabeled(arg), Unlabeled(fn)]), _ },
      ) =>
      switch (cast, info(e)) {
      | (Some((op, target)), Some({ ana, ctx, _ })) =>
        if (option_bind_cast(op, target, arg, fn, Typ.normalize(ctx, ana))) {
          found := true;
        }
      | _ => ()
      }
    /* No other form can have either fault. */
    | _ => ()
    };
    continue(e);
  };
  /* A member's annotation is left out when the program runs. */
  let loses_annotation = (continue, item: Mod.t) => {
    switch (item.term) {
    | ModLet(_, def)
    | ModuleMod(_, def) =>
      switch (info(def)) {
      | Some({ elab_syn_ty, ana, _ })
          when Typ.has_unknown(elab_syn_ty) && !Typ.has_unknown(ana) =>
        found := true
      | Some(_)
      | None => ()
      }
    /* No other item gives a member a value. */
    | _ => ()
    };
    continue(item);
  };
  ignore(Exp.map_term(~f_exp=leaves_scope, ~f_mod=loses_annotation, exp));
  ignore(Exp.map_term(~f_exp=in_elab, elab));
  found^;
};

let evaluator_limit = 100_000;

/* The evaluator already records each return at a probe, including separate
   calls at the same site. As for the final result, close over the environment
   before asking whether a sample is a value. */
let stuck_sample = state =>
  EvaluatorState.get_probes(state)
  |> Id.Map.data
  |> List.find_map(
       ~f=
         List.find_map(~f=(sample: Sample.t) => {
           let value = Substitution.in_exp(Builtins.env_init, sample.value);
           /* A partial application also samples its vacant argument slots and
              the tuple containing them. Each supplied argument has its own probe. */
           Programs.has_vacant_slot(value)
             ? None : Option.map(not_a_value(value), ~f=why => (value, why));
         }),
     );

/* Each test steps to (), even when its body did not give a Bool.
   A failing assertion in the same test can hide Indet in the joint status. */
let indeterminate_test = state =>
  EvaluatorState.get_tests(state)
  |> TestMap.to_list
  |> List.find_map(~f=((_, instances)) =>
       List.find_map(instances, ~f=(r: TestMap.instance_report) =>
         Poly.equal(r.status, Indet) ? Some(r.exp) : None
       )
     );

/* Which steps are looked at. A step that went wrong mostly shows in the next
   ones too, and to look costs far more than to step. */
let is_looked_at = n => n < 10 || n mod 5 == 0;

/* What the law says of a program that it is about */
let run =
    (~max_steps: int, info_map: Statics.Map.t, exp: Exp.t, elab: Exp.t)
    : judged => {
  let breaks = (~cast=?, what, e, why) =>
    has_known_fault(~cast?, info_map, exp, elab)
      ? Known_fault
      : Breaks(Printf.sprintf("%s: %s\n%s", what, why, Types.text(e)));
  let typ = Test_Evaluator_Prelude.elaborated_type(info_map, exp);
  let wrong_result = v =>
    Option.first_some(
      not_a_value(v),
      Option.map(not_of_type(v, typ), ~f=why => Problem(why)),
    );
  let bad_value = (what, v, problem) =>
    switch (problem) {
    | Stuck_cast(op, ty) =>
      breaks(
        ~cast=(op, ty),
        what,
        v,
        "a cast is stuck: " ++ Types.text(Exp.temp(Asc(op, ty))),
      )
    | Problem(why) => breaks(what, v, why)
    };
  let rec steps = (n, e) =>
    if (n >= max_steps) {
      Safe(n, false);
    } else {
      switch (Test_Evaluator_Prelude.single_step(e)) {
      | None =>
        switch (wrong_result(e)) {
        | Some(why) => bad_value("where the stepper ends", e, why)
        | None => Safe(n, true)
        }
      | Some(next) when !is_looked_at(n) => steps(n + 1, next)
      | Some(next) =>
        let (info_map, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(None), next);
        switch (not_of_type(next, typ)) {
        | Some(why) => breaks("after a step", next, why)
        | None when errors(info_map) > 0 =>
          breaks("after a step", next, "it has a static error")
        | None => steps(n + 1, next)
        };
      };
    };
  switch (not_of_type(elab, typ)) {
  | Some(why) => breaks("elaborated", elab, why)
  | None =>
    let eval_info =
      Test_Evaluator_Prelude.eval_info_with_probes(
        {
          all: true,
          own: [],
        },
        exp,
        info_map,
      );
    switch (
      Evaluator.evaluate_and_limit(
        ~eval_info,
        ~env=Builtins.env_init,
        ~step_limit=evaluator_limit,
        elab,
      )
    ) {
    | StepLimitExceeded => Too_long
    | LimitedCompleted((v, state)) =>
      switch (
        wrong_result(v),
        stuck_sample(state),
        indeterminate_test(state),
      ) {
      | (Some(why), _, _) => bad_value("the result", v, why)
      | (None, Some((value, why)), _) => bad_value("at a probe", value, why)
      | (None, None, Some(body)) =>
        breaks("in a test", body, "it did not give a Bool")
      /* The stepper can unfold a builtin into unelaborated code. */
      | (None, None, None) when !List.is_empty(Exp.free_vars(elab)) =>
        Safe(0, false)
      | (None, None, None) => steps(0, elab)
      }
    };
  };
};

let judge = (~max_steps: int, exp: Exp.t): judged => {
  let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
  /* Statics leaves out some annotations of a module's members. */
  let unknown =
    lazy({
      let written = unknown(exp);
      let left = unknown(elab);
      {
        hole: written.hole || left.hole,
        typ: written.typ || left.typ,
      };
    });
  if (errors(info_map) > 0) {
    Marked;
  } else if (Lazy.force(unknown).hole) {
    With_hole;
  } else if (Lazy.force(unknown).typ) {
    With_unknown_type;
  } else {
    run(~max_steps, info_map, exp, elab);
  };
};

/* What a program applies type functions to */
type applied = {
  at_two_types: bool,
  at_labels: bool,
};
let applied = (elab: Exp.t): applied => {
  let all = ref([]);
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | TypAp(f, t) => all := [(Types.text(f), t), ...all^]
    /* No other form applies one. */
    | _ => ()
    };
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, elab));
  let has_label = (t: Typ.t) =>
    switch (Typ.term_of(t)) {
    | Prod(entries) =>
      List.exists(entries, ~f=entry =>
        Option.is_some(TupleEntry.known_label_name(entry))
      )
    /* No other form has labels of its own. */
    | _ => false
    };
  {
    at_two_types:
      List.exists(all^, ~f=((f, t)) =>
        List.exists(all^, ~f=((f', t')) =>
          String.equal(f, f') && !Typ.fast_equal(t, t')
        )
      ),
    at_labels:
      List.exists(all^, ~f=((_, t)) => Typ.somewhere(has_label, t)),
  };
};

/* A program and edits of it, each of the program as it is drawn */
type case = {
  exp: Exp.t,
  edits: list(ProgramEdits.edit),
};

/* Most edits leave an error, which one run of statics tells, so a program has
   many of them. They are what shows an error that statics does not see: most
   put a literal where another type is expected. Without members that have the
   name of a label: see "a member with the name of its value's only field" in
   Test_Evaluator_Properties. */
let gen = (~size=Programs.running.size, ~edits: int, st): case => {
  let options = {
    ...Programs.running,
    shadows: true,
    own_label: false,
    unknowns: false,
    quotations: Programs.percent(50, st),
    size,
  };
  {
    exp: Programs.parse(Programs.gen(options, st)),
    edits:
      List.init(edits, ~f=_ =>
        Programs.percent(75, st)
          ? ProgramEdits.Misplace(QCheck.Gen.int_range(0, 5999, st))
          : ProgramEdits.gen(st)
      ),
  };
};

/* What the law says of a program, which is stepped too, and of its edits. */
let judge_case = (~max_steps, { exp, edits }: case): (judged, list(judged)) => (
  judge(~max_steps, exp),
  List.map(
    edits,
    ~f=edit => {
      let edited = ProgramEdits.apply(edit, exp);
      switch (judge(~max_steps=0, edited)) {
      /* The program that is printed is the one before the edit. */
      | Breaks(why) =>
        Breaks(
          Printf.sprintf(
            "with %s, %s\nThe edited program:\n%s",
            ProgramEdits.show(edit),
            why,
            Programs.show(edited),
          ),
        )
      | (
          Marked | With_hole | With_unknown_type | Known_fault | Too_long |
          Safe(_)
        ) as judged => judged
      };
    },
  ),
);

let law = {
  /* Small programs, few steps and few edits, to be quick */
  let (size, edits, max_steps) =
    QuickAndSlow.is_quick_run ? (1, 1, 2) : (5, 20, 40);
  let aim = QuickAndSlow.aim;
  let compared = aim(~minimum=20, "compared");
  let stepped = aim("of them stepped to the end");
  let left_out = aim(~minimum=2, "with a quantifier left out");
  let at_two_types = aim("with a type function at two types");
  let at_labels = aim("with one at a type with labels");
  let no_rules = aim("with a case without rules");
  let tested = aim(~minimum=1, "with a test");
  let with_error = aim("with an error");
  let unknown = aim("with an unknown type or a hole");
  let known_fault = aim("broken by a known fault");
  let too_long = aim("too long");
  let edited = aim(~minimum=50, "edits without an error compared");
  let marked = aim("edits with an error");
  let edited_unknown = aim("edits with an unknown type or a hole");
  let edited_known_fault = aim("edits broken by a known fault");
  let edited_too_long = aim("edits too long");
  QuickAndSlow.law(
    ~quick=1,
    ~count=80,
    ~aims=[
      compared,
      stepped,
      left_out,
      at_two_types,
      at_labels,
      no_rules,
      tested,
      with_error,
      unknown,
      known_fault,
      too_long,
      edited,
      marked,
      edited_unknown,
      edited_known_fault,
      edited_too_long,
    ],
    "A program without errors and unknown types never gets stuck",
    QCheck.make(
      ~print=({ exp, _ }) => Programs.show(exp),
      ~shrink=
        ({ exp, edits }, yield) =>
          Programs.shrink(exp, exp =>
            yield({
              exp,
              edits,
            })
          ),
      gen(~size, ~edits),
    ),
    ({ exp, _ } as case) => {
      let (judged, judged_edits) = judge_case(~max_steps, case);
      let reach = QuickAndSlow.reach;
      switch (judged) {
      | Breaks(why) => Alcotest.fail(why)
      | Marked => reach(with_error)
      | With_hole
      | With_unknown_type => reach(unknown)
      | Known_fault => reach(known_fault)
      | Too_long => reach(too_long)
      | Safe(_, is_all) =>
        let (_, elab) = StandaloneProgram.statics_and_elab(exp);
        let applied = applied(elab);
        List.iter(
          [
            (compared, true),
            (stepped, is_all),
            (left_out, Test_ImplicitQuantificationLaws.inserts(elab)),
            (at_two_types, applied.at_two_types),
            (at_labels, applied.at_labels),
            (no_rules, Programs.has_empty_case(exp)),
            (tested, Programs.has_test(exp)),
          ],
          ~f=((aim, is_reached)) =>
          is_reached ? reach(aim) : ()
        );
      };
      List.iter(judged_edits, ~f=judged =>
        switch (judged) {
        | Breaks(why) => Alcotest.fail(why)
        | Marked => reach(marked)
        | Safe(_) => reach(edited)
        | With_hole
        | With_unknown_type => reach(edited_unknown)
        | Known_fault => reach(edited_known_fault)
        | Too_long => reach(edited_too_long)
        }
      );
      /* Do not spend the only quick draw on a program outside the law.
         Check its edits first: an edit may have made it well typed. */
      switch (judged) {
      | Safe(_) => true
      | _ => QuickAndSlow.is_quick_run ? QCheck.assume_fail() : true
      };
    },
  );
};

let law_of = src =>
  judge(~max_steps=100, Test_Evaluator_Prelude.parse_exp(src));
let holds_of = src =>
  Alcotest.test_case(src, `Quick, () =>
    switch (law_of(src)) {
    | Safe(_) => ()
    | Breaks(why) => Alcotest.fail(why)
    | Marked
    | With_hole
    | With_unknown_type
    | Known_fault
    | Too_long => Alcotest.fail("the law says nothing of it")
    }
  );

/* The result of option_bind has an unknown payload type. Its caller can
   use the string as a number, a Bool or a function without a static error. */
let bound_string = {|case option_bind((Some(1) : Option(Int)), fun (x : Int) -> (Some("s") : Option(String))) | None => |};
let option_bind_fault = (~known=false, name, src) =>
  Test_Evaluator_Prelude.known_fault(name, () =>
    switch (law_of(src)) {
    | Marked
    | Safe(_) => true
    | Known_fault when known => false
    | Breaks(_) when !known => false
    | Breaks(why) => Alcotest.fail(why)
    | With_hole
    | With_unknown_type
    | Known_fault
    | Too_long => Alcotest.fail("the law says nothing of it")
    }
  );

let tests = (
  "TypeSafety",
  [
    /* In an ordinary let the matching label binds the field. Unlike the
       module member in Test_Evaluator_Properties, the dot itself is marked. */
    Alcotest.test_case(
      "the mark on a projection after a punning let",
      `Quick,
      () => {
        let exp = Test_Evaluator_Prelude.parse_exp("let a = (a=3) in a.a");
        let (info, elab) = StandaloneProgram.statics_and_elab(exp);
        let body =
          switch (exp.term) {
          | Let(_, _, body) => body
          | _ => Alcotest.fail("expected a let")
          };
        Alcotest.check(
          Alcotest.bool,
          "the dot",
          true,
          List.mem(
            Statics.Map.error_ids(info),
            Exp.rep_id(body),
            ~equal=Id.equal,
          ),
        );
        Alcotest.check(
          Test_Evaluator_Prelude.testable_core_exp,
          "the result",
          Test_Evaluator_Prelude.parse_exp("3 .a"),
          Test_Evaluator_Prelude.evaluate(elab),
        );
      },
    ),
    /* 2955 */
    holds_of(
      "module N = { module M : { let x : Int } = { let x = 1 } } in N.M.x + 1",
    ),
    holds_of("(fun (x : Int, y : Int) -> x + y)(_, 2)(1)"),
    /* A function in a result is done, though its parameter has no value. */
    holds_of("(fun (x : Int) -> x, 1)"),
    /* A `case` without rules is of type `?`, whatever is expected of it. */
    holds_of("fun x : Void -> case x end"),
    holds_of(
      "let g : (Void -> String) -> (Void -> String) = fun f -> fun y -> f(y) in g(fun x : Void -> case x end)",
    ),
    holds_of(
      "(fun f : (Void -> Int) -> fun y : Void -> f(y) + 1)(fun x -> case x end)",
    ),
    /* A punning let is not the known fault with module members. */
    option_bind_fault(
      "what the function given to option_bind returns",
      "let a = (a=1) in " ++ bound_string ++ "0 | Some(y) => y + 1 end",
    ),
    option_bind_fault(
      "a non-Boolean test body from option_bind",
      bound_string ++ "() | Some(y) => test y end end",
    ),
    option_bind_fault(
      "a discarded cast of a string to a function from option_bind",
      "let _ = "
      ++ bound_string
      ++ "(fun x : Int -> x) | Some(f) => (f : Int -> Int) end in 0",
    ),
    option_bind_fault(
      "a partial application of a string from option_bind",
      bound_string
      ++ "(fun (x : Int, y : Int) -> x + y)(_, 1) | Some(f) => f(_, 1) end",
    ),
    option_bind_fault(
      "a partial application of a nullary constructor from option_bind",
      "type T = + A + B(Int) in case option_bind((Some(1) : Option(Int)), fun (x : Int) -> (Some(A) : Option(T))) | None => (fun (x : Int, y : Int) -> x)(_, 1) | Some(f) => f(_, 1) end",
    ),
    option_bind_fault(
      ~known=true,
      "option_bind passes an Int to Some at Bool",
      "option_bind((Some(0) : Option(Int)), Some@<Bool>)",
    ),
    option_bind_fault(
      ~known=true,
      "option_bind returns None at Int where Float is expected",
      "let x : Option(Float) = option_bind((Some(2) : Option(Int)), fun f : Int -> (None : Option(Int))) in x",
    ),
    /* It takes any argument then. Repaired by the new modules. */
    Test_Evaluator_Prelude.known_fault(
      "a parameter's type is unknown outside of the module that has it",
      () => {
        let (info_map, _) =
          Test_Evaluator_Prelude.parse_exp(
            "(module M = { type T = Int } in fun x : M.T -> x + 1)(true)",
          )
          |> StandaloneProgram.statics_and_elab;
        errors(info_map) > 0;
      },
    ),
    /* The annotation is left out when the program runs, so nothing stops a value
       that is not of its type. Repaired by the new modules. */
    Test_Evaluator_Prelude.known_fault(
      "a member's annotation beside a value of unknown type", () =>
      String.equal(
        {|"s":Int + 1|},
        Types.text(
          Test_Evaluator_Prelude.parse_and_evaluate(
            {|module M = { let x : Int = ("s" : ?) } in M.x + 1|},
          ),
        ),
      )
    ),
    holds_of("let f = string_length in (f, 1)"),
    holds_of("let f = range in (f, 1)"),
    holds_of("range(1, _)"),
    holds_of("(map : ([Int], (Int -> Int)) -> [Int])"),
    Alcotest.test_case(
      "holes in binders, signatures and quotations", `Quick, () =>
      List.iter(
        [
          "let f : poly ? -> Int = typfun (a, b) -> 1 in f@<Int>",
          "module M : { ?; let x : Int } = { let x = 1 } in M",
          "of_alfa_exp ? + 1 end",
        ],
        ~f=src =>
        Alcotest.check(
          Alcotest.bool,
          src,
          true,
          Poly.equal(law_of(src), With_hole),
        )
      )
    ),
    holds_of(
      "fun (x : Int) -> option_bind((Some(x) : Option(Int)), Some@<Int>)",
    ),
    holds_of(
      {|let $e = of_alfa_exp 1 end in fun (y : Int) -> (string_length("a"), of_alfa_exp $e + 2 end)|},
    ),
    ...law,
  ],
);
