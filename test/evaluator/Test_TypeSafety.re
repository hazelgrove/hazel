/* Progress and preservation for complete programs, tested with random ones.
   Complete is meant as in "Live Functional Programming with Typed Holes"
   (POPL 2019): no static error, no hole and no `?`. The definitions stand
   under "The properties" below:

   - [is_complete]: which programs the law is about.
   - [elaboration_keeps_type]: the elaborated program has the program's type.
   - [preservation]: each step that is looked at (the first ten, then every
     fifth, up to [max_steps]) keeps the type of the program and brings no
     static error.
   - [progress]: the evaluator ends in a value of the type; so does the stepper,
     if it has no step left within [max_steps].
   - [nothing_stuck_inside]: a value that is thrown away on the way, as before a
     `;` or in a `test`, is not stuck either.
   - After an edit: if the program is still complete, the same has to hold in the
     evaluator; if it goes wrong, it must have an error. Edited programs are not
     stepped.

   Left out:
   - All other programs. A hole may well stop a run, and a cast from `?` may
     fail while it runs, which is what they are for.
   - An operator or a builtin that has no value for some arguments of its type.
     `1 / 0`, `2 ** (-1)`, `int_of_string("a")` and `string_sub("abc", 5, 9)`
     have no static error and are stuck. Programs draws no such builtin, and
     division and powers only by a number that gives a value.
   - What the Known fault tests pin (see [has_known_fault]). One of them is that
     `option_bind` has a `?` in its own type, which [is_complete] does not see.
   - A program that has not ended after [evaluator_limit] steps. All of Programs
     do end, but an edit can make a recursive call go on.
   - The steps of a program that names a builtin function: a step can expose a
     library function's unelaborated body. */
open Language;
module Types = Test_Statics_ElabTypes;

/* ---- What the properties are made of ---- */

/* Whether something holds of a term, or where and why it does not */
type verdict =
  | Holds
  | Fails(problem)
and problem = {
  at: Exp.t,
  why: string,
  /* the operand and the type of the cast that is stuck, if that is why */
  cast: option((Exp.t, Typ.t)),
};
let fails = (~cast=?, at, why) =>
  Fails({
    at,
    why,
    cast,
  });
let (&&&) = (first, second) =>
  switch (first) {
  | Holds => second
  | Fails(_) => first
  };
let rec all = (xs, ~f) =>
  switch (xs) {
  | [] => Holds
  | [x, ...xs] =>
    switch (f(x)) {
    | Holds => all(xs, ~f)
    | Fails(_) as failed => failed
    }
  };

/* The type that a term has by what is in it, and what is wrong with its parts,
   with nothing from statics: a function names its parameter's type, a list that
   of its elements, a constructor its own, and a module is a tuple with labels */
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
    /* A fixpoint can also get information from its expected type. */
    | More(_)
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

/* `e` is of type `typ` or a more precise one, each part of it is of the type
   that its place takes, and no cast in it can only fail. */
let has_type = (e: Exp.t, typ: Typ.t): verdict =>
  switch (read(e)) {
  | { misfit: Some(why), _ } => fails(e, why)
  | { typ: None, _ } => fails(e, "it does not say its type")
  | { typ: Some(t), _ } =>
    Types.at_least(t, typ)
      ? Holds
      : fails(
          e,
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

/* `whole` is a value, and no cast, partial application or quotation in it is stuck. */
let is_value = (whole: Exp.t): verdict => {
  /* ValueChecker considers even a stuck cast or partial application done.
     Check their parts too, including casts inside supplied arguments. */
  let stuck = ref(Holds);
  let f_exp = (continue, e: Exp.t) =>
    switch (e.term) {
    /* The body has not run. */
    | Fun(_)
    | TypFun(_)
    | FixF(_) => e
    | Asc(operand, target)
        when !callable(e) && Option.is_none(Ascriptions.cast_constructor(e)) =>
      stuck :=
        fails(
          ~cast=(operand, target),
          whole,
          "a cast is stuck: " ++ Types.text(e),
        );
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
        fails(whole, "a partial application is stuck: " ++ Types.text(e));
      e;
    | DrvQuote(drv, _) when !Types.check_quotes(drv) =>
      stuck := fails(whole, "a quotation is stuck");
      e;
    /* Any other form is what its parts are. */
    | _ => continue(e)
    };
  ignore(Exp.map_term(~f_exp, whole));
  ValueChecker.is_value(whole) ? stuck^ : fails(whole, "it is not a value");
};

let has_static_error = (info_map: Statics.Map.t): bool =>
  !List.is_empty(Statics.Map.error_ids(info_map));

let has_no_static_error = (e: Exp.t): verdict => {
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(None), e);
  has_static_error(info_map) ? fails(e, "it has a static error") : Holds;
};

/* What makes a term incomplete: a hole, and a type that is `?` as written or as
   statics leaves it, which is that of a parameter that nothing says, or of an
   empty list. The `?` in the type of a builtin does not count. */
type gaps = {
  hole: bool,
  typ: bool,
};
let gaps = (e: Exp.t): gaps => {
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
let has_hole = e => gaps(e).hole;
let has_unknown_type = e => gaps(e).typ;

/* The evaluator records each return at a probe, including separate calls at the
   same site: of source expressions that ran, not of administrative steps. */
let samples = state =>
  EvaluatorState.get_probes(state) |> Id.Map.data |> List.concat;
let sample_is_value = (sample: Sample.t): verdict => {
  /* As for the final result, close over the environment first. */
  let value = Substitution.in_exp(Builtins.env_init, sample.value);
  /* A partial application also samples its vacant argument slots and the tuple
     containing them. Each supplied argument has its own probe. */
  Programs.has_vacant_slot(value) ? Holds : is_value(value);
};

/* Each test steps to (), even when its body did not give a Bool.
   A failing assertion in the same test can hide Indet in the joint status. */
let test_runs = state =>
  EvaluatorState.get_tests(state)
  |> TestMap.to_list
  |> List.concat_map(~f=snd);
let test_gave_bool = (run: TestMap.instance_report): verdict =>
  Poly.equal(run.status, Indet)
    ? fails(run.exp, "a test did not give a Bool") : Holds;

/* Puts the property's name before why it fails, and the term before the step. */
let property = (~after_step_from=?, name, verdict) =>
  switch (verdict) {
  | Holds => Holds
  | Fails(problem) =>
    let step =
      switch (after_step_from) {
      | Some(e) => "after a step from\n" ++ Types.text(e) ++ "\n"
      | None => ""
      };
    Fails({
      ...problem,
      why: name ++ ": " ++ step ++ problem.why,
    });
  };

/* ---- The properties ---- */

/* A program is complete if there is no static error, no hole and no `?` in it or
   in its elaboration. (Statics leaves out some annotations of a module's
   members, so the elaboration alone does not show every `?`.) */
let is_complete = (info_map: Statics.Map.t, exp: Exp.t, elab: Exp.t): bool =>
  !has_static_error(info_map)
  && List.for_all([exp, elab], ~f=e => !has_hole(e) && !has_unknown_type(e));

/* If a complete program has type `typ`, then so does its elaboration `elab`. */
let elaboration_keeps_type = (elab: Exp.t, typ: Typ.t): verdict =>
  property("elaboration keeps the type", has_type(elab, typ));

/* If `e` has type `typ` and steps to `next`, then `next` has type `typ` and no
   static error. */
let preservation = (e: Exp.t, next: Exp.t, typ: Typ.t): verdict =>
  property(
    "preservation",
    ~after_step_from=e,
    has_type(next, typ) &&& has_no_static_error(next),
  );

/* If `e` has type `typ`, then it steps, or it is a value of type `typ`.
   `next` is its step, passed in so that it is taken only once; the evaluator's
   result has none. */
let progress = (e: Exp.t, ~next: option(Exp.t), typ: Typ.t): verdict =>
  switch (next) {
  | Some(_) => Holds
  | None => property("progress", is_value(e) &&& has_type(e, typ))
  };

/* What is thrown away on the way is not stuck either: whatever an expression of
   the program gave is a value, and each test gave a Bool, which can be false. */
let nothing_stuck_inside = (state: EvaluatorState.t): verdict =>
  property(
    "nothing stuck inside",
    all(samples(state), ~f=sample_is_value)
    &&& all(test_runs(state), ~f=test_gave_bool),
  );

/* ---- How they are tested ---- */

type judged =
  /* not complete */
  | Marked
  | With_hole
  | With_unknown_type
  /* left out */
  | Known_fault
  | Too_long
  /* how many steps were looked at, and whether that is all */
  | Safe(int, bool)
  | Breaks(string);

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

/* Which steps are looked at. A step that went wrong mostly shows in the next
   ones too, and to look costs far more than to step. */
let is_looked_at = n => n < 10 || n mod 5 == 0;

/* The properties of a complete program: of its elaboration, of the evaluator's
   run and of the stepper's first steps */
let run =
    (~max_steps: int, info_map: Statics.Map.t, exp: Exp.t, elab: Exp.t)
    : judged => {
  let typ = Test_Evaluator_Prelude.elaborated_type(info_map, exp);
  let breaks = (where, { at, why, cast }) =>
    has_known_fault(~cast?, info_map, exp, elab)
      ? Known_fault
      : Breaks(Printf.sprintf("%s\n%s\n(%s)", why, Types.text(at), where));
  let rec steps = (n, e) =>
    if (n >= max_steps) {
      Safe(n, false);
    } else {
      let next = Test_Evaluator_Prelude.single_step(e);
      let verdict =
        progress(e, ~next, typ)
        &&& (
          switch (next) {
          | Some(next) when is_looked_at(n) => preservation(e, next, typ)
          | Some(_)
          | None => Holds
          }
        );
      switch (verdict, next) {
      | (Fails(problem), _) =>
        breaks(Printf.sprintf("the stepper, after %d steps", n), problem)
      | (Holds, Some(next)) => steps(n + 1, next)
      | (Holds, None) => Safe(n, true)
      };
    };
  let evaluate = () =>
    Evaluator.evaluate_and_limit(
      ~eval_info=
        Test_Evaluator_Prelude.eval_info_with_probes(
          {
            all: true,
            own: [],
          },
          exp,
          info_map,
        ),
      ~env=Builtins.env_init,
      ~step_limit=evaluator_limit,
      elab,
    );
  switch (elaboration_keeps_type(elab, typ)) {
  | Fails(problem) => breaks("the elaboration", problem)
  | Holds =>
    switch (evaluate()) {
    | StepLimitExceeded => Too_long
    | LimitedCompleted((result, state)) =>
      switch (
        progress(result, ~next=None, typ) &&& nothing_stuck_inside(state)
      ) {
      | Fails(problem) => breaks("the evaluator", problem)
      /* The stepper can unfold a builtin into unelaborated code. */
      | Holds when !List.is_empty(Exp.free_vars(elab)) => Safe(0, false)
      | Holds => steps(0, elab)
      }
    }
  };
};

let judge = (~max_steps: int, exp: Exp.t): judged => {
  let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
  if (is_complete(info_map, exp, elab)) {
    run(~max_steps, info_map, exp, elab);
  } else if (has_static_error(info_map)) {
    Marked;
  } else if (has_hole(exp) || has_hole(elab)) {
    With_hole;
  } else {
    With_unknown_type;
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

/* Judges a program, which is stepped too, and its edits, which are not. */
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
    "Progress and preservation for complete programs",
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
      /* Do not spend the only quick draw on a program that is not complete.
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
    | Too_long => Alcotest.fail("it is not complete, or left out")
    }
  );

/* The result of option_bind has an unknown payload type. Its caller can
   use the string as a number, a Bool or a function without a static error. */
let bound_string = {|case option_bind((Some(1) : Option(Int)), fun (x : Int) => (Some("s") : Option(String))) | None => |};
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
    | Too_long => Alcotest.fail("it is not complete, or left out")
    }
  );

let tests = (
  "TypeSafety",
  [
    /* 2955 */
    holds_of(
      "module N = { module M : { let x : Int } = { let x = 1 } } in N.M.x + 1",
    ),
    holds_of("(fun (x : Int, y : Int) => x + y)(_, 2)(1)"),
    /* A function in a result is done, though its parameter has no value. */
    holds_of("(fun (x : Int) => x, 1)"),
    /* A `case` without rules is of type `?`, whatever is expected of it. */
    holds_of("fun x : Void => case x end"),
    holds_of(
      "let g : (Void -> String) -> (Void -> String) = fun f => fun y => f(y) in g(fun x : Void => case x end)",
    ),
    holds_of(
      "(fun f : (Void -> Int) => fun y : Void => f(y) + 1)(fun x => case x end)",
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
      ++ "(fun x : Int => x) | Some(f) => (f : Int -> Int) end in 0",
    ),
    option_bind_fault(
      "a partial application of a string from option_bind",
      bound_string
      ++ "(fun (x : Int, y : Int) => x + y)(_, 1) | Some(f) => f(_, 1) end",
    ),
    option_bind_fault(
      "a partial application of a nullary constructor from option_bind",
      "type T = + A + B(Int) in case option_bind((Some(1) : Option(Int)), fun (x : Int) => (Some(A) : Option(T))) | None => (fun (x : Int, y : Int) => x)(_, 1) | Some(f) => f(_, 1) end",
    ),
    option_bind_fault(
      ~known=true,
      "option_bind passes an Int to Some at Bool",
      "option_bind((Some(0) : Option(Int)), Some@<Bool>)",
    ),
    option_bind_fault(
      ~known=true,
      "option_bind returns None at Int where Float is expected",
      "let x : Option(Float) = option_bind((Some(2) : Option(Int)), fun f : Int => (None : Option(Int))) in x",
    ),
    /* It takes any argument then. Repaired by the new modules. */
    Test_Evaluator_Prelude.known_fault(
      "a parameter's type is unknown outside of the module that has it",
      () => {
        let (info_map, _) =
          Test_Evaluator_Prelude.parse_exp(
            "(module M = { type T = Int } in fun x : M.T => x + 1)(true)",
          )
          |> StandaloneProgram.statics_and_elab;
        has_static_error(info_map);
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
          "let f : poly ? -> Int = typfun (a, b) => 1 in f@<Int>",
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
      "fun (x : Int) => option_bind((Some(x) : Option(Int)), Some@<Int>)",
    ),
    holds_of(
      {|let $e = of_alfa_exp 1 end in fun (y : Int) => (string_length("a"), of_alfa_exp $e + 2 end)|},
    ),
    ...law,
  ],
);
