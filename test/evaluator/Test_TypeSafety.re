/* Progress and preservation for all programs (POPL 2019).
   Elaboration succeeds and has the program's type. Each step keeps
   that type. With no step left a term is final, and a complete program
   gives a value of its type. See The properties below.

   Check every input to statics, including marks, holes and unknown types.
   Check the evaluator, discarded results and the stepper. After each edit
   check the evaluator again with the original program's cache.

   The evaluator has 100,000 steps. An edit can make recursion diverge.
   Check the first 40 steps while the term fits in 3,000 nodes, counting
   separately the runs that reach the end. The known module faults are
   counted separately too. Partial operations and the hidden unknowns of
   option_bind are discussed at the stronger property below. */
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

/* The type that a term has by what is in it, and what is wrong with its parts,
   with nothing from statics: a function names its parameter's type, a list that
   of its elements, a constructor its own, and a module is a tuple with labels */
type said = {
  typ: option(Typ.t),
  /* the first part that its own types do not allow */
  misfit: option(string),
};
let label_hole =
  Typ.somewhere(t =>
    switch (Typ.term_of(t)) {
    | Prod(es) => List.exists(es, ~f=TupleEntry.label_unknown)
    /* Only a product has field labels. Typ.somewhere visits subtypes. */
    | _ => false
    }
  );
let variables = (a, b) =>
  List.fold(
    Typ.free_vars(a) @ Typ.free_vars(b), ~init=Ctx.empty, ~f=(ctx, x) =>
    Typ.bind_apart(ctx, Var(x) |> TPat.temp)
  );
let read = (~source=?, e: Exp.t): said => {
  let unmarked =
    Option.exists(source, ~f=info =>
      List.is_empty(Statics.Map.error_ids(info))
    );
  let misfit = ref(None);
  let note = why =>
    if (Option.is_none(misfit^)) {
      misfit := Some(why());
    };
  let at = (e: Exp.t, said: Types.said) =>
    switch (said) {
    | Type(_) => ()
    | Missing => note(() => "no type for " ++ Types.text(e))
    | Types(ts) =>
      note(() =>
        Printf.sprintf(
          "in %s there are the types %s",
          Types.text(e),
          String.concat(~sep=" and ", List.map(ts, ~f=Typ.pretty_print)),
        )
      )
    | Cast(from, to_) =>
      /* Retain the stronger check of the elaboration of a complete
         program. A mark can introduce a failing cast. A label hole
         can still change the placement of the tuple's other entries. */
      if (unmarked
          && !Typ.is_consistent(variables(from, to_), from, to_)
          && !label_hole(from)
          && !label_hole(to_)) {
        note(() =>
          Printf.sprintf(
            "unmarked cast from %s to %s in %s",
            Typ.pretty_print(from),
            Typ.pretty_print(to_),
            Types.text(e),
          )
        );
      }
    };
  let typ =
    Types.type_of(
      ~stage=Option.is_none(source) ? Residual : Elaboration,
      ~at,
      Lazy.force(Types.builtins),
      e,
    );
  {
    typ,
    misfit: misfit^,
  };
};

/* A residual can be more precise than its slot. */
let has_type = (~source=?, e: Exp.t, typ: Typ.t): verdict =>
  switch (read(~source?, e)) {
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

type fault =
  | Module_exports
  | Escaping_type;

/* Even a counterexample to the value claim has to pass general progress. */
type value_check =
  | Incomplete
  | Complete
  | Known_option_bind
  | Counterexample(problem);

type judged =
  | Known_fault(fault)
  | Too_long
  | Safe(int, bool, value_check)
  | Breaks(string);

let errors = (info_map: Statics.Map.t): int =>
  List.length(Statics.Map.error_ids(info_map));

/* Known failures of typing, pinned here and in Test_Evaluator_Properties.
   A module elsewhere never excuses a failure of progress. */
let module_fault = (info_map: Statics.Map.t, exp: Exp.t, elab: Exp.t) => {
  let found = ref(None);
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
          found := Some(Escaping_type);
        }
      | (None, _)
      | (_, None) => ()
      }
    /* Only these bindings take a module type out of scope. */
    | _ => ()
    };
    continue(e);
  };
  /* ModuleHelpers.module_elab removes casts on the binders. Compare
     the tuple of exports (which keeps the module id) with the type
     its clients see, including what the signature promised. */
  let at = (e: Exp.t, said: Types.said) =>
    switch (said, e.term) {
    | (Type(actual), Tuple(_)) =>
      switch (info(e)) {
      | Some({ user_term: { term: Module(_), _ }, ana, elab_syn_ty, ctx, _ }) =>
        let expected =
          Typ.match_synswitch(ana, elab_syn_ty) |> Typ.normalize(ctx);
        /* A signature can also hide an input type. Its clients
           can then supply an argument without a cast to that type. */
        if (!Types.agree(actual, expected)) {
          found := Some(Module_exports);
        };
      /* Only a module promises a signature for its exports. */
      | _ => ()
      }
    /* A module elaborates to a tuple, so only check these reports. */
    | _ => ()
    };
  ignore(Exp.map_term(~f_exp=leaves_scope, exp));
  ignore(
    Types.type_of(~stage=Elaboration, ~at, Lazy.force(Types.builtins), elab),
  );
  found^;
};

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
    /* Neither the payload cast nor the None result cast. */
    | _ => false
    }
  /* The fault needs a known option, callback and incompatible cast. */
  | _ => false
  };
};

let known_cast = (info_map, elab, cast) =>
  switch (cast) {
  | None => false
  | Some((op, target)) =>
    let found = ref(false);
    let f_exp = (continue, e: Exp.t) => {
      switch (e.term, Statics.Map.lookup_exp(Exp.rep_id(e), info_map)) {
      | (
          Ap(
            _,
            { term: Var("option_bind"), _ },
            { term: Tuple([Unlabeled(arg), Unlabeled(fn)]), _ },
          ),
          Some({ ana, ctx, _ }),
        ) =>
        if (option_bind_cast(op, target, arg, fn, Typ.normalize(ctx, ana))) {
          found := true;
        }
      /* Only a direct call supplies both types used by option_bind_cast. */
      | _ => ()
      };
      continue(e);
    };
    ignore(Exp.map_term(~f_exp, elab));
    found^;
  };

let evaluator_limit = 100_000;

/* A test itself steps to (). Check every Indet against a non-Bool
   return from its body. Each return is also checked as a probe below. */
let bad_test = (~complete, info, state) =>
  EvaluatorState.get_tests(state)
  |> TestMap.to_list
  |> List.find_map(~f=((_, instances)) => {
       let indets =
         List.filter(instances, ~f=(r: TestMap.instance_report) =>
           Poly.equal(r.status, Indet)
         );
       switch (indets) {
       | [] => None
       | [{ exp: { term: Test(body) | HintedTest(body, _), _ }, _ }, ..._] =>
         let rec probes = (e: Exp.t) =>
           switch (
             Id.Map.find(EvaluatorState.get_probes(state), Exp.rep_id(e)),
             e.term,
           ) {
           | (Some(samples), _) => samples
           | (None, Asc(v, _) | Parens(v) | Projector(_, v)) => probes(v)
           /* Only the transparent wrappers above share a probe. */
           | (None, _) => []
           };
         let samples = probes(body);
         let non_bool =
           List.count(samples, ~f=(s: Sample.t) =>
             switch (s.value.term) {
             | Atom(Bool(_)) => false
             /* Each other return must explain an indeterminate test.
                In a complete program only a partial operation can. */
             | _ =>
               !complete
               || (
                 switch (Final.classify(~probe=true, info, s.value)) {
                 | Indeterminate(Undefined_operation) => true
                 | Value
                 | Indeterminate(_)
                 | Unexplained(_) => false
                 }
               )
             }
           );
         non_bool == List.length(indets) ? None : Some(body);
       | [r, ..._] => Some(r.exp)
       };
     });

/* The evaluator records each return, including separate calls at the same
   site. Close each sample over the library as for the final result. */
let samples = state =>
  EvaluatorState.get_probes(state) |> Id.Map.data |> List.concat;
let rec all = (xs, ~f) =>
  switch (xs) {
  | [] => Holds
  | [x, ...xs] =>
    switch (f(x)) {
    | Holds => all(xs, ~f)
    | Fails(_) as failed => failed
    }
  };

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

/* A term is final if it is a value or indeterminate for a reason.
   Final.classify checks every evaluated part independently. */
let final =
  fun
  | Final.Value
  | Indeterminate(_) => Holds
  | Unexplained(e) => fails(e, "no reason to stop");

/* The five reasons for indeterminacy. */
let reason =
  fun
  | Final.Hole => "A hole needs filling, as in ? + 1."
  | Failed_cast(_) => "A value fails a type demand, as in (true : ?) + 1."
  | Marked => "Statics marks the operation, as in let a = (a=3) in a.a."
  | Unbound => "A name has no binding, as in nope + 1."
  | Undefined_operation => "The operation has no value on its arguments, as in 1 / 0.";

/* A program is complete if there is no static error, no hole and no `?` in it or
   in its elaboration. (Statics leaves out some annotations of a module's
   members, so the elaboration alone does not show every `?`.) */
let is_complete = (info_map: Statics.Map.t, exp: Exp.t, elab: Exp.t): bool =>
  !has_static_error(info_map)
  && List.for_all([exp, elab], ~f=e => !has_hole(e) && !has_unknown_type(e));

/* If a program has type typ, so does its elaboration. */
let elaboration_keeps_type = (info, elab: Exp.t, typ: Typ.t): verdict =>
  property("elaboration keeps the type", has_type(~source=info, elab, typ));

/* Each step preserves the type. On complete programs also check that
   stepping the elaboration introduces no source error. */
let preservation =
    (~check_statics, e: Exp.t, next: Exp.t, typ: Typ.t): verdict =>
  property(
    "preservation",
    ~after_step_from=e,
    has_type(next, typ)
    &&& (check_statics ? has_no_static_error(next) : Holds),
  );

type observation =
  | Steps
  | Stops(Final.status);

/* Every program steps or is final. */
let progress =
  fun
  | Steps => Holds
  | Stops(status) => property("progress", final(status));

let is_value = (e, status) =>
  switch (status) {
  | Final.Value => Holds
  | Indeterminate(Failed_cast(cast) as why) =>
    fails(~cast?, e, "expected a value. " ++ reason(why))
  | Indeterminate(why) => fails(e, "expected a value. " ++ reason(why))
  | Unexplained(stuck) => fails(stuck, "no reason to stop")
  };

/* A complete program that cannot step gives a value of its type.
   As in #3551 the value claim excludes operations without a value
   such as 1 / 0, 2 ** (-1), int_of_string("a") and string_sub("abc",5,9).
   The unknowns in option_bind's library type are invisible to is_complete.
   The counterexamples below still have to satisfy general progress. */
let progress_for_complete_programs = (e, observation, typ) =>
  switch (observation) {
  | Steps
  | Stops(Indeterminate(Undefined_operation)) => Holds
  | Stops(status) =>
    property(
      "progress for complete programs",
      is_value(e, status) &&& has_type(e, typ),
    )
  };

/* The same requirement applies to intermediate results, even those
   discarded by a let, a sequence or a test. */
let nothing_stuck_inside =
    (~require_value, info, state: EvaluatorState.t): verdict => {
  let name = "nothing stuck inside";
  let tests = (~complete) =>
    switch (bad_test(~complete, info, state)) {
    | None => Holds
    | Some(body) => fails(body, "a test did not give a Bool")
    };
  require_value(() => property(name, tests(~complete=true)));
  property(
    name,
    all(
      samples(state),
      ~f=(sample: Sample.t) => {
        let e = Substitution.in_exp(Builtins.env_init, sample.value);
        let status = Final.classify(~probe=true, info, e);
        switch (status) {
        | Indeterminate(Undefined_operation) => ()
        | Value
        | Indeterminate(_)
        | Unexplained(_) =>
          require_value(() => property(name, is_value(e, status)))
        };
        final(status);
      },
    )
    &&& tests(~complete=false),
  );
};

/* ---- How they are tested ---- */

let run =
    (~prev, ~max_steps: int, info_map: Statics.Map.t, exp: Exp.t, elab: Exp.t) => {
  let typ = Test_Evaluator_Prelude.elaborated_type(info_map, exp);
  let complete = is_complete(info_map, exp, elab);
  /* #3551 checked source statics on library-free steps only. Substituting
     the library can expose bodies that have never been elaborated. */
  let check_statics = complete && List.is_empty(Exp.free_vars(elab));
  /* Keep checking general progress after a failure of the stronger
     claim, even for the known option_bind counterexamples. */
  let value = ref(complete ? Complete : Incomplete);
  let require_value = f =>
    switch (value^) {
    | Incomplete
    | Counterexample(_) => ()
    | Complete
    | Known_option_bind =>
      switch (f()) {
      | Holds => ()
      | Fails(problem) =>
        value :=
          known_cast(info_map, elab, problem.cast)
            ? Known_option_bind : Counterexample(problem)
      }
    };
  let check_progress = (e, ~next) => {
    let observation =
      Option.is_some(next) ? Steps : Stops(Final.classify(info_map, e));
    require_value(() => progress_for_complete_programs(e, observation, typ));
    progress(observation);
  };
  let breaks = (~typing=false, { at, why, _ }) =>
    switch (typing ? module_fault(info_map, exp, elab) : None) {
    | Some(fault) => Known_fault(fault)
    | None => Breaks(why ++ "\n" ++ Types.text(at))
    };
  let rec steps = (n, e) =>
    if (n >= max_steps || Test_Evaluator_Prelude.is_larger_than(3000, e)) {
      Safe(n, false, value^);
    } else {
      let next = Test_Evaluator_Prelude.single_step(e);
      switch (check_progress(e, ~next), next) {
      | (Fails(problem), _) => breaks(problem)
      | (Holds, None) => Safe(n, true, value^)
      | (Holds, Some(next)) =>
        switch (preservation(~check_statics, e, next, typ)) {
        | Fails(problem) => breaks(~typing=true, problem)
        | Holds => steps(n + 1, next)
        }
      };
    };
  switch (elaboration_keeps_type(info_map, elab, typ)) {
  | Fails(problem) => (breaks(~typing=true, problem), IncrEval.empty)
  | Holds =>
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
        ~prev,
        ~eval_info,
        ~env=Builtins.env_init,
        ~step_limit=evaluator_limit,
        elab,
      )
    ) {
    | StepLimitExceeded => (Too_long, IncrEval.empty)
    | LimitedCompleted((v, state)) =>
      let end_result = check_progress(v, ~next=None);
      let result =
        switch (
          end_result &&& nothing_stuck_inside(~require_value, info_map, state)
        ) {
        | Fails(problem) => breaks(problem)
        | Holds =>
          switch (property("the result", has_type(v, typ))) {
          | Fails(problem) => breaks(~typing=true, problem)
          /* StepperView starts with the library substituted. */
          | Holds when max_steps == 0 => Safe(0, false, value^)
          | Holds => steps(0, Substitution.in_exp(Builtins.env_init, elab))
          }
        };
      (result, EvaluatorState.get_incr_eval(state));
    };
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

/* Draw both complete programs and programs with indeterminate parts. */
let gen =
    (
      ~size=Programs.running.size,
      ~edits: int,
      ~labeled=false,
      ~original=false,
      st,
    )
    : case => {
  let options =
    original
      ? {
        ...Programs.running,
        shadows: true,
        own_label: false,
        unknowns: false,
        quotations: Programs.percent(50, st),
        size,
      }
      : {
        ...Programs.running,
        shadows: true,
        stuck: Programs.percent(70, st),
        unknowns: Programs.percent(70, st),
        quotations: Programs.percent(50, st),
        size,
      };
  {
    /* The statics generator also draws arbitrary patterns with
       repeated binders and calls to the label-dependent builtins. */
    exp:
      Programs.parse(
        labeled && Programs.percent(10, st)
          ? Test_Statics_Let.gen_labeled(2, st) : Programs.gen(options, st),
      ),
    edits:
      List.init(edits, ~f=_ =>
        Programs.percent(75, st)
          ? ProgramEdits.Misplace(QCheck.Gen.int_range(0, 5999, st))
          : ProgramEdits.gen(st)
      ),
  };
};

let report =
  fun
  | Safe(_, _, Counterexample({ at, why, _ })) =>
    Breaks(why ++ "\n" ++ Types.text(at))
  | (Safe(_) | Breaks(_) | Known_fault(_) | Too_long) as result => result;

/* Each edit starts with the same source program and its evaluator cache. */
let judge_edit = (~prev, exp, edit) => {
  let edited = ProgramEdits.apply(edit, exp);
  let (info, elab) = StandaloneProgram.statics_and_elab(edited);
  let (judged, cache) = run(~prev, ~max_steps=0, info, edited, elab);
  let judged =
    switch (report(judged)) {
    | Breaks(why) =>
      Breaks(
        Printf.sprintf(
          "with %s, %s\nThe edited program:\n%s",
          ProgramEdits.show(edit),
          why,
          Programs.show(edited),
        ),
      )
    | Safe(_)
    | Too_long
    | Known_fault(_) => judged
    };
  (judged, errors(info) > 0, !Id.Map.is_empty(cache.reused));
};

/* Keep #3551's stream and edit count alongside the broader generator.
   Both run the same properties, including on every incomplete draw. */
let law = (~original) => {
  /* Small programs, few steps and few edits, to be quick */
  let (size, edits, max_steps) =
    QuickAndSlow.is_quick_run
      ? (1, 1, 2) : original ? (5, 20, 40) : (4, 2, 40);
  let aim = QuickAndSlow.aim;
  let compared = aim(~minimum=20, "compared");
  let complete = aim(~minimum=original ? 20 : 0, "complete programs");
  let complete_edits = aim(~minimum=original ? 50 : 0, "complete edits");
  let counterexample =
    aim("known option_bind counterexamples to the value claim");
  let stepped = aim("of them stepped to the end");
  let left_out = aim(~minimum=2, "with a quantifier left out");
  let at_two_types = aim("with a type function at two types");
  let at_labels = aim("with one at a type with labels");
  let no_rules = aim("with a case without rules");
  let tested = aim(~minimum=1, "with a test");
  let with_error = aim("with an error");

  let known_fault = aim("broken by a known fault");
  let edited = aim(~minimum=50, "edits compared");
  let marked = aim(~minimum=1, "edits with an error");
  let reused = aim(~minimum=1, "edits reusing a result");

  let edited_known_fault = aim("edits broken by a known fault");
  let edited_too_long = aim("edits too long");
  QuickAndSlow.law(
    ~quick=1,
    ~count=80,
    ~aims=[
      compared,
      complete,
      complete_edits,
      counterexample,
      stepped,
      left_out,
      at_two_types,
      at_labels,
      no_rules,
      tested,
      with_error,
      known_fault,
      edited,
      marked,
      reused,
      edited_known_fault,
      edited_too_long,
    ],
    original
      ? "Progress and preservation for complete programs"
      : "Progress and preservation for all programs",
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
      gen(
        ~size,
        ~edits,
        ~original,
        ~labeled=!original && !QuickAndSlow.is_quick_run,
      ),
    ),
    ({ exp, edits }) => {
      let (info, elab) = StandaloneProgram.statics_and_elab(exp);
      let (judged, prev) =
        run(~prev=IncrEval.empty, ~max_steps, info, exp, elab);
      let reach = QuickAndSlow.reach;
      let check =
        fun
        | Complete => true
        | Incomplete
        | Counterexample(_) => false
        | Known_option_bind => {
            reach(counterexample);
            false;
          };
      switch (report(judged)) {
      | Breaks(why) => Alcotest.fail(why)
      | Known_fault(_) => reach(known_fault)
      | Too_long =>
        Alcotest.fail("a generated program exceeded the evaluation limit")
      | Safe(_, is_all, is_complete) =>
        if (errors(info) > 0) {
          reach(with_error);
        };
        let applied = applied(elab);
        List.iter(
          [
            (compared, true),
            (complete, check(is_complete)),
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
      List.iter(
        edits,
        ~f=edit => {
          let (result, has_error, did_reuse) = judge_edit(~prev, exp, edit);
          switch (result) {
          | Breaks(why) => Alcotest.fail(why)
          | Safe(_, _, is_complete) =>
            if (check(is_complete)) {
              reach(complete_edits);
            };
            reach(edited);
            if (has_error) {
              reach(marked);
            };
            if (did_reuse) {
              reach(reused);
            };
          | Known_fault(_) => reach(edited_known_fault)
          | Too_long => reach(edited_too_long)
          };
        },
      );
      switch (report(judged)) {
      | Safe(_, _, Complete) => true
      | Safe(_, _, Incomplete | Known_option_bind | Counterexample(_))
      | Known_fault(_)
      | Too_long
      | Breaks(_) =>
        original && QuickAndSlow.is_quick_run ? QCheck.assume_fail() : true
      };
    },
  );
};

let law_of = src => {
  let exp = Test_Evaluator_Prelude.parse_exp(src);
  let (info, elab) = StandaloneProgram.statics_and_elab(exp);
  fst(run(~prev=IncrEval.empty, ~max_steps=100, info, exp, elab));
};
let holds_of = src =>
  Alcotest.test_case(src, `Quick, () =>
    switch (report(law_of(src))) {
    | Safe(_) => ()
    | Breaks(why) => Alcotest.fail(why)
    | Known_fault(_)
    | Too_long => Alcotest.fail("the law says nothing of it")
    }
  );

let export_fault = src =>
  Test_Evaluator_Prelude.known_fault(src, () =>
    switch (report(law_of(src))) {
    | Known_fault(Module_exports) => false
    | Breaks(why) => Alcotest.fail(why)
    | Known_fault(Escaping_type)
    | Too_long => Alcotest.fail("wrong fault")
    | Safe(_) => true
    }
  );

/* The result of option_bind has an unknown payload type. Its caller can
   use the string as a number, a Bool or a function without a static error. */
let bound_string = {|case option_bind((Some(1) : Option(Int)), fun (x : Int) -> (Some("s") : Option(String))) | None => |};
let option_bind_fault = (~known=false, name, src) =>
  Test_Evaluator_Prelude.known_fault(name, () =>
    switch (law_of(src)) {
    | Safe(_, _, Known_option_bind) when known => false
    | Safe(_, _, Counterexample(_)) when !known => false
    | Safe(_, _, Counterexample({ why, _ }))
    | Breaks(why) => Alcotest.fail(why)
    | Safe(_) => true
    | Known_fault(_)
    | Too_long => Alcotest.fail("wrong fault")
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
          /* Any other parse would make this test meaningless. */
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
        let result = Test_Evaluator_Prelude.evaluate(elab);
        Alcotest.check(
          Test_Evaluator_Prelude.testable_core_exp,
          "the result",
          Test_Evaluator_Prelude.parse_exp("3 .a"),
          result,
        );
        Alcotest.check(
          Alcotest.bool,
          "the reason for stopping at the dot",
          true,
          Poly.equal(Final.check(info, result), Some(Marked)),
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
    export_fault("module M : { let x : Int } = { let x : ? = true } in M.x"),
    export_fault(
      "module M : { let f : ? } = { let f = fun x:Int -> x } in M.f(true)",
    ),
    holds_of("let t : (?,?) = (1,2) in let (a=_,_) = t in 1"),
    holds_of("let t : (?,?) = (a=1,2) in let (a=x,_) = t in x"),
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
    holds_of("let f : poly ? -> Int = typfun (a, b) -> 1 in f@<Int>"),
    holds_of("module M : { ?; let x : Int } = { let x = 1 } in M"),
    holds_of("of_alfa_exp ? + 1 end"),
    holds_of("let a = (a=3) in a.a"),
    holds_of("(?, 1 / 0, 2 ** (-1), true + 1, nope)"),
    holds_of({|int_of_string("a")|}),
    holds_of("let 1 = 2 in 3"),
    holds_of("case true | false => 1 end"),
    holds_of("if ? then 1 + 1 else 2 + 2"),
    holds_of("(true : ?) + 1"),
    holds_of("[1,true]"),
    holds_of("(a=1,a=true).a"),
    holds_of("((fun x : Int -> x) : ?) : Bool -> String"),
    holds_of({|string_sub("abc", 5, 9)|}),
    holds_of("let x : (a=Int) = true in x"),
    holds_of("forall x -> true"),
    holds_of("test ? end"),
    holds_of("test 1 end"),
    holds_of("let x = 1 in option_bind(None, fun x : Int -> Some(x))"),
    holds_of("((fun (x : Int, y : String) -> y) : ?)(_,42)(0)"),
    holds_of("(?, true + 1, 2 + 3, (3 : Int))"),
    holds_of("let _ = (?, true + 1, 2 + 3, (3 : Int)) in ()"),
    holds_of("let (x,y) = (true : ?) in x"),
    holds_of("((fun x -> x) : ?) : Int -> Int"),
    holds_of("option_bind(?, fun x : Int -> Some(x))"),
    holds_of("?(_,1)"),
    holds_of("(_=false):(?=Bool)"),
    holds_of("case true | None => 1 | Some(x) => 0 end"),
    holds_of(
      "fun (x : Int) -> option_bind((Some(x) : Option(Int)), Some@<Int>)",
    ),
    holds_of(
      {|let $e = of_alfa_exp 1 end in fun (y : Int) -> (string_length("a"), of_alfa_exp $e + 2 end)|},
    ),
    holds_of("let (a=x,b=y):(Int,Int)=(1,2) in x"),
    holds_of("option_bind(Some(1), (fun f:(Int,Int) -> None)(_,3))"),
    holds_of("let (x,x) = (1,true) in x"),
    holds_of(
      "let t=(a=1,b=true) in (project_labels(t,`a`), omit_all_labels(t))",
    ),
    holds_of("to_lvs(1)"),
    holds_of("let (a=f,b=_):(c=(Int->Int),d=Int)=? in f(1)"),
    holds_of("let (b=x,b=y):(a=Int,b=Bool)=(a=1,b=true) in x"),
    holds_of(
      "let f:(poly t -> String -> Int) = fun y:String -> 1 in f @<Bool,Int>(7)",
    ),
    holds_of("let (a=_,_=x):(a=Int,b=Int)=(a=1,b=2) in x"),
    holds_of("if true then 1 else 2"),
    holds_of("let f:Int -> Int = fun x -> x in f(1)"),
    ...List.append(law(~original=true), law(~original=false)),
  ],
);
