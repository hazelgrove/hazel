/* Progress and preservation for all programs (POPL 2019).
   Elaboration succeeds and has the program's type. Each step keeps
   that type. With no step left a term is final. For a complete program
   that means a value of its type or an undefined operation.

   Draw programs with and without holes, unknown types and marks. After
   each edit check the evaluator with the original program's cache.
   Check step prefixes as well when evaluation runs on. Report the
   number of steps checked and each bound separately for both streams. */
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
};
let fails = (at, why) =>
  Fails({
    at,
    why,
  });
let (&&&) = (first, second) =>
  switch (first) {
  | Holds => second
  | Fails(_) => first
  };

/* Read a term's type from what it carries. A function names its
   parameter's type, a list that of its elements, a constructor its
   own. A module is a tuple with labels. At elaboration only, use the
   marks and inferred names to check the casts. */
type said = {
  typ: option(Typ.t),
  /* the first part that its own types do not allow */
  misfit: option(string),
};

/* A tuple with a label hole records its inferred labels on the
   tuple until the cast can supply them. Read just those names and
   check the types of the actual fields, even beneath inserted casts
   and implicit type functions. */
let with_inferred_labels = (info, e: Exp.t, from: Typ.t) =>
  switch (e.term, from.term) {
  | (Asc(v, _), Prod(ts)) when List.exists(ts, ~f=TupleEntry.label_unknown) =>
    let v = Exp.strip_wrappers(v);
    switch (v.term, Statics.Map.lookup_exp(Exp.rep_id(v), info)) {
    | (
        Tuple(_),
        Some({
          label_inference:
            Some(MultiLabelInference({ introduced_labels, _ })),
          elab_syn_ty: { term: Prod(recorded), _ },
          _,
        }),
      )
        when List.length(ts) == List.length(recorded) =>
      let field = (t, label) =>
        switch (t, TupleEntry.known_label_name(label)) {
        | (Grammar.Unlabeled(ty), Some(name))
            when List.mem(introduced_labels, name, ~equal=String.equal) =>
          TupleEntry.labeled(name, ty)
        | _ => t
        };
      Typ.temp(Prod(List.map2_exn(ts, recorded, ~f=field)));
    | _ => from
    };
  | _ => from
  };

let read = (~source=?, ~complete=false, e: Exp.t): said => {
  let unmarked =
    Option.filter(source, ~f=info =>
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
      /* Only recovery from an error can introduce an inconsistent
         cast. Consistency already allows an unknown label. */
      if (Option.exists(unmarked, ~f=info =>
            !
              Typ.is_consistent(
                Final.variables(from, to_),
                with_inferred_labels(info, e, from),
                to_,
              )
          )) {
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
      ~stage=Option.is_none(source) ? Residual(complete) : Elaboration,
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
let has_type = (~source=?, ~complete=false, e: Exp.t, typ: Typ.t): verdict =>
  switch (read(~source?, ~complete, e)) {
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
  List.exists(Statics.Map.error_ids(info_map), ~f=id =>
    switch (Info.marks_of(Id.Map.find_exn(info_map, id))) {
    /* An error in a quotation has no mark of its own. */
    | [] => true
    | marks =>
      List.exists(
        marks,
        ~f=
          fun
          /* An error of the evaluation, which only a result can have */
          | DynamicError(_) => false
          | _ => true,
      )
    }
  );

let has_no_static_error = (e: Exp.t): verdict => {
  /* Each step is checked once. Keeping the previous thousand info
     maps in the editor's cache can exhaust the heap on a long trace.
     We need the marks, without copies at the equivalent cursor ids. */
  let (_, _, info_map) =
    Statics.uexp_to_info_map(
      ~ctx=Builtins.ctx_init(None),
      ~ancestors=[],
      e,
      Statics.Map.empty,
    );
  has_static_error(info_map) ? fails(e, "it has a static error") : Holds;
};

/* What makes a term incomplete: a hole, and a type that is `?` as written or as
   statics leaves it, which is that of a parameter that nothing says, or of an
   empty list. For the type of a builtin see [unknown_builtins]. */
type gaps = {
  hole: bool,
  typ: bool,
};
let gaps = (e: Exp.t): gaps => {
  let hole = ref(false);
  let typ = ref(false);
  let rec f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | LivelitName(_)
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
    /* A livelit name waits for a model (Triggers.expand_livelit).
       When it has one, check that model for gaps like any argument. */
    switch (e.term) {
    | Ap(_, fn, model) =>
      switch (Exp.strip_wrappers(fn).term) {
      | LivelitName(_) => f_exp(continue, model)
      | _ => continue(e)
      }
    | _ => continue(e)
    };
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

/* The builtins with a `?` in their type that a program names, given its
   elaboration. A name that the program defines itself is not free in it. */
let unknown_builtins = (elab: Exp.t): list(Var.t) =>
  List.filter(Exp.free_vars(elab), ~f=x =>
    Option.exists(
      Ctx.lookup_var(Builtins.ctx_init(None), x), ~f=(entry: Ctx.var_entry) =>
      Typ.has_unknown(entry.typ)
    )
  );

type endpoint =
  | Finished
  | Size_limit
  | Step_limit;

type trace = {
  steps: int,
  endpoint,
  evaluated: bool,
  complete: bool,
  other_steps: int,
};
type judged =
  | Safe(trace)
  | Breaks(string);

let evaluator_limit = 100_000;
let step_limit = 512;
let size_limit = 3000;

/* A probe may have captured a closure over the local environment. */
let sample_value = (sample: Sample.t) =>
  Substitution.in_exp(Builtins.env_init, sample.value);

/* A probe may be on the body inside transparent wrappers. */
let rec probes = (state, e: Exp.t) =>
  switch (
    Sample.Map.lookup(Exp.rep_id(e), EvaluatorState.get_probes(state)),
    e.term,
  ) {
  | (Some(samples), _) => samples
  | (None, Asc(v, _) | Parens(v) | Projector(_, v)) => probes(state, v)
  | (None, _) => []
  };

/* Measure the result as in EvalResult, with the ordinary display settings. */
let result_editor = e => {
  let settings = Web.Settings.Model.init.core;
  let editor = Web.CodeSelectable.Model.mk_from_exp(~settings, ~root=Exp, e);
  Web.CodeSelectable.Update.calculate(
    ~settings,
    ~is_dynamic_term=true,
    ~stitch=_ => e,
    ~dynamics=Dynamics.Map.empty,
    ~is_edited=true,
    editor,
  );
};

/* Keep only errors with a place on the page, keyed by the term at fault. */
let displayed_errors = (editor: Web.CodeSelectable.Model.t) => {
  let measured = editor.editor.syntax.measured;
  let info_map = editor.statics.info_map;
  List.fold(editor.statics.error_ids, ~init=Statics.Map.empty, ~f=(shown, id) =>
    switch (Haz3lcore.ErrorSites.located(~info_map, ~measured, id)) {
    | None => shown
    | Some(_) =>
      Id.Map.set(shown, ~key=id, ~data=Id.Map.find_exn(info_map, id))
    }
  );
};

/* Ask for the marks only after deciding what failed independently. */
let classify = (~probe=false, info, e) => {
  let observed = Final.observe(~probe, info, e);
  switch (observed.required) {
  | [] => observed.status
  | [_, ..._] =>
    /* A probe, unlike a displayed result, can share a function between
       several calls. Give each occurrence its own id as the editor does. */
    let (e, observed) =
      if (probe) {
        let e = Exp.replace_all_ids(e);
        (e, Final.observe(~probe, info, e));
      } else {
        (e, observed);
      };
    Final.classify(~shown=displayed_errors(result_editor(e)), observed);
  };
};

/* A test steps to (), so check each report against the return from that call. */
let test_results = (~complete, info, state) => {
  let agrees = (sample, report: TestMap.instance_report) => {
    let e = sample_value(sample);
    switch (e.term, report.status) {
    | (Atom(Bool(b)), Pass) => b
    | (Atom(Bool(b)), Fail) => !b
    | (Atom(Bool(_)), Indet)
    | (_, Pass | Fail) => false
    | (_, Indet) =>
      /* Any non-Bool value fails the test's unboxing demand. */
      switch (classify(~probe=true, info, e)) {
      | Indeterminate(Undefined_operation | Proposition) => true
      | Value
      | Indeterminate(Hole | Failed_cast | Marked | Unbound) => !complete
      | Unexplained(_) => false
      }
    };
  };
  /* A test can run several times or not at all. The samples of
     executed source sites and the reports must agree in both directions.
     The bodies of the reports include the casts the evaluator saw. */
  let calls =
    Id.Map.filter_mapi(
      EvaluatorState.get_probes(state), ~f=(~key as id, ~data as samples) =>
      switch (Statics.Map.lookup_exp(id, info)) {
      | Some({ user_term: { term: Test(_) | HintedTest(_), _ } as site, _ }) =>
        Some((site, List.length(samples)))
      | _ => None
      }
    );
  let reports = TestMap.to_list(EvaluatorState.get_tests(state));
  let mismatch = ((id, instances): TestMap.report) =>
    switch (Id.Map.find(calls, id), instances) {
    | (
        Some((_, n)),
        [{ exp: { term: Test(body) | HintedTest(body, _), _ }, _ }, ..._],
      ) =>
      let returns = probes(state, body);
      n == List.length(instances)
      && n == List.length(returns)
      && List.for_all2_exn(returns, instances, ~f=agrees)
        ? None : Some(body);
    | (_, [r, ..._]) => Some(r.exp)
    | (_, []) => None
    };
  switch (List.find_map(reports, ~f=mismatch)) {
  | Some(body) =>
    fails(body, "a test did not give the reported Bool or a reason")
  | None =>
    Id.Map.fold(calls, ~init=Holds, ~f=(~key as id, ~data as (site, _), ok) =>
      Option.is_some(TestMap.lookup(id, reports))
        ? ok : fails(site, "a test has no report")
    )
  };
};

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

/* The six reasons for indeterminacy. */
let reason =
  fun
  | Final.Hole => "A hole needs filling, as in ? + 1."
  | Failed_cast => "A value fails a type demand, as in (true : ?) + 1."
  | Marked => "Statics marks the operation, as in let a = (a=3) in a.a."
  | Unbound => "A name has no binding, as in nope + 1."
  | Undefined_operation => "The operation has no value on its arguments, as in 1 / 0."
  | Proposition => "A proposition is not computed, as in forall x -> true.";

/* ---- The properties ---- */

/* A complete program has no errors, holes or unknown types in the source,
   elaboration or types of the builtins it uses. */
let is_complete = (info_map: Statics.Map.t, exp: Exp.t, elab: Exp.t): bool =>
  !has_static_error(info_map)
  && List.for_all(
       [exp, elab],
       ~f=e => {
         let { hole, typ } = gaps(e);
         !hole && !typ;
       },
     )
  && List.is_empty(unknown_builtins(elab));

/* If a program has type typ, so does its elaboration. */
let elaboration_keeps_type = (info, elab: Exp.t, typ: Typ.t): verdict =>
  property("elaboration keeps the type", has_type(~source=info, elab, typ));

/* Every step keeps the program's type. */
let preservation = (~complete, ~check_statics, e, next, typ) =>
  property(
    "preservation",
    ~after_step_from=e,
    has_type(~complete, next, typ)
    &&& (check_statics ? has_no_static_error(next) : Holds),
  );

/* When no step is possible, every strict part is a value or has a reason to stop. */
let progress = status =>
  property(
    "progress",
    switch (status) {
    | Final.Value
    | Indeterminate(_) => Holds
    | Unexplained(e) => fails(e, "no reason to stop")
    },
  );

/* In a complete program only an undefined operation such as 1 / 0 can block a
   result, or a proposition. */
let progress_for_complete_programs = (e, status) =>
  property(
    "progress for complete programs",
    switch (status) {
    | Final.Value
    | Indeterminate(Undefined_operation | Proposition) => Holds
    | Indeterminate((Hole | Failed_cast | Marked | Unbound) as why) =>
      fails(e, "expected a value. " ++ reason(why))
    | Unexplained(stuck) => fails(stuck, "no reason to stop")
    },
  );

let final = (~complete, ~probe=false, info, e) => {
  let status = classify(~probe, info, e);
  progress(status)
  &&& (complete ? progress_for_complete_programs(e, status) : Holds);
};

/* Every sampled return is final, even if discarded, and a test needs a Bool or a reason. */
let nothing_stuck_inside = (~complete, info, state) =>
  property(
    "nothing stuck inside",
    all(samples(state), ~f=s =>
      final(~complete, ~probe=true, info, sample_value(s))
    )
    &&& test_results(~complete, info, state),
  );

/* The evaluator reports an operation without a result, for the list of the
   problems, exactly if one was tried, also if its value is dropped. */
let errors_are_reported = (e, state) => {
  let tried =
    List.exists(samples(state), ~f=s =>
      !List.is_empty(Final.error_holes(sample_value(s)))
    );
  let reported = !Id.Map.is_empty(EvaluatorState.get_errors(state));
  property(
    "errors are reported",
    Bool.equal(tried, reported)
      ? Holds
      : fails(
          e,
          tried ? "an error is not reported" : "there is no such error",
        ),
  );
};

/* A completed evaluation preserves the program's type. */
let result_keeps_type = (~complete, v, typ) =>
  property("the evaluator preserves the type", has_type(~complete, v, typ));

/* ---- How they are tested ---- */

let breaks = ({ at, why }) => Breaks(why ++ "\n" ++ Types.text(at));

/* Check each step, up to the work limits, and progress when no step is offered. */
let check_steps =
    (~order, ~max_steps, ~complete, ~evaluated, info_map, elab, typ) => {
  let other = ref(0);
  let choose =
    Option.map(order, ~f=seed =>
      Test_Evaluator_Prelude.choose_step(seed, other)
    );
  /* Substitution can expose unelaborated library bodies. Only the
     additional source check needs the program to be library-free. */
  let check_statics = complete && List.is_empty(Exp.free_vars(elab));
  let rec steps = (n, e) => {
    let stop = endpoint =>
      Safe({
        steps: n,
        other_steps: other^,
        endpoint,
        evaluated,
        complete,
      });
    if (n >= max_steps) {
      stop(Step_limit);
    } else if (Test_Evaluator_Prelude.is_larger_than(size_limit, e)) {
      stop(Size_limit);
    } else {
      switch (Test_Evaluator_Prelude.single_step(~choose?, e)) {
      | None =>
        switch (final(~complete, info_map, e)) {
        | Holds => stop(Finished)
        | Fails(problem) => breaks(problem)
        }
      | Some(next) =>
        switch (preservation(~complete, ~check_statics, e, next, typ)) {
        | Fails(problem) => breaks(problem)
        | Holds => steps(n + 1, next)
        }
      };
    };
  };
  /* StepperView also starts with the library substituted. */
  let first = Substitution.in_exp(Builtins.env_init, elab);
  switch (
    property("closing over the library", has_type(~complete, first, typ))
  ) {
  | Holds => steps(0, first)
  | Fails(problem) => breaks(problem)
  };
};

let evaluate = (~prev, info, exp, elab) => {
  let eval_info =
    Test_Evaluator_Prelude.eval_info_with_probes(
      {
        all: true,
        own: [],
      },
      exp,
      info,
    );
  Evaluator.evaluate_and_limit(
    ~prev,
    ~eval_info,
    ~env=Builtins.env_init,
    ~step_limit=evaluator_limit,
    elab,
  );
};

/* Check elaboration, the evaluator and its discarded results, then the stepper. */
let run = (~prev, ~order=?, ~max_steps, info, exp, elab) => {
  let typ = Test_Evaluator_Prelude.elaborated_type(info, exp);
  let complete = is_complete(info, exp, elab);
  switch (elaboration_keeps_type(info, elab, typ)) {
  | Fails(problem) => (breaks(problem), IncrEval.empty)
  | Holds =>
    switch (evaluate(~prev, info, exp, elab)) {
    | StepLimitExceeded => (
        check_steps(
          ~order,
          ~max_steps,
          ~complete,
          ~evaluated=false,
          info,
          elab,
          typ,
        ),
        IncrEval.empty,
      )
    | LimitedCompleted((v, state)) =>
      let result =
        switch (
          final(~complete, info, v)
          &&& nothing_stuck_inside(~complete, info, state)
          &&& errors_are_reported(elab, state)
          &&& result_keeps_type(~complete, v, typ)
        ) {
        | Fails(problem) => breaks(problem)
        | Holds =>
          check_steps(
            ~order,
            ~max_steps,
            ~complete,
            ~evaluated=true,
            info,
            elab,
            typ,
          )
        };
      (result, EvaluatorState.get_incr_eval(state));
    }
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

/* An original and a change to try with its evaluation cache. */
type case = {
  exp: Exp.t,
  edit: ProgramEdits.edit,
  order: option(int),
  may_diverge: bool,
};

/* Most draws show just one result. Keep the full generator in both
   streams, including programs that show every recursive call together.
   Long runs and sweeps add new programs as well as new edits. */
let gen = (~original, st): case => {
  let quick = QuickAndSlow.is_quick_run;
  let wide = !quick && Programs.percent(5, st);
  let size = wide && Programs.percent(20, st) ? Programs.running.size : 1;
  let options =
    original
      ? {
        ...Programs.running,
        shadows: true,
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
  /* Also exercise other orders, including substituting a definition
     before it has been evaluated. Replay the choices on an edit. */
  let order =
    Programs.percent(25, st)
      ? Some(QCheck.Gen.int_bound(1_000_000, st)) : None;
  let edit =
    Programs.percent(75, st)
      ? ProgramEdits.Misplace(QCheck.Gen.int_range(0, 5999, st))
      : ProgramEdits.gen(st);
  /* The statics generator draws arbitrary patterns, label builtins and
     mutually recursive functions. Only Programs ensures calls terminate. */
  let labeled = !original && (quick || Programs.percent(10, st));
  let src =
    labeled
      ? Test_Statics_Let.gen_labeled(quick ? 1 : 2, st)
      : quick
          ? Programs.gen_typed(options, st).alone
          : Programs.gen(~one_result=!wide, options, st);
  {
    exp: Programs.parse(src),
    edit,
    order,
    may_diverge: labeled,
  };
};

/* Each edit gets its own trace. Its evaluation uses the original cache. */
let judge_edit = (~prev, ~order, ~max_steps, exp, edit) => {
  let edited = ProgramEdits.apply(edit, exp);
  let (info, elab) = StandaloneProgram.statics_and_elab(edited);
  let (judged, cache) = run(~prev, ~order?, ~max_steps, info, edited, elab);
  let judged =
    switch (judged) {
    | Breaks(why) =>
      Breaks(
        Printf.sprintf(
          "with %s, %s\nThe edited program:\n%s",
          ProgramEdits.show(edit),
          why,
          Programs.show(edited),
        ),
      )
    | Safe(_) => judged
    };
  (judged, has_static_error(info), !Id.Map.is_empty(cache.reused));
};

/* A labeled let or an edit can introduce an unbounded recursive call.
   Count its checked step prefix separately from a returned result. */
let trace_counts = what => {
  let count = text => QuickAndSlow.aim(what ++ " " ++ text);
  let steps = count("steps checked");
  let other = count("choices beyond the first");
  let finished = count("traces to the end");
  let limited =
    count(Printf.sprintf("traces stopped at %d steps", step_limit));
  let large =
    count(Printf.sprintf("traces over %d expressions", size_limit));
  let ran_on =
    count(Printf.sprintf("evaluations over %d steps", evaluator_limit));
  let record = (~compared, trace: trace) => {
    steps.reached = steps.reached + trace.steps;
    other.reached = other.reached + trace.other_steps;
    QuickAndSlow.reach(
      switch (trace.endpoint) {
      | Finished => finished
      | Size_limit => large
      | Step_limit => limited
      },
    );
    QuickAndSlow.reach(trace.evaluated ? compared : ran_on);
  };
  ([steps, other, finished, limited, large, ran_on], record);
};

/* Count complete programs separately even though the laws check every draw. */
let coverage = (~original) => {
  let aim = QuickAndSlow.aim;
  let compared = aim(~minimum=20, "compared");
  let complete = aim(~minimum=original ? 20 : 0, "complete programs");
  let complete_edits = aim(~minimum=original ? 5 : 0, "complete edits");
  let (program_counts, record_program) = trace_counts("program");
  let (edit_counts, record_edit) = trace_counts("edit");
  let left_out = aim(~minimum=2, "with a quantifier left out");
  let at_two_types = aim("with a type function at two types");
  let at_labels = aim("with one at a type with labels");
  let no_rules = aim("with a case without rules");
  let tested = aim(~minimum=1, "with a test");
  let with_error = aim("with an error");

  let edited = aim(~minimum=50, "edits compared");
  let marked = aim(~minimum=1, "edits with an error");
  let reused = aim(~minimum=1, "edits reusing a result");

  let aims =
    [
      compared,
      complete,
      complete_edits,
      left_out,
      at_two_types,
      at_labels,
      no_rules,
      tested,
      with_error,
      edited,
      marked,
      reused,
    ]
    @ program_counts
    @ edit_counts;
  let reach = QuickAndSlow.reach;
  let program = (~may_diverge, info, exp, elab, judged) => {
    switch (judged) {
    | Breaks(why) => Alcotest.fail(why)
    | Safe(trace) =>
      record_program(~compared, trace);
      if (!trace.evaluated && !may_diverge) {
        Alcotest.fail("a generated program exceeded the evaluation limit");
      };
      if (has_static_error(info)) {
        reach(with_error);
      };
      let applied = applied(elab);
      List.iter(
        [
          (complete, trace.complete),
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
  };
  let edit = ((result, has_error, did_reuse)) => {
    switch (result) {
    | Breaks(why) => Alcotest.fail(why)
    | Safe(trace) =>
      record_edit(~compared=edited, trace);
      if (trace.complete) {
        reach(complete_edits);
      };
      if (has_error) {
        reach(marked);
      };
      if (did_reuse) {
        reach(reused);
      };
    };
  };
  (aims, program, edit);
};

/* Both streams check every program and edit, including incomplete ones. */
let law = (~original) => {
  let max_steps = QuickAndSlow.is_quick_run ? 2 : step_limit;
  let (aims, program, edited) = coverage(~original);
  QuickAndSlow.law(
    ~quick=1,
    ~count=80,
    ~aims,
    original
      ? "Progress and preservation for complete programs"
      : "Progress and preservation for all programs",
    QCheck.make(
      ~print=
        ({ exp, order, _ }) =>
          switch (order) {
          | None => Programs.show(exp)
          | Some(seed) =>
            Printf.sprintf(
              "step choices from %d\n%s",
              seed,
              Programs.show(exp),
            )
          },
      ~shrink=
        (drawn, yield) =>
          Programs.shrink(drawn.exp, exp =>
            yield({
              ...drawn,
              exp,
            })
          ),
      gen(~original),
    ),
    ({ exp, edit, order, may_diverge }) => {
      let (info, elab) = StandaloneProgram.statics_and_elab(exp);
      let (judged, prev) =
        run(~prev=IncrEval.empty, ~order?, ~max_steps, info, exp, elab);
      program(~may_diverge, info, exp, elab, judged);
      edited(judge_edit(~prev, ~order, ~max_steps, exp, edit));
      true;
    },
  );
};

/* Use the same limits and counters as a draw from gen_labeled. */
let recursive_let = () => {
  let (aims, program, _) = coverage(~original=false);
  let check = src => {
    let exp = Programs.parse(src);
    let (info, elab) = StandaloneProgram.statics_and_elab(exp);
    let (judged, _) =
      run(~prev=IncrEval.empty, ~max_steps=step_limit, info, exp, elab);
    program(~may_diverge=true, info, exp, elab, judged);
  };
  let count = (what, expected) => {
    let aim = List.find_exn(aims, ~f=a => String.equal(a.what, what));
    Alcotest.(check(int))(what, expected, aim.reached);
  };
  check("(let (f, g) = (fun x -> f(1), fun y -> 1) in f(1))");
  count("program steps checked", step_limit);
  count(
    Printf.sprintf("program evaluations over %d steps", evaluator_limit),
    1,
  );
  count("compared", 0);
  check("(let (f, g) = (fun x -> 1, fun y -> 1) in f(1))");
  count("program traces to the end", 1);
  count("compared", 1);
  /* The call finished. For static completeness the parameters also need
     known types. */
  check(
    "(let (f : Int -> Int, g : Int -> Int) = (fun x -> 1, fun y -> 1) in f(1))",
  );
  count("complete programs", 1);
};

let check_example = (info, exp, elab) =>
  switch (
    fst(run(~prev=IncrEval.empty, ~max_steps=step_limit, info, exp, elab))
  ) {
  | Safe({ evaluated: false, _ }) =>
    Alcotest.fail("the example exceeded the evaluation limit")
  | Safe({ endpoint: Finished, complete, _ }) => complete
  | Safe(_) => Alcotest.fail("the example exceeded a stepper limit")
  | Breaks(why) => Alcotest.fail(why)
  };

/* Programs normally picks exhaustive cases and safe divisors and
   exponents. Call the same function just below, at and above a
   literal. Each call tests both a pattern whose payload type is open
   and an operation whose right operand crosses zero. */
let near_a_literal = {
  let gen = st => {
    let n = QCheck.Gen.int_range(1, 100, st);
    let p = Printf.sprintf("C(%d)", n);
    let branch =
      Programs.pick(
        [
          "case C(x) | " ++ p ++ " => true end",
          "let " ++ p ++ " = C(x) in true",
          "(fun " ++ p ++ " -> true)(C(x))",
        ],
        st,
      );
    let use =
      Programs.pick(
        [
          "(" ++ branch ++ ")",
          "test " ++ branch ++ " end",
          "(let _ = (" ++ branch ++ ") in ())",
        ],
        st,
      );
    Printf.sprintf(
      "type T = + C(?) in let f = fun x : Int -> (%s, x %s (x - %d)) in (f(%d), f(%d), f(%d))",
      use,
      Programs.pick(["/", "**"], st),
      n,
      n - 1,
      n,
      n + 1,
    );
  };
  QuickAndSlow.law(
    ~quick=1,
    ~count=18,
    "Progress and preservation on either side of a literal",
    QCheck.make(~print=Fn.id, gen),
    src => {
      let exp = Programs.parse(src);
      let (info, elab) = StandaloneProgram.statics_and_elab(exp);
      ignore(check_example(info, exp, elab));
      true;
    },
  );
};

/* Every operation that can fail, at operands on both sides of what it accepts
   and at holes, also when it ends up in a function's body. */
let operations_on_any_operands = {
  let gen = st => {
    let pick = options => Programs.pick(options, st);
    let value = () =>
      pick([
        "1",
        {|"a"|},
        "?",
        "A",
        "B(1)",
        "B(true)",
        "[]",
        "[A]",
        "(A, 1)",
        "(1, fun x -> x)",
        "fun x -> A",
        "fun x -> A",
        "fun x -> B(1)",
        "string_length",
        "B",
      ]);
    let text = () => pick([{|"a"|}, {|"1"|}, "?"]);
    let pattern = () => pick([{|"["|}, {|"["|}, {|"a"|}, "?"]);
    let number = () => pick(["0", "1", "(-1)", "?"]);
    let call = (name, args) =>
      name ++ "(" ++ String.concat(~sep=", ", args) ++ ")";
    let operation = () =>
      switch (
        pick([
          `Compare,
          `Compare,
          `Compare,
          `Match,
          `Replace,
          `Search,
          `Sub,
          `Parse,
          `Arithmetic,
        ])
      ) {
      | `Compare =>
        Printf.sprintf(
          "((%s) : ?) %s ((%s) : ?)",
          value(),
          pick(["==", "!="]),
          value(),
        )
      | `Match => call("string_match", [pattern(), text()])
      | `Replace => call("string_replace", [pattern(), text(), text()])
      | `Search => call("string_search", [pattern(), text(), number()])
      | `Sub => call("string_sub", [text(), number(), number()])
      | `Parse =>
        call(
          pick([
            "int_of_string",
            "sint_of_string",
            "nat_of_string",
            "float_of_string",
            "bool_of_string",
          ]),
          [text()],
        )
      | `Arithmetic =>
        let (a, b) = (number(), number());
        pick([
          a ++ " / " ++ b,
          a ++ " ** " ++ b, /* By a negative number it raises: #2861 */
          call("int_mod", [a, pick(["0", "1", "2", "?"])]),
        ]);
      };
    let payload = pick(["?", "Int", "(a=Int)", "(?=Int)", "(?=Int)"]);
    Printf.sprintf("type T = + A + B(%s) in ", payload)
    ++ {
      let operations =
        List.init(4, ~f=_ => operation()) |> String.concat(~sep=", ");
      Programs.percent(30, st)
        ? "let x = (" ++ operations ++ ") in fun y -> (x, y)"
        : "(" ++ operations ++ ")";
    };
  };
  QuickAndSlow.law(
    ~quick=2,
    ~count=150,
    "Progress and preservation for an operation on any operands",
    QCheck.make(~print=Fn.id, gen),
    src => {
      let exp = Programs.parse(src);
      let (info, elab) = StandaloneProgram.statics_and_elab(exp);
      ignore(check_example(info, exp, elab));
      true;
    },
  );
};

let holds_of = (~speed=`Slow, ~require_complete=false, src) =>
  Alcotest.test_case(
    src,
    speed,
    () => {
      let exp = Test_Evaluator_Prelude.parse_exp(src);
      let (info, elab) = StandaloneProgram.statics_and_elab(exp);
      let complete = check_example(info, exp, elab);
      if (require_complete && !complete) {
        Alcotest.fail("expected a complete program");
      };
    },
  );

/* No static error and no hole, and yet no complete program: it names a builtin
   with a `?` in its type. The other types are written, as `Some(1)` in an argument
   of option_bind is `Some@<?>(1)`. */
let names_unknown_builtin = src =>
  Alcotest.test_case(
    "Not complete: " ++ src,
    `Slow,
    () => {
      let exp = Test_Evaluator_Prelude.parse_exp(src);
      let (info, elab) = StandaloneProgram.statics_and_elab(exp);
      Alcotest.(check(bool))(
        "no other `?`",
        false,
        has_unknown_type(exp) || has_unknown_type(elab),
      );
      Alcotest.(check(bool))(
        "a `?` in the type of a builtin",
        true,
        !has_static_error(info) && !List.is_empty(unknown_builtins(elab)),
      );
      Alcotest.(check(bool))(
        "incomplete",
        false,
        check_example(info, exp, elab),
      );
    },
  );

/* A definition of the same name whose type is written in full, and a call */
let own_option_bind = "let option_bind : (Option(Int), Int -> Option(Int)) -> Option(Int) = fun (o, f) -> case o | None => None | Some(x) => f(x) end";
let bound_number = "case option_bind(Some(3), fun (x : Int) -> Some(x + 1)) | None => 0 | Some(y) => y end";
/* The result of option_bind has an unknown payload type. Its caller can
   use the string as a number, a Bool or a function without a static error. */
let bound_string = {|case option_bind((Some(1) : Option(Int)), fun (x : Int) -> (Some("s") : Option(String))) | None => |};

/* Present proposed stopping places to the judge without running them.
   A hole elsewhere cannot explain a reducible sibling or an invented error. */
let expect_stop = (msg, expected, e) =>
  Alcotest.(check(bool))(
    msg,
    expected,
    switch (Final.classify(Final.observe(Statics.Map.empty, e))) {
    | Value
    | Indeterminate(_) => true
    | Unexplained(_) => false
    },
  );

let quotations = () =>
  List.iter(
    [
      "of_alfa_exp $e + 1 end",
      "of_alfa_exp $e + ? end",
      "of_alfa_pat $p : Num end",
      "of_alfa_typ $t -> Num end",
      "of_alfa_tpat $a end",
    ],
    ~f=src => {
      let exp = Test_Evaluator_Prelude.parse_exp(src);
      expect_stop(src, false, exp);
      let (info, elab) = StandaloneProgram.statics_and_elab(exp);
      ignore(check_example(info, exp, elab));
    },
  );

let arguments = () => {
  let i = Typ.temp(Atom(Int));
  let tag =
    ConstructorMap.Variant("A", ConstructorMap.empty_variant_ann, Some(i));
  let arrow = Typ.temp(Arrow(i, Typ.temp(Sum([tag]))));
  let apply = f =>
    Exp.temp(Ap(Forward, Exp.temp(f), Exp.temp(Atom(Bool(true)))));
  let stored = apply(Constructor("A", Some(Some(arrow))));
  let demand = apply(BuiltinFun("int_of_string"));
  let wrong = (msg, expected, reading) =>
    Alcotest.(check(bool))(msg, expected, Option.is_some(reading.misfit));
  wrong("the constructor stores this argument", true, read(stored));
  wrong(
    "the elaboration must check it",
    true,
    read(~source=Statics.Map.empty, demand),
  );
  wrong("a complete call must agree", true, read(~complete=true, demand));
  wrong("a call can expose a failed demand", false, read(demand));
  let label_hole = entry =>
    Grammar.Labeled(IdTagged.IdTag.temp(), Label.temp(EmptyHole), entry);
  let b = Exp.temp(Atom(Bool(true)));
  let pair = Exp.temp(Tuple([Unlabeled(b), label_hole(b)]));
  let target = Typ.temp(Prod([Unlabeled(i), label_hole(Types.unknown)]));
  wrong(
    "a label hole cannot justify a cast of Bool to Int",
    true,
    read(~source=Statics.Map.empty, Exp.temp(Asc(pair, target))),
  );
};

let branches = () => {
  let residual = src => read(Test_Evaluator_Prelude.parse_exp(src));
  let pair =
    Typ.temp(
      Prod([
        Unlabeled(Typ.temp(Atom(Int))),
        Unlabeled(Typ.temp(Atom(Bool))),
      ]),
    );
  let together = src => {
    let { typ, misfit } = residual(src);
    Alcotest.(check(bool))(
      src,
      true,
      Option.is_none(misfit) && Option.exists(typ, ~f=Types.agree(pair)),
    );
  };
  together("if ? then (1, ?) else (?, true)");
  together("case ? | true => (?, true) | false => (1, ?) end");
  Alcotest.(check(bool))(
    "Int and Bool still conflict",
    true,
    Option.is_some(residual("if ? then 1 else true").misfit),
  );
};

let branch_examples = [
  Alcotest.test_case("complementary branch refinements", `Quick, branches),
  holds_of(
    ~speed=`Quick,
    "let a : ? = 1 in let b : ? = true in if ? then (a, ?) else (?, b)",
  ),
  /* Binding the holes too leaves the tuples without outer casts. */
  holds_of(
    ~speed=`Quick,
    "let a : ? = 1 in let b : ? = true in let c : ? = ? in if ? then (a, c) else (c, b)",
  ),
  holds_of(
    ~speed=`Quick,
    "let a : ? = 1 in let b : ? = true in case ? | true => (x=a,y=?) | false => (x=?,y=b) end",
  ),
];

let operations = () => {
  /* Whether to stop here is right, before asking for the marks. */
  let expect_stop = (msg, expected, e) =>
    Alcotest.(check(bool))(
      msg,
      expected,
      switch (Final.observe(Statics.Map.empty, e).status) {
      | Value
      | Indeterminate(_) => true
      | Unexplained(_) => false
      },
    );
  let n = i => Exp.temp(Atom(Int(Bigint.of_int(i))));
  let div = b => Exp.temp(BinOp(Int(Divide), n(8), n(b)));
  let error = (e, err) => Exp.temp(DynamicErrorHole(e, err));
  let parse = s =>
    Exp.temp(
      Ap(
        Forward,
        Exp.temp(BuiltinFun("int_of_string")),
        Exp.temp(Atom(String(s))),
      ),
    );
  expect_stop("a call still to perform", false, parse("not a number"));
  expect_stop(
    "a partial conversion",
    true,
    error(parse("not a number"), InvalidOfString),
  );
  expect_stop("a defined conversion", false, parse("34"));
  expect_stop("an operation still to perform", false, div(0));
  expect_stop("the right error", true, error(div(0), DivideByZero));
  expect_stop("the wrong error", false, error(div(0), NegativeExponent));
  expect_stop("no error", false, error(div(2), DivideByZero));
  /* The mark has to say what went wrong, at the operation itself. */
  let marked = (msg, expected, ~marks, e, op) => {
    let (info, _) = StandaloneProgram.statics_and_elab(e);
    let shown = Statics.set_marks_exp(info, op, marks);
    Alcotest.(check(bool))(
      msg,
      expected,
      switch (Final.classify(~shown, Final.observe(Statics.Map.empty, e))) {
      | Value
      | Indeterminate(Undefined_operation) => true
      | Indeterminate(_)
      | Unexplained(_) => false
      },
    );
  };
  let op = Exp.fresh(BinOp(Int(Divide), n(8), n(0)));
  let hole = Exp.fresh(DynamicErrorHole(op, DivideByZero));
  let within = body => Exp.fresh(Fun(Pat.fresh(Wild), body, None, None));
  let f = within(hole);
  expect_stop(
    "an error without a reason, in a function",
    false,
    within(error(div(2), DivideByZero)),
  );
  let call = (name, args) =>
    Exp.temp(
      Ap(
        Forward,
        Exp.temp(BuiltinFun(name)),
        Exp.temp(Tuple(List.map(args, ~f=x => Grammar.Unlabeled(x)))),
      ),
    );
  let s = s => Exp.temp(Atom(String(s)));
  let open_ = Exp.temp(EmptyHole);
  List.iter(
    [
      (true, "string_match", [s("["), s("x")]),
      (false, "string_match", [s("["), open_]),
      (true, "string_replace", [s("["), s("x"), s("y")]),
      (false, "string_replace", [s("["), s("x"), open_]),
      (true, "string_search", [s("["), s("x"), n(0)]),
      (false, "string_search", [s("["), open_, n(0)]),
    ],
    ~f=((expected, name, args)) => {
      let e = call(name, args);
      expect_stop(Types.text(e), expected, error(e, InvalidPattern));
    },
  );
  List.iter(
    [("on its own", hole), ("in a function", f)],
    ~f=((where, e)) => {
      let marked = (msg, expected, marks) =>
        marked(msg ++ " " ++ where, expected, ~marks, e, op);
      marked("the error", true, [DynamicError(DivideByZero)]);
      marked("another error", false, [DynamicError(NegativeExponent)]);
      marked("no mark", false, []);
    },
  );
  expect_stop(
    "numbers compare",
    false,
    Exp.temp(BinOp(Poly(Equals), n(1), n(2))),
  );
  let variant = c =>
    ConstructorMap.Variant(
      c,
      ConstructorMap.empty_variant_ann,
      Some(Types.unknown),
    );
  let sum = Typ.temp(Sum([variant("A"), variant("B")]));
  let tag = c =>
    Exp.temp(
      Constructor(c, Some(Some(Typ.temp(Arrow(Types.unknown, sum))))),
    );
  let wrap = (c, v) => Exp.temp(Ap(Forward, tag(c), v));
  let eq = (x, y) =>
    error(Exp.temp(BinOp(Poly(Equals), x, y)), Incomparable);
  let left = wrap("A", n(0));
  let right = wrap("A", Exp.temp(Atom(Bool(true))));
  let pair = (k, v) => Exp.temp(Tuple([Unlabeled(n(k)), Unlabeled(v)]));
  expect_stop("the hidden data disagree", true, eq(left, right));
  expect_stop(
    "two different tags",
    false,
    eq(left, wrap("B", Exp.temp(Atom(Bool(true))))),
  );
  expect_stop(
    "an earlier difference",
    false,
    eq(pair(1, left), pair(2, right)),
  );
  expect_stop("the same prefix", true, eq(pair(1, left), pair(1, right)));
  expect_stop(
    "a strict sibling",
    false,
    Exp.temp(Tuple([Unlabeled(Exp.temp(EmptyHole)), Unlabeled(div(2))])),
  );
  Alcotest.(check(bool))(
    "an undefined cons tail cannot hide a failed cast in the head",
    true,
    Poly.equal(
      Final.observe(
        Statics.Map.empty,
        Exp.temp(
          Cons(
            Exp.temp(
              Asc(Exp.temp(Atom(Bool(true))), Typ.temp(Atom(Int))),
            ),
            error(div(0), DivideByZero),
            Types.unknown,
          ),
        ),
      ).
        status,
      Final.Indeterminate(Failed_cast),
    ),
  );
};

/* Ask about the proposed stop before requiring a visible mark. A missing
   mark would otherwise make even a failed cast look like a missed step. */
let check_cast = (~steps, e) => {
  let judge =
    switch (Final.observe(Statics.Map.empty, e).status) {
    | Unexplained(site) when phys_equal(site, e) => true
    | Indeterminate(Failed_cast | Hole) => false
    | _ => Alcotest.fail("unexpected reason for " ++ Types.text(e))
    };
  Alcotest.(check(bool))("judge on " ++ Types.text(e), steps, judge);
  Alcotest.(check(bool))(
    "stepper on " ++ Types.text(e),
    steps,
    Option.is_some(Test_Evaluator_Prelude.single_step(e)),
  );
};

let recursive_labels = () => {
  let typ = Test_Statics_Prelude.parse_typ;
  let family = typ("rec R -> abs a -> (x=a)");
  let rec nested = n =>
    n == 0 ? typ("Int") : Typ.temp(TypParamAp(family, nested(n - 1)));
  let cast = ty => Exp.fresh(Asc(Exp.fresh(Atom(Int(Bigint.one))), ty));
  check_cast(~steps=true, cast(nested(3)));
  /* The outer field can wrap a chain of 16 further unfoldings. */
  check_cast(~steps=true, cast(nested(17)));
  check_cast(~steps=false, cast(nested(18)));
  check_cast(~steps=false, cast(typ("rec R -> (x=R)")));
  let growing = typ("rec R -> abs a -> (x=R([a]))");
  check_cast(
    ~steps=false,
    cast(Typ.temp(TypParamAp(growing, typ("Int")))),
  );
};

let nested_casts = () => {
  let one = Exp.fresh(Atom(Int(Bigint.one)));
  let hole = Exp.fresh(EmptyHole);
  let cast = (v, t) =>
    Exp.fresh(Asc(v, Test_Statics_Prelude.parse_typ(t)));
  let twice = (v, a, b) => cast(cast(v, a), b);
  check_cast(~steps=false, cast(one, "Bool"));
  check_cast(~steps=true, twice(one, "Bool", "Bool"));
  check_cast(~steps=false, twice(one, "Bool", "Int"));
  check_cast(~steps=true, twice(one, "(Int, ?)", "(?, Bool)"));
  check_cast(~steps=true, twice(one, "[Int]", "[?]"));
  check_cast(~steps=false, twice(hole, "[Int]", "[?]"));
  check_cast(~steps=true, twice(hole, "[?]", "[Int]"));
  check_cast(~steps=true, twice(hole, "[Int] -> Int", "[?] -> Int"));
  check_cast(~steps=false, twice(hole, "[?] -> Int", "[Int] -> Int"));
  check_cast(~steps=false, twice(hole, "(a=Int)", "(?=Int)"));
  check_cast(~steps=true, cast(twice(one, "Bool", "Int"), "Bool"));
  check_cast(~steps=false, cast(twice(hole, "Bool", "Int"), "Bool"));
};

let observations = () => {
  let one = Exp.temp(Atom(Int(Bigint.one)));
  let hole = Exp.temp(EmptyHole);
  let wild = Pat.fresh(Wild);
  let lit = Pat.fresh(Atom(Int(Bigint.one)));
  let pair = (x, y) => Exp.temp(Tuple([Unlabeled(x), Unlabeled(y)]));
  let bind = (p, v) => Exp.temp(Let(p, v, one));
  let cast = (v, t) => Exp.temp(Asc(v, Typ.temp(t)));
  let labeled = (n, x) => TupleEntry.labeled(n, x);
  let ab = Exp.temp(Tuple([labeled("a", one), labeled("b", hole)]));
  let ba = Pat.fresh(Tuple([labeled("b", wild), labeled("a", lit)]));
  let row =
    Exp.temp(
      Tuple([
        labeled("a", one),
        Labeled(IdTagged.IdTag.temp(), Label.temp(EmptyHole), one),
      ]),
    );
  let omit = name =>
    Exp.temp(
      Ap(
        Forward,
        Exp.temp(BuiltinFun("omit_labels")),
        pair(row, Exp.temp(LabelLit(name))),
      ),
    );
  expect_stop("the hole could supply b", true, omit("b"));
  expect_stop("the hole cannot supply another a", false, omit("a"));
  let plain =
    Grammar.Labeled(
      IdTagged.IdTag.temp(),
      Label.temp(ExplicitNonlabel),
      hole,
    );
  expect_stop(
    "the _ keeps a singleton a tuple",
    true,
    Exp.temp(Tuple([plain])),
  );
  expect_stop(
    "a leftover explicit nonlabel",
    false,
    Exp.temp(Tuple([plain, Unlabeled(one)])),
  );
  expect_stop("a wildcard needs no observation", false, bind(wild, hole));
  expect_stop("a literal needs an atom", true, bind(lit, hole));
  expect_stop(
    "a literal mismatch needs a coverage error",
    false,
    bind(lit, Exp.temp(Atom(Int(Bigint.zero)))),
  );
  /* Being marked is evidence about just this mismatch. It cannot
     turn a possible step into a final result. */
  let zero = Exp.fresh(Atom(Int(Bigint.zero)));
  let missed = Exp.fresh(Let(lit, zero, one));
  let fits = Exp.fresh(Let(lit, one, zero));
  let mark = (site, value) => {
    let (m, _) = StandaloneProgram.statics_and_elab(site);
    Statics.set_marks_exp(
      m,
      site,
      [InexhaustiveMatch(Types.unknown, [], Exp(value))],
    );
  };
  let check = (msg, expected, shown, e) =>
    Alcotest.(check(bool))(
      msg,
      expected,
      switch (Final.classify(~shown, Final.observe(Statics.Map.empty, e))) {
      | Indeterminate(Marked) => true
      | _ => false
      },
    );
  check("the rejected value", true, mark(missed, zero), missed);
  check("a different value", false, mark(missed, one), missed);
  check("a different site", false, mark(fits, zero), missed);
  check("a match still steps", false, mark(fits, one), fits);
  expect_stop("a tuple can be matched by name", false, bind(ba, ab));
  /* Judge the match itself, before source checking removes repeated
     labels. Each occurrence needs a field of its own. */
  let raw_match = (src, expected) =>
    switch (Test_Evaluator_Prelude.parse_exp(src).term) {
    | Match(v, [(p, _)]) =>
      let actual = Final.pattern(p, Exp.strip_wrappers(v));
      Alcotest.(check(bool))(src, true, Poly.equal(expected, actual));
    | _ => Alcotest.fail(src)
    };
  raw_match("case (a=1,b=2) | (a=x,a=y) => x end", FinalPattern.Next);
  raw_match("case (a=1,a=2) | (a=x,a=y) => x end", Select);
  raw_match("case (a=1,?=2) | (a=x,a=y) => x end", Next);
  raw_match("case (a=1,?=2) | (a=x,b=y) => x end", Blocked);
  raw_match("case (a=1,b=2,a=3) | (a=x,a=y,b=z) => x end", Blocked);
  raw_match("case (a=1,b=2,a=3) | (a=x,a=y,z) => x end", Next);
  /* Ask the judge about the match after the scrutinee has stepped.
     Running the whole program alone would never test an early stop. */
  let through = (src, v, expected) => {
    let exp = Test_Evaluator_Prelude.parse_exp(src);
    let (info, elab) = StandaloneProgram.statics_and_elab(exp);
    ignore(check_example(info, exp, elab));
    switch (elab.term) {
    | Match(_, [(p, _), ..._]) =>
      Alcotest.(check(bool))(
        src,
        true,
        Poly.equal(expected, Final.pattern(p, v)),
      )
    | _ => Alcotest.fail(src)
    };
  };
  through(
    "case (1 : ?) | ((a=x) : (a=Int)) => x end",
    one,
    FinalPattern.Select,
  );
  through("case (? : ?) | ((a=x) : (a=Int)) => x end", hole, Blocked);
  through("case (1 : ?) | ((a=0) : (a=?)) => 4 | _ => 3 end", one, Next);
  through("case (1 : ?) | ((a=(b=1)) : (a=(b=Int))) => 2 end", one, Select);
  through("case (1 : ?) | (((a=x) : (a=Int)) : Int) => x end", one, Select);
  through("case (1 : ?) | (((a=x) : (a=Int)) : Bool) => x end", one, Blocked);
  expect_stop("a successful cast", false, cast(one, Atom(Int)));
  expect_stop("a failed cast needs a mark", false, cast(one, Atom(Bool)));
  expect_stop(
    "casts should reach both fields",
    false,
    cast(
      pair(hole, one),
      Prod([Unlabeled(Types.unknown), Unlabeled(Types.unknown)]),
    ),
  );
  expect_stop(
    "a missing label needs a cast or a mark",
    false,
    bind(
      Pat.fresh(Tuple([labeled("a", wild), Unlabeled(wild)])),
      pair(one, one),
    ),
  );
};

/* The outside cast would conceal an incorrect answer for the bare
   call. Check both the type we recover and what statics recorded. */
let omission = () => {
  let check = (args, expected) => {
    let src = "omit_labels(" ++ args ++ ")";
    let exp = Test_Evaluator_Prelude.parse_exp(src);
    let (info, elab) = StandaloneProgram.statics_and_elab(exp);
    let shown = Test_Evaluator_Prelude.elaborated_type(info, exp);
    Alcotest.(check(string))(src, expected, Typ.pretty_print(shown));
    switch (read(~source=info, elab).typ) {
    | Some(ty) =>
      Alcotest.(check(string))(src, expected, Typ.pretty_print(ty))
    | None => Alcotest.fail(src)
    };
  };
  check("(a=1,b=true), ?", "?");
  check("(a=1,b=true), `b`", "(a=Int)");
  check("(a=1,b=true), `b`, ?", "?");
  check("(a=1,b=true), 1", "(a=Int, b=Bool)");
  check("(a=1,?=true), `b`", "?");
  check("(a=1,?=true), `a`", "(?=Bool)");
};

/* Check the actual glyph the editor marks, including a value that
   appears only as a fold or under other hidden casts. */
let cast_mark = (~expected, ~actual, src) => {
  let exp = Test_Evaluator_Prelude.parse_exp(src);
  let (info, elab) = StandaloneProgram.statics_and_elab(exp);
  ignore(check_example(info, exp, elab));
  let result = Test_Evaluator_Prelude.evaluate(elab);
  let rec operand = (e: Exp.t) =>
    switch (e.term) {
    | Let(_, v, _)
    | Asc(v, _) => operand(v)
    | _ => e
    };
  let id = Exp.rep_id(operand(result));
  let visible =
    Exp.rep_id(operand(ImplicitQuantification.strip_exp(result)));
  let editor = result_editor(result);
  let drawn =
    Haz3lcore.ErrorSites.drawn(
      ~info_map=editor.statics.info_map,
      ~measured=editor.editor.syntax.measured,
      editor.statics.error_ids,
    );
  Alcotest.(check(bool))(
    "the value itself is marked",
    true,
    List.mem(drawn, visible, ~equal=Id.equal),
  );
  switch (Statics.Map.lookup_exp(id, displayed_errors(editor))) {
  | Some({ marks: [ExpectationMismatch({ ana, syn, _ })], _ }) =>
    Alcotest.(check(string))(
      "the demanded type",
      expected,
      Typ.pretty_print(ana),
    );
    Alcotest.(check(string))(
      "the type of the displayed value",
      actual,
      Typ.pretty_print(syn),
    );
  | _ => Alcotest.fail("expected the value's type mismatch")
  };
  switch (Final.classify(Final.observe(info, result))) {
  | Unexplained(v) when Id.equal(id, Exp.rep_id(v)) => ()
  | _ => Alcotest.fail("the hidden cast alone explained the stop")
  };
};

/* The marks that are drawn in a result: the text of the expression and what
   the inspector says there. */
let undefined_marks = {
  let check = (src, expected) =>
    Alcotest.test_case(
      "The marks in the result of " ++ src,
      `Quick,
      () => {
        let (_, elab) =
          StandaloneProgram.statics_and_elab(
            Test_Evaluator_Prelude.parse_exp(src),
          );
        let editor = result_editor(Test_Evaluator_Prelude.evaluate(elab));
        let info_map = editor.statics.info_map;
        let drawn =
          Haz3lcore.ErrorSites.drawn(
            ~info_map,
            ~measured=editor.editor.syntax.measured,
            editor.statics.error_ids,
          )
          |> List.map(~f=id =>
               switch (Statics.Map.lookup_exp(id, info_map)) {
               | Some({ user_term, _ } as info) => (
                   Types.text(user_term),
                   List.is_empty(info.marks)
                     ? ""
                     : Haz3lcore.ErrorPrint.string_of_marks(
                         InfoExp(info),
                         info.marks,
                       ),
                 )
               | None => Alcotest.fail("a mark on no expression")
               }
             );
        Alcotest.(check(list(pair(string, string))))(
          src,
          List.sort(expected, ~compare=Poly.compare),
          List.sort(drawn, ~compare=Poly.compare),
        );
      },
    );
  let zero = "Division by zero has no result";
  let says = (src, message) => check(src, [(src, message)]);
  [
    /* Only the operation, not what is around it. */
    check("[1 / 0, 2]", [("1 / 0", zero)]),
    check("(1 / 0, true)", [("1 / 0", zero)]),
    check("1 / 0 + 2", [("1 / 0", zero)]),
    /* The function is folded, and the fold is marked. */
    check(
      "let x = 1 / 0 in fun y -> x + y",
      [("fun y:? -> 1 / 0 + y", "")],
    ),
    check("int_mod(1, 0)", [("int_mod(1, 0)", zero)]),
    check("[1 / 2, 3]", []),
    check("? / 0", []),
    /* What each error says. */
    check(
      "2 ** (-1)",
      [("2 ** -1", "An integer cannot be raised to a negative power")],
    ),
    says(
      {|int_of_string("a")|},
      "This text cannot be read as a number of this type",
    ),
    says({|bool_of_string("a")|}, "This text is neither true nor false"),
    says({|string_sub("abc", 5, 9)|}, "This range goes outside the text"),
    says({|string_match("[", "a")|}, "This search pattern is malformed"),
    says(
      {|string_unescaped("\q")|},
      "This text has a backslash that starts no escape sequence",
    ),
    says("nat_of_int(-1)", "This number is negative, and a Nat is 0 or more"),
    says("int_of_float(nan)", "nan and the infinities are not whole numbers"),
    check(
      "1 ** (2 ** 31)",
      [
        (
          "1 ** 2147483648",
          "This operation cannot take an integer of this size",
        ),
      ],
    ),
    check(
      "type T = + B(?) in B(1) == B(true)",
      [
        ("B(1) == B(true)", "These values cannot be compared with each other"),
      ],
    ),
  ];
};

let tests = (
  "TypeSafety",
  [
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "let f : Int -> () = fun n -> test if n / 0 == 0 then n == 0 else n == 1 end in f(1)",
    ),
    Alcotest.test_case(
      "a failed label cast marks the displayed tuple",
      `Quick,
      () => {
        cast_mark(
          ~expected="(a=?, ?)",
          ~actual="(Int, Int)",
          "let t : (?, ?) = (1, 2) in let (a=_, _) = t in 1",
        );
        /* A recursive definition meets the same label demand as a plain one. */
        let check =
          cast_mark(
            ~expected="(z=Int -> Int, ?)",
            ~actual="(x=? -> Int, z=? -> Int)",
          );
        check(
          "let ((x=f,z=g):(z=(Int -> Int),?)):(?,?) = (x=(fun n -> 1),z=(fun n -> 2)) in 0",
        );
        check(
          "let ((x=f,z=g):(z=(Int -> Int),?)):(?,?) = (x=(fun n -> if n < 1 then 1 else f(n - 1)),z=(fun n -> 2)) in 0",
        );
      },
    ),
    Alcotest.test_case(
      "a failed cast marks the folded function",
      `Quick,
      () => {
        cast_mark(
          ~expected="[Int]",
          ~actual="? -> ?",
          "let x : ? = fun y -> y in (x : [Int])",
        );
        cast_mark(
          ~expected="poly a -> a -> a",
          ~actual="? -> ?",
          "let x : ? = fun y -> y in (x : poly a -> a -> a)",
        );
        cast_mark(
          ~expected="[Int]",
          ~actual="poly t -> t -> t",
          "let f = fun (x:t) -> x in (f : [Int])",
        );
        cast_mark(
          ~expected="poly a, b -> a -> Bool",
          ~actual="poly t -> t -> Bool",
          "let f = fun (x:t) -> true in (f : poly a,b -> a -> Bool)",
        );
        cast_mark(
          ~expected="[Int]",
          ~actual="Int -> +A(Int)",
          "type S = + A(Int) in let x : ? = A in (x : [Int])",
        );
      },
    ),
    holds_of(
      ~speed=`Quick,
      "let f1 : a -> a -> a = (fun x -> fun x4 -> x4)(5) in 7",
    ),
    holds_of(~speed=`Quick, "let t : ? = (1,a=2) in (t : (a=Int,Int))"),
    holds_of(~speed=`Quick, "let t : ? = (b=1,2) in (t : (Int,Int))"),
    holds_of(~speed=`Quick, "let (a=x,b=y):(a=Int)=(1,2) in x"),
    /* In an ordinary let the matching label binds the field. Unlike a
       module member, the dot itself is marked. */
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
          Poly.equal(classify(info, result), Final.Indeterminate(Marked)),
        );
      },
    ),
    holds_of("{ let a = (a=false) }"),
    holds_of("{ let a = case ? | x => (a=x) end }"),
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
    /* These went wrong without an error when they counted as complete. */
    names_unknown_builtin(
      "case option_bind((Some(3) : Option(Int)), fun (x : Int) -> (Some(1) : Option(Int))) | None => true | Some(y) => y end",
    ),
    names_unknown_builtin(
      "let a = (a=1) in " ++ bound_string ++ "0 | Some(y) => y + 1 end",
    ),
    names_unknown_builtin(bound_string ++ "() | Some(y) => test y end end"),
    names_unknown_builtin(
      "let _ = "
      ++ bound_string
      ++ "(fun x : Int -> x) | Some(f) => (f : Int -> Int) end in 0",
    ),
    names_unknown_builtin(
      bound_string
      ++ "(fun (x : Int, y : Int) -> x + y)(_, 1) | Some(f) => f(_, 1) end",
    ),
    names_unknown_builtin(
      "type T = + A + B(Int) in case option_bind((Some(1) : Option(Int)), fun (x : Int) -> (Some(A) : Option(T))) | None => (fun (x : Int, y : Int) -> x)(_, 1) | Some(f) => f(_, 1) end",
    ),
    names_unknown_builtin(
      "option_bind((Some(0) : Option(Int)), Some@<Bool>)",
    ),
    names_unknown_builtin(
      "let x : Option(Float) = option_bind((Some(2) : Option(Int)), fun f : Int -> (None : Option(Int))) in x",
    ),
    /* These do not go wrong, but name such a builtin too. */
    names_unknown_builtin(
      "fun (x : Int) -> option_bind((Some(x) : Option(Int)), Some@<Int>)",
    ),
    names_unknown_builtin("(map : ([Int], (Int -> Int)) -> [Int])"),
    /* A program's own function of the same name, also as a module's member */
    holds_of(
      ~require_complete=true,
      own_option_bind ++ " in " ++ bound_number,
    ),
    holds_of(
      ~require_complete=true,
      "module M = { "
      ++ own_option_bind
      ++ "; let x = "
      ++ bound_number
      ++ " } in M.x",
    ),
    /* A displayed step must not infer a second pattern for the
       member when its pairing with the source id has gone. */
    holds_of(~speed=`Quick, ~require_complete=true, "({ let a=(a=1) }).a.a"),
    holds_of(~require_complete=true, "(fun () -> { let a=(a=1) })().a.a"),
    holds_of(
      ~require_complete=true,
      "let (a=x,b=y) : (a=(a=Int),b=Bool) = (fun () -> { let a=(a=1); let b=false })() in x.a",
    ),
    holds_of(~require_complete=true, "let a=(a=1) in a+1"),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      "{ let (a=a) = (a=(a=1)) }",
    ),
    holds_of(
      ~require_complete=true,
      "module M = { let (a=x) = (a=(x=1)) } in M.x+1",
    ),
    holds_of(
      ~require_complete=true,
      "module M = { type T = Int; let (x=x,z) = (x=(x=(2:T)),true) } in M.x+1",
    ),
    holds_of(~speed=`Quick, "test true end : (a=())"),
    holds_of(
      "let f = fun n : Int -> (test n==1 end : (a=(b=()))) in (f(1),f(2))",
    ),
    holds_of("if false then test true end else ()"),
    holds_of("module M : { let x : Int } = { let x : ? = true } in M.x"),
    holds_of(
      "module M : { let f : ? } = { let f = fun x:Int -> x } in M.f(true)",
    ),
    holds_of(~speed=`Quick, "let t : (?,?) = (1,2) in let (a=_,_) = t in 1"),
    holds_of("let t : (?,?) = (a=1,2) in let (a=x,_) = t in x"),
    holds_of("(module M = { type T = Int } in fun x : M.T -> x + 1)(true)"),
    holds_of({|module M = { let x : Int = ("s" : ?) } in M.x|}),
    holds_of("let f = string_length in (f, 1)"),
    holds_of("let f = range in (f, 1)"),
    holds_of(
      ~speed=`Quick,
      ~require_complete=true,
      {|module M={let n= ^slider(2); let s= ^js("1","1")} in (M.n,M.s)|},
    ),
    holds_of("(^emotion)(50)"),
    holds_of(~speed=`Quick, {|(a= ^js(42, "1"))|}),
    holds_of({|let n = 1 in {let t = (^slider(n), 1)}|}),
    holds_of(
      {|let (f,g):(Int -> Float, Int -> (Int, Int)) = (fun n -> 0.5, fun n -> (^slider(n), 1)) in g(2)|},
    ),
    holds_of({|^js("1", ^emotion)|}),
    holds_of({|let x:String = ^js in x|}),
    holds_of({|case [fun x:String -> 2] | [f] => f(^js) | _ => 0 end|}),
    holds_of("range(1, _)"),
    Alcotest.test_case(
      "holes in binders, signatures and quotations", `Slow, () =>
      List.iter(
        [
          "let f : poly ? -> Int = typfun (a, b) -> 1 in f@<Int>",
          "module M : { ?; let x : Int } = { let x = 1 } in M",
          "of_alfa_exp ? + 1 end",
          "^slider + 1",
          "(fun s:String -> s)(^js)",
          "module M={let x= ^emotion} in M.x",
        ],
        ~f=src => {
          let exp = Test_Evaluator_Prelude.parse_exp(src);
          let (info, elab) = StandaloneProgram.statics_and_elab(exp);
          Alcotest.(check(bool))(src, true, has_hole(exp));
          Alcotest.(check(bool))(
            "incomplete",
            false,
            check_example(info, exp, elab),
          );
        },
      )
    ),
    holds_of("let a = (a=3) in a.a"),
    holds_of(~speed=`Quick, "(?, 1 / 0, 2 ** (-1), true + 1, nope)"),
    holds_of("[1 / 0, 2]"),
    holds_of("^^fold(1 / 0)"),
    holds_of("let x = 1 / 0 in fun y -> x + y"),
    holds_of("let x = 1 / 0 in let f = fun y -> x + y in (f, 1)"),
    holds_of("test 1 / 0 == 1 end"),
    holds_of("use Nat in 3 - 1"),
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
    holds_of("let f = fun n : Int -> test n == 1 end in (f(1), f(2))"),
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
    holds_of("let (a=x,y):? = (1,2) in 0"),
    holds_of("let ((a=x,y):?) = (a=1,2) in x"),
    holds_of("let (a=x,y):(?,?) = (_=1,2) in 0"),
    holds_of(
      ~require_complete=true,
      "(int_of_float(nan), int_of_float(infinity), int_of_float(neg_infinity), int_of_float(1.5))",
    ),
    holds_of(
      ~require_complete=true,
      "(nat_of_float(nan), nat_of_float(infinity), nat_of_float(neg_infinity), nat_of_float(1.5))",
    ),
    holds_of("((let z=1 in fun x:Bool -> x):?)(3)"),
    holds_of("(typfun a -> let z=1 in fun x:Bool -> x)@<Int,Int>(3)"),
    holds_of(
      "let f=typfun a,b -> fun x:Int -> fun y:Int -> x in f@<Int>(true)(true)",
    ),
    holds_of("let f=typfun a,b -> int_of_string in f@<Int>(true)"),
    holds_of("type T(a,b) = +A(Int) in A@<Int>(true)"),
    holds_of("let x : ? = int_of_string in x(true)"),
    holds_of("((case true | _ => fun x:Bool -> x end):?)(3)"),
    holds_of(
      "let f=typfun a,b -> fun x:(Int,Int) -> x in f@<Int>(_,true)(true)",
    ),
    Alcotest.test_case(
      "when a call must check its argument",
      `Quick,
      arguments,
    ),
    holds_of(
      ~require_complete=true,
      {|(string_match("[","a"), string_replace("[","a","b"), string_search("[","a",0))|},
    ),
    holds_of(
      ~require_complete=true,
      {|(string_unescaped("\q"), string_unescaped("\x"), string_unescaped("\256"), string_unescaped("\123"))|},
    ),
    holds_of(
      ~require_complete=true,
      "(1 ** (2 ** 31), int_power(1, 2 ** 31), 1 ** (-(2 ** 31)))",
    ),
    holds_of(
      ~require_complete=true,
      "use Nat in (1 ** (2 ** 31), nat_power(1, 2 ** 31))",
    ),
    Test_Evaluator_Prelude.known_fault(
      "int_mod by a negative number raises (#2861)", () =>
      switch (Test_Evaluator_Prelude.parse_and_evaluate("int_mod(7, -2)")) {
      | _ => true
      | exception (Failure(_)) => false
      }
    ),
    holds_of("type T = + B(?) in B(1) == B(true)"),
    holds_of("type T = + A + B((?=Int)) in (fun x -> A) == (fun x -> A)"),
    /* The label can still turn out to be a. */
    holds_of(
      "let x : + A + B((?=Int)) = A in let y : + A + B((a=Int)) = A in (x : ?) == (y : ?)",
    ),
    holds_of("type T = + B(?) in B(fun x -> x) == B(fun x -> x)"),
    holds_of("type T = + B(?) in [B(true)] != [B(3)]"),
    holds_of("type T = + B(?) in B((1,true)) == B((1,3))"),
    Alcotest.test_case(
      "evidence for a partial operation",
      `Quick,
      operations,
    ),
    Alcotest.test_case(
      "lifting through recursive labels",
      `Quick,
      recursive_labels,
    ),
    Alcotest.test_case("adjacent casts", `Quick, nested_casts),
    Alcotest.test_case(
      "observations through patterns and casts",
      `Quick,
      observations,
    ),
    Alcotest.test_case(
      "an abbreviation in a quotation must be resolved",
      `Quick,
      quotations,
    ),
    Alcotest.test_case("what omit_labels leaves", `Quick, omission),
    holds_of(~speed=`Quick, "omit_labels((a=1,b=true), ?) : (a=Int)"),
    holds_of(~speed=`Quick, "omit_labels((a=1,b=true), `b`) : (a=Int)"),
    holds_of("omit_labels(((a=1,?=true):?),`b`)"),
    holds_of("omit_labels((a=1,?=true),`a`)"),
    holds_of("group_by_label(?,`a`)"),
    holds_of("group_by_label(5,`a`)"),
    holds_of("group_by_label()"),
    holds_of("group_by_label((1:?),_)(`a`)"),
    holds_of({|let t : ? = [(a="x",b=2)] in group_by_label(t,`a`)|}),
    holds_of("let t : (a=Int,b=Bool) = (1, ?=true) in t"),
    holds_of("((1,?=true) : (a=poly t -> Int,b=Bool))"),
    holds_of("type U=+C(Int) in ((C,?=true) : (a=Int -> U,b=Bool))"),
    holds_of("(fun x : (b=Int,a=Bool) -> x)((?=1, true))"),
    holds_of("type T=+C((_=Int,a=Bool)) in C((?=1,true))"),
    holds_of("case ((2 : ?), 1) | (3, _) => 0 end"),
    holds_of("(fun 3 : ? -> 3)(2)"),
    holds_of("let f = fun 3 : ? -> 3 in (f(2), f(4))"),
    holds_of(
      "let f = fun 3 : ? -> 3 in let g = fun (x,y) -> x in (fun 0 : ? -> 1)(g(_,f(2)))",
    ),
    holds_of("(fun (x,a=y) : ? -> x)(1,2)"),
    holds_of("type T = + C(?) in case C(2) | C(1) => 0 end"),
    holds_of("type T = + C(?) in let C(1) = C(2) in 3"),
    holds_of("type T = + C(?) in (fun C(1) -> 0)(C(2))"),
    holds_of("type T = + C(?) in (case C(2) | C(1) => 0 end, ?)"),
    holds_of("type T = + C(?) in let _ = (case C(2) | C(1) => 0 end) in 3"),
    holds_of("type T = + C(?) in test case C(2) | C(1) => true end end"),
    holds_of("case ((a=1):?) | (b=x) => x | (a=y) => y end"),
    Alcotest.test_case(
      "a recursive let can keep stepping without returning",
      `Slow,
      recursive_let,
    ),
    ...List.concat([
         undefined_marks,
         law(~original=true),
         law(~original=false),
         near_a_literal,
         operations_on_any_operands,
         branch_examples,
       ]),
  ],
);
