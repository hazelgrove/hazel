open Util;

/*
   _____            _             _               ____  _        _
  | ____|_   ____ _| |_   _  __ _| |_ ___  _ __  / ___|| |_ __ _| |_ ___
  |  _| \ \ / / _` | | | | |/ _` | __/ _ \| '__| \___ \| __/ _` | __/ _ \
  | |___ \ V / (_| | | |_| | (_| | || (_) | |     ___) | || (_| | ||  __/
  |_____| \_/ \__,_|_|\__,_|\__,_|\__\___/|_|    |____/ \__\__,_|\__\___|

 Hazel is a PURE LANGUAGE, there is NO STATE, NOTHING TO SEE HERE, PLEASE MOVE ALONG.

 Ok so we have some state but it is all WRITE-ONLY** during evaluation, so it's
 essentially just a log we can use to query what happened during evaluation.

 ** Technically actually is't not write-only, we do read from it, but ONLY to get
 the current step count in order to record information in this state, not to affect
 evaluation in any way. You'll notice that this step count thing is what requires
 most of the work in appending states.
 */

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  initial_step_count: int,
  theorems: list((Id.t, string, Environment.t(Exp.t), Exp.t)),
  tests: TestMap.t,
  probes: Sample.Map.t,
  /* In-flight observation spans (the trace fold's bracket stack).
   * Pushed at SpanOpen, enriched by CallEnter, popped+minted into
   * `probes` at SpanClose — see ObsTrace.fold_step, the only minting
   * path for expression samples. Balanced within each top-level
   * segment, so `append` keeps the base's opens. */
  obs_opens: list(ObsTrace.open_span),
  /* The observation trace: the event
   * sequence whose fold (ObsTrace.fold_step, driven by record_event)
   * IS how `probes` gets populated. The retained list exists for
   * batch replay (ObsTrace.assemble ≡ probes, pinned by
   * Test_ObsTraceShadow) and future retention-mode queries. Transient:
   * handed on by enter and leave, cleared by clear_transient. Prepend order
   * (newest first), like every other accumulator here. */
  obs_trace: list(ObsTrace.event),
  [@default true]
  retain_trace: bool,
  step_count: int,
  /* What a finished evaluation leaves for the next one. While it runs, the
   * evaluator keeps that apart (Evaluator's `cache`), and this is empty. */
  incr_eval,
}

// Note[Matt]: There are probably memory improvements to be made here by untying this knot.
and incr_eval = IncrEval.t(t);

type effect =
  | RecordTest({
      exp: DHExp.t,
      predicate: DHExp.t,
      result: DHExp.t,
      status: TestStatus.t,
      hint: option(string),
    })
  | RecordStackFrame(option(string), option(DHExp.t), option(Id.t)) /* (fn_name, arg_value, fn_def_id) */
  /* A pattern was matched against a value during evaluation. Carries the
   * pat and rhs so the incremental evaluator can decide which body-scoped
   * names became dirty, and any probe samples produced by the match. */
  | RecordPatMatch({
      pat: Pat.t,
      rhs: DHExp.t,
      samples: PatternMatch.sample_closures,
    })
  | RecordTheorem(Id.t, string, Environment.t(Exp.t), Exp.t)
  | RecordPrint(DHExp.t) /* Println for probes study */
  /* Scope of the next expression. RecordPatMatch supplies the bindings
     for the incremental reuse map. */
  | SetEnv(Environment.t(Exp.t));

let empty: t = {
  initial_step_count: 0,
  tests: TestMap.empty,
  probes: Sample.Map.empty,
  obs_opens: [],
  obs_trace: [],
  retain_trace: true,
  step_count: 0,
  theorems: [],
  incr_eval: IncrEval.empty,
};

let get_step_count = ({ step_count, _ }: t): int => step_count;

let shift_sample = (delta: int, s: Sample.t): Sample.t => {
  ...s,
  step_start: s.step_start + delta,
  step_end: s.step_end + delta,
};

/* Merge `ext` into `base`, shifting probe step bounds when the timelines
 * don't line up (base.step_count vs ext.initial_step_count). */
let append = (base: t, ext: t): t => {
  let delta = base.step_count - ext.initial_step_count;
  let ext_probes =
    delta == 0
      ? ext.probes
      : Id.Map.map(ext.probes, ~f=List.map(~f=shift_sample(delta)));
  /* From the smaller side: the evaluator appends at every level of a program,
     and `ext` holds nearly everything. */
  let probes =
    Id.Map.merge_skewed(
      base.probes, ext_probes, ~combine=(~key as _, existing, samples) =>
      Sample.Map.cap_failed_runs(samples @ existing)
    );
  {
    ...base,
    step_count: base.step_count + (ext.step_count - ext.initial_step_count),
    probes,
    tests: TestMap.append(base.tests, ext.tests),
    theorems: ext.theorems @ base.theorems,
    /* ext's spans are balanced by the time it is appended (spans never
     * cross top-level segment boundaries); the base's in-flight opens
     * carry through. So does its trace: `ext` is a state to replay, whose
     * own is cleared, or `leave` sees to it. */
    obs_opens: base.obs_opens,
    obs_trace: base.obs_trace,
  };
};

/* A state of its own for an expression inside the one that `outer` is of. It
 * goes on with the trace of `outer`: a trace apart would have to be copied into
 * that of the expression around it, at every level of a program. */
let enter = (outer: t): t => {
  ...empty,
  initial_step_count: outer.step_count,
  step_count: outer.step_count,
  obs_trace: outer.obs_trace,
  retain_trace: outer.retain_trace,
};

/* `outer` after that expression, whose state is now `inner`. */
let leave = (outer: t, inner: t): t => {
  ...append(outer, inner),
  obs_trace: inner.obs_trace,
};

/* Restart a state's timeline at step 0, shifting its probe step bounds
 * accordingly (used when replaying cached/streamed states). */
let rebase = (ext: t): t => append(empty, ext);

/* Drop data only needed while evaluation is in flight. Call before the
 * state leaves the evaluator (postMessage, cache/outbox entries) to avoid
 * serializing arg values, which can be large. */
let clear_transient = (state: t): t => {
  ...state,
  obs_opens: [],
  obs_trace: [],
};

/* Record an observation event AND advance the trace fold: this is the
 * minting path — SpanClose/Minted events land samples in `probes` via
 * ObsTrace.fold_step (shared with the batch `assemble`, pinned equal by
 * Test_ObsTraceShadow). */
let record_event = (state: t, ev: ObsTrace.event): t => {
  let folded =
    ObsTrace.fold_step(
      {
        probes: state.probes,
        opens: state.obs_opens,
      },
      ev,
    );
  {
    ...state,
    obs_trace: state.retain_trace ? [ev, ...state.obs_trace] : [],
    probes: folded.probes,
    obs_opens: folded.opens,
  };
};

let get_tests = ({ tests, _ }) => tests;

let get_probes = ({ probes, _ }) => probes;

let get_theorems = ({ theorems, _ }) => theorems;

let get_incr_eval = ({ incr_eval, _ }: t) => incr_eval;

let update =
    (
      eval_info: EvalInfo.t,
      state: t,
      call_stack: CallStack.t,
      env: Environment.t(Exp.t),
      init: DHExp.t,
      side_effects: list(effect),
    )
    : (CallStack.t, t, Environment.t(Exp.t)) => {
  /* Elide arg value for storage (handles closures, etc.) */
  let elide_arg =
      (env: Environment.t(Exp.t), d: DHExp.t): Sample.Env.elided_value =>
    Sample.Env.elide(env, d);

  let add_theorem = ({ theorems, _ } as es, id, name, env, goal) => {
    {
      ...es,
      theorems: theorems |> List.append([(id, name, env, goal)]),
    };
  };

  /* Increment step count for this evaluation step */
  let state = {
    ...state,
    step_count: state.step_count + 1,
  };

  /* Record observations in the scope of the redex. Only its continuation
     runs in next_env, including when SetEnv precedes RecordStackFrame. */
  List.fold_left(
    ~f=
      ((call_stack: CallStack.t, state: t, next_env), effect: effect) =>
        switch (effect) {
        | RecordStackFrame(fn_name, arg_opt, fn_def_id) =>
          let app_id = DHExp.rep_id(init);
          let frame: CallStack.frame = {
            id: app_id,
            name: fn_name,
            fn_def_id,
          };
          /* Only store data for probe-target app_ids, else app_data balloons
           * for programs with many calls but no probes on them. */
          let state =
            switch (arg_opt) {
            | Some(arg) when Id.Map.mem(eval_info.targets, app_id) =>
              record_event(
                state,
                ObsTrace.CallEnter({
                  frame,
                  arg: elide_arg(env, arg),
                  stack: call_stack,
                }),
              )
            | Some(_)
            | None => state
            };
          (CallStack.add_entry(call_stack, frame), state, next_env);
        | RecordTest({ exp, predicate, result, status, hint }) =>
          let id = DHExp.rep_id(exp);
          let predicate_id = DHExp.rep_id(predicate);
          let state =
            switch (
              status,
              Id.Map.find(eval_info.failed_test_targets, predicate_id),
            ) {
            | (Fail, Some(spec)) =>
              let step = state.step_count;
              let sample =
                Sample.mk(
                  ~origin=FailedTest,
                  ~step_start=step,
                  ~step_end=step,
                  predicate_id,
                  result,
                  env,
                  call_stack,
                  spec,
                );
              record_event(state, ObsTrace.Minted(sample));
            | (Fail, None)
            | (Pass | Indet, _) => state
            };
          let report: TestMap.instance_report = {
            exp,
            status,
            hint,
          };
          (
            call_stack,
            {
              ...state,
              tests: TestMap.extend((id, report), state.tests),
            },
            next_env,
          );
        | RecordPatMatch({ samples: sample_closures, _ }) =>
          /* Pattern probes are recorded at the current step, then we
           * increment to ensure patterns don't share step boundaries
           * with subsequent expressions (which would cause incorrect
           * containment classification in StepRange mode) */
          let step = state.step_count;
          let state =
            List.fold_left(
              ~f=
                (
                  state: t,
                  sample_closure: (CallStack.t, int, int) => Sample.t,
                ) =>
                  record_event(
                    state,
                    ObsTrace.Minted(sample_closure(call_stack, step, step)),
                  ),
              ~init=state,
              sample_closures,
            );
          /* Advance step count past pattern evaluation */
          let state = {
            ...state,
            step_count: state.step_count + 1,
          };
          (call_stack, state, next_env);
        | RecordPrint(value) =>
          /* Print happens in a single step */
          let step = state.step_count;
          let sample =
            Sample.mk(
              ~origin=Sample.Print,
              ~step_start=step,
              ~step_end=step,
              DHExp.rep_id(init),
              value,
              env,
              call_stack,
              Sample.empty_capture_spec,
            );
          (
            call_stack,
            record_event(state, ObsTrace.Minted(sample)),
            next_env,
          );
        | RecordTheorem(id, name, env, goal) => (
            call_stack,
            add_theorem(state, id, name, env, goal),
            next_env,
          )
        | SetEnv(scope) => (call_stack, state, scope)
        },
    ~init=(call_stack, state, env),
    side_effects,
  );
};

/* What the names stand for after a step with these effects. The definition or
   scrutinee that a pattern is matched with has been evaluated by then, so
   rhs_reused can say whether its entry was reused. */
let update_reuse_map_after_effects =
    (
      ~rhs_reused: Id.t => bool,
      ~reuse_map: IncrEval.reuse_map,
      effects: list(effect),
    )
    : IncrEval.reuse_map =>
  List.fold_left(
    ~f=
      (reuse_map, effect) =>
        switch (effect) {
        | RecordPatMatch({ pat, rhs, _ }) =>
          let source_id = DHExp.rep_id(rhs);
          IncrEval.update_maps_after_binding(
            ~rhs_reused=rhs_reused(source_id),
            ~source_id,
            pat,
            ~reuse_map,
          );
        /* The bindings a step makes come as its pattern matches; the
           environment it sets holds the same ones. */
        | SetEnv(_)
        | RecordTest(_)
        | RecordStackFrame(_)
        | RecordTheorem(_)
        | RecordPrint(_) => reuse_map
        },
    ~init=reuse_map,
    effects,
  );
