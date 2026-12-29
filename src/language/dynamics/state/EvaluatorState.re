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
  step_count: int,
  /* What a finished evaluation leaves for the next one. While it runs, the
   * evaluator keeps that apart (Evaluator's `cache`), and this is empty. */
  incr_eval,
}

// Note[Matt]: There are probably memory improvements to be made here by untying this knot.
and incr_eval = IncrEval.t(t);

type effect =
  | RecordTest(TestMap.instance_report)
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
  | RecordPrint(DHExp.t); /* Println for probes study */

let empty: t = {
  initial_step_count: 0,
  tests: TestMap.empty,
  probes: Sample.Map.empty,
  obs_opens: [],
  obs_trace: [],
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
      samples @ existing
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
 * Test_ObsTraceShadow). Retaining `obs_trace` is opt-in (~record_trace=true):
 * SpanClose events pin un-elided environments, which otherwise grow without
 * bound during long or diverging evaluations and are discarded on completion. */
let record_event = (~record_trace=false, state: t, ev: ObsTrace.event): t => {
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
    obs_trace: record_trace ? [ev, ...state.obs_trace] : state.obs_trace,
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
      ~record_trace=false,
      ~allow_call_enter=_ => true,
      ~take_sample_slot=_ => true,
      eval_info: EvalInfo.t,
      state: t,
      call_stack: CallStack.t,
      env: Environment.t(Exp.t),
      init: DHExp.t,
      side_effects: list(effect),
    )
    : (CallStack.t, t) => {
  /* Elide arg value for storage (handles closures, etc.) */
  let elide_arg =
      (env: Environment.t(Exp.t), d: DHExp.t): Sample.Env.elided_value =>
    Sample.Env.elide(env, d);

  let add_test = (state: t, instance_report: TestMap.instance_report) => {
    ...state,
    tests:
      TestMap.extend(
        (DHExp.rep_id(instance_report.exp), instance_report),
        state.tests,
      ),
  };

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

  List.fold_left(
    ~f=
      ((call_stack: CallStack.t, state: t), effect: effect) =>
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
            | Some(arg)
                when
                  Id.Map.mem(eval_info.targets, app_id)
                  && !List.is_empty(state.obs_opens)
                  && allow_call_enter(app_id) =>
              record_event(
                ~record_trace,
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
          (CallStack.add_entry(call_stack, frame), state);
        | RecordTest(instance_report) => (
            call_stack,
            add_test(state, instance_report),
          )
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
                ) => {
                  let sample = sample_closure(call_stack, step, step);
                  take_sample_slot(sample.syntax_id)
                    ? record_event(
                        ~record_trace,
                        state,
                        ObsTrace.Minted(sample),
                      )
                    : state;
                },
              ~init=state,
              sample_closures,
            );
          /* Advance step count past pattern evaluation */
          let state = {
            ...state,
            step_count: state.step_count + 1,
          };
          (call_stack, state);
        | RecordPrint(value) =>
          /* Print happens in a single step */
          let step = state.step_count;
          let syntax_id = DHExp.rep_id(init);
          if (take_sample_slot(syntax_id)) {
            let sample =
              Sample.mk(
                ~origin=Sample.Print,
                ~step_start=step,
                ~step_end=step,
                syntax_id,
                value,
                env,
                call_stack,
                Sample.empty_capture_spec,
              );
            (
              call_stack,
              record_event(~record_trace, state, ObsTrace.Minted(sample)),
            );
          } else {
            (call_stack, state);
          };
        | RecordTheorem(id, name, env, goal) => (
            call_stack,
            add_theorem(state, id, name, env, goal),
          )
        },
    ~init=(call_stack, state),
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
        | RecordTest(_)
        | RecordStackFrame(_)
        | RecordTheorem(_)
        | RecordPrint(_) => reuse_map
        },
    ~init=reuse_map,
    effects,
  );
