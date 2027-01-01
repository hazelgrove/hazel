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
  /* The argument of a partial application, which is the one written at the
     call, if this comes to a call (RecordStackFrame) */
  | RecordPartialArg(DHExp.t)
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
    obs_trace: [ev, ...state.obs_trace],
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
      probe: option(Sample.capture_spec),
      state: t,
      call_stack: CallStack.t,
      pinned_tail: list(Id.t),
      env: Environment.t(Exp.t),
      site: Id.t,
      side_effects: list(effect),
    )
    : (CallStack.t, list(Id.t), t, Environment.t(Exp.t)) => {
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

  /* For the sample of this application, if it has a probe. Only store data for
   * probe-target sites, else app_data balloons for programs with many calls
   * but no probes on them. */
  let record_enter = (state, stack, ~frame, arg) =>
    Option.is_some(probe)
      ? record_event(
          state,
          ObsTrace.CallEnter({
            syntax_id: site,
            frame,
            arg: elide_arg(env, arg),
            stack,
          }),
        )
      : state;

  /* Increment step count for this evaluation step */
  let state = {
    ...state,
    step_count: state.step_count + 1,
  };

  /* Observe in the redex environment even after SetEnv. Only the continuation uses next_env. */
  /* Most transitions only advance the counter. Keep the stack and the
     unmatched part of the pin intact in that case. */
  switch (side_effects) {
  | [] => (call_stack, pinned_tail, state, env)
  | [_, ..._] =>
    List.fold_left(
      ~f=
        (
          (
            call_stack: CallStack.t,
            pinned_tail: list(Id.t),
            state: t,
            next_env,
          ),
          effect: effect,
        ) =>
          switch (effect) {
          | RecordStackFrame(fn_name, arg, fn_def_id) =>
            let frame: CallStack.frame = {
              id: site,
              name: fn_name,
              fn_def_id,
            };
            let state =
              Option.fold(arg, ~init=state, ~f=(state, arg) =>
                record_enter(state, call_stack, ~frame=Some(frame), arg)
              );
            /* Match the pinned call outermost-first in O(1) per call so cost
               does not grow with recursion depth. */
            let (pinned_tail, state) =
              switch (pinned_tail) {
              | [id] when Id.equal(id, site) => (
                  [],
                  record_event(
                    state,
                    ObsTrace.Minted(
                      Sample.mk_pinned(
                        ~step=state.step_count,
                        ~frame,
                        call_stack,
                      ),
                    ),
                  ),
                )
              | [id, ...rest] when Id.equal(id, site) => (rest, state)
              | []
              | [_, ..._] => ([], state)
              };
            (
              CallStack.add_entry(call_stack, frame),
              pinned_tail,
              state,
              next_env,
            );
          | RecordPartialArg(arg) => (
              call_stack,
              pinned_tail,
              record_enter(state, call_stack, ~frame=None, arg),
              next_env,
            )
          | RecordTest(instance_report) => (
              call_stack,
              pinned_tail,
              add_test(state, instance_report),
              next_env,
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
                  ) =>
                    record_event(
                      state,
                      ObsTrace.Minted(
                        sample_closure(call_stack, step, step),
                      ),
                    ),
                ~init=state,
                sample_closures,
              );
            /* Advance step count past pattern evaluation */
            let state = {
              ...state,
              step_count: state.step_count + 1,
            };
            (call_stack, pinned_tail, state, next_env);
          | RecordPrint(value) =>
            /* Print happens in a single step */
            let step = state.step_count;
            let sample =
              Sample.mk(
                ~origin=Sample.Print,
                ~step_start=step,
                ~step_end=step,
                site,
                value,
                env,
                call_stack,
                Sample.empty_capture_spec,
              );
            (
              call_stack,
              pinned_tail,
              record_event(state, ObsTrace.Minted(sample)),
              next_env,
            );
          | RecordTheorem(id, name, env, goal) => (
              call_stack,
              pinned_tail,
              add_theorem(state, id, name, env, goal),
              next_env,
            )
          | SetEnv(scope) => (call_stack, pinned_tail, state, scope)
          },
      ~init=(call_stack, pinned_tail, state, env),
      side_effects,
    )
  };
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
        | RecordPartialArg(_)
        | RecordTheorem(_)
        | RecordPrint(_) => reuse_map
        },
    ~init=reuse_map,
    effects,
  );
