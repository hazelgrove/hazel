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

/* Keep the original predicate and its bindings for the drawer stepper. */
[@deriving (show({with_path: false}), sexp, yojson)]
type failed_run = {
  predicate: Exp.t,
  env: Environment.t(Exp.t),
};

[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  initial_step_count: int,
  theorems: list((Id.t, string, Environment.t(Exp.t), Exp.t)),
  tests: TestMap.t,
  [@default Id.Map.empty]
  failed_runs: Id.Map.t(list(failed_run)),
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
   * merged by append, cleared by clear_transient. Prepend order
   * (newest first), like every other accumulator here. */
  obs_trace: list(ObsTrace.event),
  step_count: int,
  incr_eval,
}

// Note[Matt]: There are probably memory improvements to be made here by untying this knot.
and incr_eval = IncrEval.t(t);

type effect =
  | RecordTest({
      exp: DHExp.t,
      predicate: DHExp.t,
      status: TestStatus.t,
      hint: string,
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
  | RecordPrint(DHExp.t); /* Println for probes study */

let empty: t = {
  initial_step_count: 0,
  tests: TestMap.empty,
  failed_runs: Id.Map.empty,
  probes: Sample.Map.empty,
  obs_opens: [],
  obs_trace: [],
  step_count: 0,
  theorems: [],
  incr_eval: IncrEval.empty,
};

let empty_at = (step_count: int): t => {
  ...empty,
  initial_step_count: step_count,
  step_count,
};

let get_step_count = ({step_count, _}: t): int => step_count;

let shift_sample = (delta: int, s: Sample.t): Sample.t => {
  ...s,
  step_start: s.step_start + delta,
  step_end: s.step_end + delta,
};

/* Lists are in evaluation order. A summarized segment still contains
 * enough runs to preserve the first ten and the latest across appends. */
let append_failed_runs = (id, runs, recorded) => {
  let combined = Option.value(Id.Map.find(recorded, id), ~default=[]) @ runs;
  let kept =
    List.length(combined) <= 11
      ? combined : List.take(combined, 10) @ [List.last_exn(combined)];
  Id.Map.set(recorded, ~key=id, ~data=kept);
};

/* Merge `ext` into `base`, shifting probe step bounds when the timelines
 * don't line up (base.step_count vs ext.initial_step_count). */
let append = (base: t, ext: t): t => {
  let delta = base.step_count - ext.initial_step_count;
  let probes =
    Id.Map.fold(
      ext.probes,
      ~init=base.probes,
      ~f=(~key as id, ~data as ext_samples, acc) => {
        let samples =
          if (delta == 0) {
            ext_samples;
          } else {
            List.map(~f=shift_sample(delta), ext_samples);
          };
        let existing =
          switch (Id.Map.find(acc, id)) {
          | Some(l) => l
          | None => []
          };
        Id.Map.set(acc, ~key=id, ~data=samples @ existing);
      },
    );
  let tests =
    List.fold_left(
      ~f=
        (acc, (id, reports)) =>
          List.fold_left(
            ~f=(acc, report) => TestMap.extend((id, report), acc),
            ~init=acc,
            reports,
          ),
      ~init=base.tests,
      ext.tests,
    );
  let obs_trace =
    switch (ext.obs_trace) {
    | [] => base.obs_trace
    | ext_events => ext_events @ base.obs_trace
    };
  {
    ...base,
    step_count: base.step_count + (ext.step_count - ext.initial_step_count),
    probes,
    tests,
    failed_runs:
      Id.Map.fold(
        ext.failed_runs, ~init=base.failed_runs, ~f=(~key, ~data, acc) =>
        append_failed_runs(key, data, acc)
      ),
    theorems: ext.theorems @ base.theorems,
    /* ext's spans are balanced by the time it is appended (spans never
     * cross top-level segment boundaries); the base's in-flight opens
     * carry through. */
    obs_opens: base.obs_opens,
    obs_trace,
  };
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

let get_tests = ({tests, _}) => tests;

let get_failed_runs = ({failed_runs, _}: t) => failed_runs;

let get_probes = ({probes, _}) => probes;

let get_theorems = ({theorems, _}) => theorems;

let get_incr_eval = ({incr_eval, _}: t) => incr_eval;

let add_incr_entry = (state: t, id: Id.t, entry: IncrEval.entry(t)): t => {
  ...state,
  incr_eval: IncrEval.add_entry(id, entry, state.incr_eval),
};

let update =
    (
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

  let add_theorem = ({theorems, _} as es, id, name, env, goal) => {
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
          (CallStack.add_entry(call_stack, frame), state);
        | RecordTest({exp, predicate, status, hint}) =>
          let id = DHExp.rep_id(exp);
          let (replay_predicate, failed_runs) =
            switch (status) {
            | Fail => (
                Some(Substitution.in_exp(env, predicate)),
                append_failed_runs(
                  id,
                  [
                    {
                      predicate,
                      env,
                    },
                  ],
                  state.failed_runs,
                ),
              )
            | Pass
            | Indet => (None, state.failed_runs)
            };
          let report: TestMap.instance_report = {
            exp,
            status,
            hint,
            replay_predicate,
          };
          let tests = TestMap.extend((id, report), state.tests);
          (
            call_stack,
            {
              ...state,
              tests,
              failed_runs,
            },
          );
        | RecordPatMatch({samples: sample_closures, _}) =>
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
          (call_stack, state);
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
          (call_stack, record_event(state, ObsTrace.Minted(sample)));
        | RecordTheorem(id, name, env, goal) => (
            call_stack,
            add_theorem(state, id, name, env, goal),
          )
        },
    ~init=(call_stack, state),
    side_effects,
  );
};
