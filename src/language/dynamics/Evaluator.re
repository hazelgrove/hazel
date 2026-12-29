open Transition;
open Trampoline.Syntax;

module EvaluatorEVMode: {
  type status =
    | Final
    | Uneval;

  include
    EV_MODE with
      type inner_result = Trampoline.t(DHExp.t) and
      type result =
        Trampoline.t(
          (status, list(EvaluatorState.effect), option(step_kind), DHExp.t),
        );
} = {
  type status =
    | Final
    | Uneval;

  type inner_result = Trampoline.t(DHExp.t);
  /* The step kind rides the result (None for non-step finals) so eval_2
     can read the step's provenance (Transition.provenance_of_kind) and
     declare delegated re-evaluations. */
  type result =
    Trampoline.t(
      (status, list(EvaluatorState.effect), option(step_kind), DHExp.t),
    );
  type requirement('a) = Trampoline.t('a);
  type requirements('a, 'b) = Trampoline.t(('a, 'b));

  let req_final = (f, _, x) => {
    let.trampoline x = Next(() => f(x));
    Trampoline.return(x);
  };

  let rec req_all_final = (f, i, xs) =>
    switch (xs) {
    | [] => Trampoline.return([])
    | [x, ...xs] =>
      let.trampoline x' = req_final(f, Fn.id, x);
      let.trampoline xs' = req_all_final(f, i, xs);
      Trampoline.return([x', ...xs']);
    };

  let otherwise = (_, c) => Trampoline.return(((), c));
  let (and.) = (t1, t2) => {
    let.trampoline (x1, c1) = t1;
    let.trampoline x2 = t2;
    Trampoline.return(((x1, x2), c1(x2)));
  };
  let (let.) = (t1, s) => {
    let.trampoline (x, c) = t1;
    switch (s(x)) {
    | Step({ expr, side_effects, kind, is_value: true }) =>
      Trampoline.return((Final, side_effects, Some(kind), expr))
    | Step({ expr, side_effects, kind, is_value: false }) =>
      Trampoline.return((Uneval, side_effects, Some(kind), expr))
    | Constructor
    | Value
    | Indet => Trampoline.return((Final, [], None, c))
    };
  };
};

module Eval = Transition(EvaluatorEVMode);

/* A declared delegation: a delegating administrative step (cast
 * distribution rebuilding a redex under its own id — see
 * Transition.provenance_of_kind) pushes the redex's span key here, and a
 * nested evaluation matching it CONTINUES the enclosing observation span
 * instead of opening its own (the delegation law; consumed in
 * eval_3_record_probe_sample). Keys are (syntax id, call-stack instance);
 * genuine re-entry (recursion) always differs in stack. The stack is
 * kept by reference, not projected to ids: projecting is O(depth) per
 * delegating step, which made an ascription inside deep recursion
 * quadratic (#2524). Only probe targets are declared, since only a
 * target's key is ever looked up. */
type delegation = (Id.t, CallStack.t);

let continues_delegation =
    (expr_id: Id.t, call_stack: CallStack.t, delegations: list(delegation))
    : bool =>
  List.exists(
    ~f=
      ((id, stack): delegation) =>
        Id.equal(id, expr_id)
        /* the continuation runs on the very stack value that was declared */
        && (
          phys_equal(stack, call_stack) || CallStack.equal(stack, call_stack)
        ),
    delegations,
  );

/* Whether a value was left without its environment (see `omitted_closure`),
 * and that value with it, once something has asked for it. */
type omitted_closure =
  | Not_omitted
  | Omitted
  | Put_back(DHExp.t);

/* `value` with the closure that was left out, if one was: the same object for
 * the probe sample and the cache entry of one expression. */
let with_omitted_closure =
    (omitted: ref(omitted_closure), env, value: DHExp.t): DHExp.t =>
  switch (omitted^) {
  | Not_omitted => value
  | Put_back(closed) => closed
  | Omitted =>
    let closed = IdTagged.FreshGrammar.Exp.closure(env, value);
    omitted := Put_back(closed);
    closed;
  };

let rec evaluate =
        // Constants
        (
          ~prev: EvaluatorState.incr_eval=IncrEval.empty,
          /* Compares terms, and remembers what this evaluation has compared
             (IncrEval.reuse_check). */
          ~same: Equality.equality,
          ~track_reuse: bool,
          ~record_trace: bool,
          ~take_sample_slot: Id.t => bool,
          ~allow_call_enter: Id.t => bool,
          /* What this evaluation leaves for the next one, so far. One for all
             of it: kept in the state of each expression, the entries would be
             merged into those of the one around it at every level. */
          ~cache: ref(EvaluatorState.incr_eval),
          ~eval_info: EvalInfo.t,
          // Call Stack
          ~in_closure=?,
          ~call_stack: CallStack.t,
          /* Whether `exp` is evaluated in its place in the program
             (Transition.stays_in_place): the incremental cache works only
             there. */
          ~in_place: bool,
          /* The type of the ascription pushed into `exp`, if one was
             (Transition.pushed_ascription) */
          ~ascribed: option(Typ.t)=None,
          ~delegations: list(delegation),
          // Inputs
          ~reuse_map: IncrEval.reuse_map,
          env,
          exp: DHExp.t,
          // Outputs
          ~parent_state: ref(EvaluatorState.t),
          ~outbox: option(ref(IncrEval.outbox(EvaluatorState.t))),
          ~current_top_id: option(Id.t),
        )
        : Trampoline.t(DHExp.t) => {
  /* NOTE: This trampoline looks like it only returns an expression, but
   * it also mutates the parent_state and outbox references while it's
   * running. */

  let evaluate =
    evaluate(
      ~same,
      ~prev,
      ~track_reuse,
      ~record_trace,
      ~take_sample_slot,
      ~allow_call_enter,
      ~cache,
      ~eval_info,
      ~outbox,
    );
  let expr_id = DHExp.rep_id(exp);
  /* Directly under a `Closure`, a value that needs an environment (a
   * function, a hole, ...) is left unwrapped, since the enclosing `Closure`
   * supplies it. Note when that happens, so the probe sample and the cache
   * entry recorded for this id can carry the environment themselves: a sample
   * is read, and an entry replayed wherever its id is reached again, where no
   * enclosing `Closure` will supply it. */
  let omitted_closure = ref(Not_omitted);
  let in_closure =
    Option.map(
      in_closure,
      ~f=(f, ()) => {
        omitted_closure := Omitted;
        f();
      },
    );
  /* What the program has here, if this is one of its expressions, evaluated in
   * its place (EvalInfo.find_opt). */
  let program = in_place ? EvalInfo.find_opt(expr_id, eval_info) : None;
  /* Outbox publication keys only on proper program nodes.
   * Administrative/stepped intermediates never publish: doing so either
   * collides with StreamCollector's own Exp.temp nodes (truncating the
   * walk so streamed results appear to go backwards) or never matches
   * the walk; and carrying a prior program id across intermediates
   * publishes eval_5's fresh empty inner_state under it, making the
   * collector short-circuit. current_top_id = None ⇒ no outbox write,
   * so the last program-node publish stands until the next one. */
  let current_top_id =
    in_place ? Option.map(program, ~f=_ => expr_id) : current_top_id;
  let update_outbox_current = (state: EvaluatorState.t) =>
    switch (outbox, current_top_id) {
    | (Some(outbox), Some(id)) =>
      outbox :=
        IncrEval.set_outbox_current(
          ~id,
          ~state=EvaluatorState.clear_transient(state),
          outbox^,
        )
    | (None, _)
    | (_, None) => ()
    };

  // Fully evaluate all children and take this expression one step forward
  let eval_0_main =
      (
        ~reuse_map,
        ~in_closure=?,
        ~call_stack,
        ~delegations,
        ~state,
        env,
        exp: DHExp.t,
      )
      : EvaluatorEVMode.result => {
    Eval.transition(
      (~in_closure=?, env, child) =>
        evaluate(
          ~reuse_map,
          ~in_closure?,
          ~call_stack,
          ~in_place,
          ~delegations,
          ~parent_state=state,
          ~current_top_id,
          env,
          child,
        ),
      ~mode=`Environment,
      ~targets=eval_info.targets,
      ~in_closure?,
      env,
      exp,
    );
  };

  // Do the above but also run side effects on state and stack
  let eval_1_effects =
      (
        ~reuse_map,
        ~in_closure=?,
        ~call_stack,
        ~delegations,
        ~state,
        env,
        exp: DHExp.t,
      ) => {
    let.trampoline (is_finished, effects, kind, next) =
      eval_0_main(
        ~reuse_map,
        ~in_closure?,
        ~call_stack,
        ~delegations,
        ~state,
        env,
        exp,
      );

    let (call_stack, new_state) =
      EvaluatorState.update(
        ~record_trace,
        ~allow_call_enter,
        ~take_sample_slot,
        eval_info,
        state^,
        call_stack,
        env,
        exp,
        effects,
      );

    state := new_state;
    update_outbox_current(state^);

    let in_place = in_place && Option.for_all(kind, ~f=stays_in_place);

    /* Out of place there is no incremental cache, so nothing downstream
     * consumes the map: skip the update. */
    let body_reuse_map =
      if (!track_reuse || !in_place) {
        reuse_map;
      } else {
        EvaluatorState.update_reuse_map_after_effects(
          ~rhs_reused=source_id => Id.Map.mem(cache^.reused, source_id),
          ~reuse_map,
          effects,
        );
      };

    Trampoline.return((
      is_finished,
      call_stack,
      in_place,
      body_reuse_map,
      kind,
      next,
    ));
  };

  // Do the above but until the expression is final
  let eval_2_until_final =
      (
        ~reuse_map,
        ~in_closure=?,
        ~call_stack,
        ~delegations,
        ~state,
        env,
        exp: DHExp.t,
      ) => {
    let.trampoline (
      is_finished,
      call_stack,
      in_place,
      body_reuse_map,
      kind,
      next,
    ) =
      eval_1_effects(
        ~reuse_map,
        ~in_closure?,
        ~call_stack,
        ~delegations,
        ~state,
        env,
        exp,
      );

    switch (is_finished) {
    | Final => Trampoline.return(next)
    | Uneval =>
      /* A delegating step re-evaluates this redex's id inside `next`;
       * declare the continuation so the nested eval_3 doesn't open a
       * second span. Populated by the dynamics' own provenance — not
       * inferred — so an undeclared same-id re-evaluation now surfaces
       * as a visible duplicate sample instead of a silent suppression. */
      let delegations =
        switch (Option.map(~f=provenance_of_kind, kind)) {
        | Some(Administrative({ may_delegate: true }))
            when Id.Map.mem(eval_info.targets, DHExp.rep_id(exp)) => [
            (DHExp.rep_id(exp), call_stack),
            ...delegations,
          ]
        | _ => delegations
        };
      let ascribed =
        switch (Option.bind(kind, ~f=kind => pushed_ascription(kind, exp))) {
        | Some(_) as pushed => pushed
        /* A step that keeps the id, as the one that closes a fixpoint, goes
           on with the same expression: what was pushed into that still is. */
        | None =>
          Option.is_some(ascribed) && Id.equal(DHExp.rep_id(next), expr_id)
            ? ascribed : None
        };
      Trampoline.Next(
        () =>
          evaluate(
            ~reuse_map=body_reuse_map,
            ~in_closure?,
            ~call_stack,
            ~in_place,
            ~ascribed,
            ~delegations,
            ~parent_state=state,
            ~current_top_id,
            env,
            next,
          ),
      );
    };
  };

  // Do the above but also record probe samples if required
  let eval_3_record_probe_sample =
      (
        ~call_stack: CallStack.t,
        ~delegations,
        ~state: ref(EvaluatorState.t),
        ~expr_id,
        env,
        exp: DHExp.t,
      ) => {
    /* Delegation law: at most one observation span per (source id,
     * call-stack instance). A delegating administrative step declares the
     * continuation (see eval_2); an evaluation matching a declared key
     * CONTINUES that span — no second SpanOpen, no second sample. The
     * span-opening evaluation mints on close: full step range, post-cast
     * value, enter-data attached to the open span by the trace fold.
     * (The different-stack flavor of this smear is still handled
     * heuristically by ascription dominance in Sample.Map.dominated,
     * applied by the trace fold — unifying it needs delegation markers
     * that scope over subtree re-evaluation; deferred.) */
    switch (Id.Map.find(eval_info.targets, expr_id)) {
    | Some(probe)
        when
          !continues_delegation(expr_id, call_stack, delegations)
          && take_sample_slot(expr_id) =>
      /* The probe sample for THIS expression uses the call_stack it was
       * entered with, before any RecordStackFrame inside it; the updated
       * call_stack is what recursive evaluation passes to inner
       * expressions, so they see the app_id. */
      state :=
        EvaluatorState.record_event(
          ~record_trace,
          state^,
          ObsTrace.SpanOpen({
            syntax_id: expr_id,
            stack: call_stack,
            step: state^.step_count,
          }),
        );

      let.trampoline final_value =
        eval_2_until_final(
          ~reuse_map,
          ~in_closure?,
          ~call_stack,
          ~delegations,
          ~state,
          env,
          exp,
        );

      /* Closing the span mints the sample: record_event runs the trace
       * fold, which pops the open span (start step, stack, enter-data)
       * and lands the sample in state.probes. */
      state :=
        EvaluatorState.record_event(
          ~record_trace,
          state^,
          ObsTrace.SpanClose({
            syntax_id: expr_id,
            value: with_omitted_closure(omitted_closure, env, final_value),
            env,
            spec: probe,
            step: state^.step_count - 1,
          }),
        );
      update_outbox_current(state^);
      Trampoline.return(final_value);
    | None
    | Some(_) =>
      /* not a probe target, or continuing a span a delegating step
         opened: nothing to record around it, so no bind (a bind that
         only returns its value costs a step and three allocations, at
         every node) */
      eval_2_until_final(
        ~reuse_map,
        ~in_closure?,
        ~call_stack,
        ~delegations,
        ~state,
        env,
        exp,
      )
    };
  };

  // Do the above but also reuse the previous result if possible
  let eval_4_reuse =
      (
        ~call_stack: CallStack.t,
        ~delegations,
        ~state: ref(EvaluatorState.t),
        ~expr_id,
        env,
        exp: DHExp.t,
      )
      : Trampoline.t(DHExp.t) =>
    if (!in_place) {
      /* no entry is reused or recorded, so the result passes straight
         through, with no bind. */
      eval_3_record_probe_sample(
        ~call_stack,
        ~delegations,
        ~state,
        ~expr_id,
        env,
        exp,
      );
    } else {
      switch (
        Option.bind(program, ~f=program =>
          IncrEval.reuse_check(
            ~same,
            ~prev,
            ~reuse_map,
            ~program,
            ~ascribed,
            ~id=expr_id,
          )
        )
      ) {
      | Some(entry) =>
        // Evaluation cache hit: reuse previous result
        switch (outbox) {
        | Some(outbox) =>
          outbox := IncrEval.add_outbox_reused(expr_id, entry, outbox^)
        | None => ()
        };
        state := EvaluatorState.append(state^, entry.state);
        update_outbox_current(state^);
        // Add the entry to the next incremental evaluation cache, with those
        // for every sub-id of the reused subtree from prev
        cache :=
          IncrEval.add_reused(expr_id, entry, cache^)
          |> IncrEval.copy_descendant_entries(
               ~root_id=expr_id,
               ~root=entry.prev_program_term,
               ~prev,
             );
        Trampoline.return(entry.value);
      | None =>
        // Evaluation cache miss: evaluate the expression from scratch
        let.trampoline final_value =
          eval_3_record_probe_sample(
            ~call_stack,
            ~delegations,
            ~state,
            ~expr_id,
            env,
            exp,
          );

        // Record incremental entry if required
        switch (program) {
        | None => Trampoline.return(final_value)
        | Some({
            program_term: prev_program_term,
            co_ctx,
            probe_targets: prev_probe_targets,
            _,
          }) =>
          let entry: IncrEval.entry(EvaluatorState.t) = {
            prev_program_term,
            prev_ascribed: ascribed,
            prev_reuse_map:
              IncrEval.make_clean(
                IncrEval.restrict_to_co_ctx(reuse_map, co_ctx),
              ),
            prev_probe_targets,
            value: with_omitted_closure(omitted_closure, env, final_value),
            state: EvaluatorState.clear_transient(state^),
          };

          switch (outbox) {
          | Some(outbox) =>
            outbox := IncrEval.add_outbox_entry(expr_id, entry, outbox^)
          | None => ()
          };
          cache := IncrEval.add_entry(expr_id, entry, cache^);
          Trampoline.return(final_value);
        };
      };
    };

  /* [PERF] Where the incremental cache works, each expression collects
     its own state, which eval_4_reuse records in its entry and a reuse
     replays; elsewhere (inside a call, say) the caller's state is shared. */
  let eval_5_state_merge =
      (~call_stack: CallStack.t, ~delegations, ~state, ~expr_id, env, exp) =>
    if (in_place) {
      let inner_state = ref(EvaluatorState.enter(parent_state^));
      let.trampoline final_value =
        eval_4_reuse(
          ~call_stack,
          ~delegations,
          ~state=inner_state,
          ~expr_id,
          env,
          exp,
        );
      state := EvaluatorState.leave(state^, inner_state^);
      update_outbox_current(inner_state^);
      Trampoline.return(final_value);
    } else {
      eval_4_reuse(~call_stack, ~delegations, ~state, ~expr_id, env, exp);
    };

  eval_5_state_merge(
    ~call_stack,
    ~delegations,
    ~state=parent_state,
    ~expr_id,
    env,
    exp,
  );
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type limited_result =
  | LimitedCompleted((Exp.t, EvaluatorState.t))
  | StepLimitExceeded;

let completed =
    (~cache: EvaluatorState.incr_eval, state: EvaluatorState.t)
    : EvaluatorState.t => {
  ...state,
  incr_eval: {
    ...cache,
    steps: state.step_count,
  },
};

let finish = (~env, e: DHExp.t): Exp.t =>
  e |> Substitution.in_exp(env) |> Exp.replace_all_ids;

/* Shared setup for all evaluation entry points: the (unstarted) evaluation
 * trampoline, and its final state, to be asked for once that has run. */
let prepare_evaluation =
    (
      ~record_trace=false,
      ~prev,
      ~eval_info: EvalInfo.t,
      ~env,
      ~reuse_map: option(IncrEval.reuse_map),
      ~outbox,
      d: DHExp.t,
    )
    : (unit => EvaluatorState.t, Trampoline.t(DHExp.t)) => {
  /* The reuse map is only ever consumed by reuse_check or by incr-entry
   * snapshots, both of which need statics in eval_info (reuse_check also
   * needs a non-empty prev). When neither can fire — e.g. `hazel run`,
   * MVU app dispatch — skip maintaining it: the per-binder
   * remove_pat_bindings walk dominates evaluation otherwise. */
  let track_reuse =
    !IncrEval.is_empty(prev) || EvalInfo.has_statics(eval_info);
  let reuse_map =
    switch (reuse_map) {
    | Some(m) => m
    | None =>
      track_reuse
        ? IncrEval.clean_reuse_map_of_env(env) : IncrEval.empty_reuse_map
    };
  /* Cap samples and open spans per probe id so diverging recursive functions
   * with probes stay bounded in memory until timeout. Once a probe reaches
   * Sample.max_samples_per_probe, the next attempt marks it saturated
   * (max + 1) so neither SpanOpen nor CallEnter allocates further data. */
  let sample_counts: Hashtbl.t(Id.t, int) =
    Hashtbl.create(~size=16, (module Id.Key));
  let take_sample_slot = (id: Id.t): bool =>
    switch (Hashtbl.find(sample_counts, id)) {
    | None =>
      Hashtbl.set(sample_counts, ~key=id, ~data=1);
      true;
    | Some(n) when n < Sample.max_samples_per_probe =>
      Hashtbl.set(sample_counts, ~key=id, ~data=n + 1);
      true;
    | Some(n) =>
      if (n == Sample.max_samples_per_probe) {
        Hashtbl.set(
          sample_counts,
          ~key=id,
          ~data=Sample.max_samples_per_probe + 1,
        );
      };
      false;
    };
  let allow_call_enter = (id: Id.t): bool =>
    switch (Hashtbl.find(sample_counts, id)) {
    | Some(n) => n <= Sample.max_samples_per_probe
    | None => false
    };
  let state = ref(EvaluatorState.empty);
  let cache = ref(IncrEval.empty);
  let result =
    evaluate(
      ~same=Equality.syntactic_with_annotations_remembering(),
      ~prev,
      ~track_reuse,
      ~record_trace,
      ~take_sample_slot,
      ~allow_call_enter,
      ~eval_info,
      ~call_stack=CallStack.empty,
      ~in_place=true,
      ~delegations=[],
      ~reuse_map,
      ~cache,
      ~parent_state=state,
      ~outbox,
      ~current_top_id=None,
      env,
      d,
    );
  (() => completed(~cache=cache^, state^), result);
};

let evaluate_and_limit =
    (
      ~step_limit: int,
      ~prev: EvaluatorState.incr_eval=IncrEval.empty,
      ~eval_info: EvalInfo.t=EvalInfo.empty,
      ~env,
      ~reuse_map: option(IncrEval.reuse_map)=?,
      ~outbox: option(ref(IncrEval.outbox(EvaluatorState.t)))=?,
      d: DHExp.t,
    )
    : limited_result => {
  let (final_state, result) =
    prepare_evaluation(~prev, ~eval_info, ~env, ~reuse_map, ~outbox, d);
  switch (
    Trampoline.Yielding.run_slice(
      ~step_budget=step_limit,
      result |> Trampoline.Yielding.start,
    )
  ) {
  | SliceDone(x, _) => LimitedCompleted((finish(~env, x), final_state()))
  | SliceYielded(_) => StepLimitExceeded
  };
};

type yielding_evaluation = {
  env: Environment.t(Exp.t),
  final_state: unit => EvaluatorState.t,
  outbox: ref(IncrEval.outbox(EvaluatorState.t)),
  continuation: Trampoline.Yielding.continuation(DHExp.t),
};

type yielding_result =
  | EvaluationCompleted((Exp.t, EvaluatorState.t))
  | EvaluationYielded(yielding_evaluation);

let start_yielding_evaluation =
    (
      ~prev: EvaluatorState.incr_eval=IncrEval.empty,
      ~eval_info: EvalInfo.t=EvalInfo.empty,
      ~env,
      ~reuse_map: option(IncrEval.reuse_map)=?,
      d: DHExp.t,
    )
    : yielding_evaluation => {
  let outbox = ref(IncrEval.empty_outbox);
  let (final_state, result) =
    prepare_evaluation(
      ~prev,
      ~eval_info,
      ~env,
      ~reuse_map,
      ~outbox=Some(outbox),
      d,
    );
  {
    env,
    final_state,
    outbox,
    continuation: Trampoline.Yielding.start(result),
  };
};

let has_completed_streaming_entries = (evaluation: yielding_evaluation): bool =>
  !IncrEval.is_empty(evaluation.outbox^.completed);

let drain_streaming_outbox =
    (evaluation: yielding_evaluation): IncrEval.outbox(EvaluatorState.t) => {
  let outbox = evaluation.outbox^;
  evaluation.outbox := IncrEval.empty_outbox;
  outbox;
};

let run_yielding_slice =
    (~step_budget: int, evaluation: yielding_evaluation): yielding_result =>
  switch (
    Trampoline.Yielding.run_slice(~step_budget, evaluation.continuation)
  ) {
  | SliceDone(x, _) =>
    EvaluationCompleted((
      finish(~env=evaluation.env, x),
      evaluation.final_state(),
    ))
  | SliceYielded(continuation) =>
    EvaluationYielded({
      ...evaluation,
      continuation,
    })
  };

let yielding_step_count = (evaluation: yielding_evaluation): int => {
  let Trampoline.Yielding.Continuation(_, _, step_counter) =
    evaluation.continuation;
  step_counter;
};

/* evaluate, also returning the work it did: the steps its trampoline
   actually took. A reused result costs the one step that fetches it. That
   is not EvaluatorState's step_count, which counts a reused subtree's
   steps again, to keep probe samples' step bounds in line: step_count is
   the same with or without reuse, and this is not. Deterministic for a
   given program and cache, so tests can hold it to a budget
   (Test_PerfBudgets) where a time would vary with the machine. */
let evaluate_counting_work_limited =
    (
      ~step_limit: int,
      ~prev: EvaluatorState.incr_eval=IncrEval.empty,
      ~eval_info: EvalInfo.t=EvalInfo.empty,
      ~env,
      d: DHExp.t,
    )
    : option(((Exp.t, EvaluatorState.t), int)) => {
  let (final_state, result) =
    prepare_evaluation(
      ~prev,
      ~eval_info,
      ~env,
      ~reuse_map=None,
      ~outbox=None,
      d,
    );
  switch (
    Trampoline.Yielding.run_slice(
      ~step_budget=step_limit,
      Trampoline.Yielding.start(result),
    )
  ) {
  | SliceDone(x, steps) => Some(((finish(~env, x), final_state()), steps))
  | SliceYielded(_) => None
  };
};

let evaluate_counting_work =
    (
      ~prev: EvaluatorState.incr_eval=IncrEval.empty,
      ~eval_info: EvalInfo.t=EvalInfo.empty,
      ~env,
      d: DHExp.t,
    )
    : ((Exp.t, EvaluatorState.t), int) =>
  switch (
    evaluate_counting_work_limited(
      ~step_limit=Int.max_value,
      ~prev,
      ~eval_info,
      ~env,
      d,
    )
  ) {
  | Some(result) => result
  /* an unbounded slice runs to the end */
  | None => failwith("evaluate_counting_work: slice yielded")
  };

let evaluate =
    (
      ~record_trace=false,
      ~prev: EvaluatorState.incr_eval=IncrEval.empty,
      ~eval_info: EvalInfo.t=EvalInfo.empty,
      ~env,
      d: DHExp.t,
    )
    : (Exp.t, EvaluatorState.t) => {
  let (final_state, result) =
    prepare_evaluation(
      ~record_trace,
      ~prev,
      ~eval_info,
      ~env,
      ~reuse_map=None,
      ~outbox=None,
      d,
    );
  /* Must be sequenced before asking for the state: running the trampoline is what
     populates it, and tuple components are evaluated right-to-left. */
  let value = finish(~env, Trampoline.run(result));
  (value, final_state());
};
