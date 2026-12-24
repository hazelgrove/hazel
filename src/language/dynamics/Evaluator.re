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

/* Declared delegations: a delegating administrative step (see
 * Transition.provenance_of_kind) rebuilds a redex under its own id, and some of
 * what is evaluated then was observed before. It CONTINUES that observation
 * instead of opening a span of its own (the delegation law; consumed in
 * eval_3_record_probe_sample). A delegation holds until a call is entered: what
 * runs in one is new, also if it has the same id (recursion). */
type delegations = {
  /* the redexes, whose spans are open; only those that are probe targets */
  redexes: list(Id.t),
  /* applying a partial application, or a function through its type, or casting
     the argument of a stuck call to show labels: the function and the
     arguments, all of them evaluated, are evaluated again as those of the
     rebuilt call */
  operands: bool,
};

let no_delegations = {
  redexes: [],
  operands: false,
};

let continues_delegation = (expr_id: Id.t, delegations): bool =>
  delegations.operands
  || List.mem(delegations.redexes, expr_id, ~equal=Id.equal);

let rec evaluate =
        // Constants
        (
          ~same_elab: IncrEval.same_elab,
          ~prev: EvaluatorState.incr_eval=IncrEval.empty,
          ~track_reuse: bool,
          ~reused_ids: Id.Map.t(unit),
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
          ~pinned_tail: list(Id.t),
          ~delegations: delegations,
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
      ~same_elab,
      ~prev,
      ~track_reuse,
      ~reused_ids,
      ~eval_info,
      ~outbox,
    );
  let expr_id = DHExp.rep_id(exp);
  /* Directly under a `Closure`, a value that needs an environment (a
   * function, a hole, ...) is left unwrapped, since the enclosing `Closure`
   * supplies it. Note when that happens, so the cache entry recorded for
   * this id can carry the environment itself: an entry is replayed wherever
   * its id is reached again, where no enclosing `Closure` will supply it. */
  let omitted_closure = ref(false);
  let in_closure =
    Option.map(
      in_closure,
      ~f=(f, ()) => {
        omitted_closure := true;
        f();
      },
    );
  /* Outbox publication keys only on proper program nodes
   * (EvalInfo.is_program_node).
   * Administrative/stepped intermediates never publish: doing so either
   * collides with StreamCollector's own Exp.temp nodes (truncating the
   * walk so streamed results appear to go backwards) or never matches
   * the walk; and carrying a prior program id across intermediates
   * publishes eval_5's fresh empty inner_state under it, making the
   * collector short-circuit. current_top_id = None ⇒ no outbox write,
   * so the last program-node publish stands until the next one. */
  let current_top_id =
    if (in_place && EvalInfo.is_program_node(expr_id, eval_info)) {
      Some(expr_id);
    } else if (in_place) {
      None;
    } else {
      current_top_id;
    };
  let replay_state = (state: EvaluatorState.t): EvaluatorState.t =>
    EvaluatorState.clear_transient({
      ...state,
      incr_eval: IncrEval.empty,
    });
  let update_outbox_current = (state: EvaluatorState.t) =>
    switch (outbox, current_top_id) {
    | (Some(outbox), Some(id)) =>
      outbox :=
        IncrEval.set_outbox_current(~id, ~state=replay_state(state), outbox^)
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
          ~pinned_tail,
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

    let (call_stack, pinned_tail, new_state) =
      EvaluatorState.update(
        eval_info,
        state^,
        call_stack,
        pinned_tail,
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
        ReusePass.update_reuse_map_after_effects(
          ~rhs_reused=source_id => Id.Map.mem(reused_ids, source_id),
          ~reuse_map,
          effects,
        );
      };

    Trampoline.return((
      is_finished,
      call_stack,
      in_place,
      pinned_tail,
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
    let outer_stack = call_stack;
    let.trampoline (
      is_finished,
      call_stack,
      in_place,
      pinned_tail,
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
        phys_equal(call_stack, outer_stack) ? delegations : no_delegations;
      let delegations =
        switch (Option.map(~f=provenance_of_kind, kind)) {
        | Some(Administrative({ may_delegate: true }))
            when Id.Map.mem(eval_info.targets, DHExp.rep_id(exp)) => {
            ...delegations,
            redexes: [DHExp.rep_id(exp), ...delegations.redexes],
          }
        | _ => delegations
        };
      let delegations =
        switch (kind) {
        | Some(DeferredAp | AscriptionAp) => {
            ...delegations,
            operands: true,
          }
        | _ => delegations
        };
      Trampoline.Next(
        () =>
          evaluate(
            ~reuse_map=body_reuse_map,
            ~in_closure?,
            ~call_stack,
            ~in_place,
            ~ascribed=
              Option.bind(kind, ~f=kind => pushed_ascription(kind, exp)),
            ~pinned_tail,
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
     * heuristically by ascription dominance in Sample.Log.add,
     * applied by the trace fold — unifying it needs delegation markers
     * that scope over subtree re-evaluation; deferred.) */
    switch (Id.Map.find(eval_info.targets, expr_id)) {
    | Some(probe) when !continues_delegation(expr_id, delegations) =>
      /* The probe sample for THIS expression uses the call_stack it was
       * entered with, before any RecordStackFrame inside it; the updated
       * call_stack is what recursive evaluation passes to inner
       * expressions, so they see the app_id. */
      state :=
        EvaluatorState.record_event(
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
          state^,
          ObsTrace.SpanClose({
            syntax_id: expr_id,
            value: final_value,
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
         through, with no bind. Operands evaluated again (delegations) are
         not in place either: they have their entry, with the samples, from
         the first time. */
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
        IncrEval.reuse_check(
          ~same_elab,
          ~prev,
          ~reuse_map,
          ~eval_info,
          ~ascribed,
          ~id=expr_id,
        )
      ) {
      | Some(entry) =>
        // Evaluation cache hit: reuse previous result
        state := EvaluatorState.append(state^, entry.state);
        update_outbox_current(state^);
        // Add the entry to the next incremental evaluation cache
        state := EvaluatorState.add_incr_entry(state^, expr_id, entry);
        // Copy cache entries for every sub-id of the reused subtree from prev
        state :=
          {
            ...state^,
            incr_eval:
              IncrEval.copy_descendant_entries(
                ~root_id=expr_id,
                ~root=entry.prev_elab,
                ~prev,
                state^.incr_eval,
              ),
          };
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
        switch (EvalInfo.find_opt(expr_id, eval_info)) {
        | None => Trampoline.return(final_value)
        | Some({
            program_term: prev_elab,
            names,
            probe_targets: prev_probe_targets,
            _,
          }) =>
          let entry: IncrEval.entry(EvaluatorState.t) = {
            prev_elab,
            prev_ascribed: ascribed,
            prev_reuse_map:
              IncrEval.make_clean(
                IncrEval.restrict_to_vars(reuse_map, names),
              ),
            prev_probe_targets,
            value:
              omitted_closure^
                ? IdTagged.FreshGrammar.Exp.closure(env, final_value)
                : final_value,
            state: replay_state(state^),
          };

          switch (outbox) {
          | Some(outbox) =>
            outbox := IncrEval.add_outbox_entry(expr_id, entry, outbox^)
          | None => ()
          };
          state := EvaluatorState.add_incr_entry(state^, expr_id, entry);
          Trampoline.return(final_value);
        };
      };
    };

  /* [PERF] Where the incremental cache works, each expression collects
     its own state, which eval_4_reuse records in its entry and a reuse
     replays; elsewhere (inside a call, say) the caller's state is shared. The open
     spans are not its own, but it can tell of the one that it continues:
     the call that a delegating step rebuilt is entered here. */
  let eval_5_state_merge =
      (~call_stack: CallStack.t, ~delegations, ~state, ~expr_id, env, exp) =>
    if (in_place) {
      let inner_state =
        ref({
          ...EvaluatorState.empty_at(parent_state^.step_count),
          obs_opens: parent_state^.obs_opens,
        });
      let.trampoline final_value =
        eval_4_reuse(
          ~call_stack,
          ~delegations,
          ~state=inner_state,
          ~expr_id,
          env,
          exp,
        );
      let new_state = EvaluatorState.append(state^, inner_state^);
      state :=
        {
          ...new_state,
          obs_opens: inner_state^.obs_opens,
          incr_eval:
            IncrEval.add_stream(inner_state^.incr_eval, new_state.incr_eval),
        };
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

let completed = (state: EvaluatorState.t): EvaluatorState.t => {
  ...state,
  incr_eval: {
    ...state.incr_eval,
    steps: state.step_count,
  },
};

let finish = (~env, e: DHExp.t): Exp.t =>
  e |> Substitution.in_exp(env) |> Exp.replace_all_ids;

/* Shared setup for all evaluation entry points: run the reuse pass to find
 * reusable cache entries, then build the (unstarted) evaluation trampoline. */
let prepare_evaluation =
    /* the one the reuse pre-pass used, when the caller ran it: the
       evaluation asks again about every expression the pass asked about */
    (
      ~same_elab: IncrEval.same_elab=IncrEval.same_elab(),
      ~prev,
      ~eval_info: EvalInfo.t,
      ~env,
      ~reuse_map: option(IncrEval.reuse_map),
      /* the reuse pre-pass for THIS request, when the caller already ran
         it (the worker posts it as the reuse plan): the pass is a full
         walk of the program and was costing as much as the evaluation */
      ~reuse_stream: option(IncrEval.t(EvaluatorState.t))=None,
      ~outbox,
      d: DHExp.t,
    )
    : (ref(EvaluatorState.t), Trampoline.t(DHExp.t)) => {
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
  let state = ref(EvaluatorState.empty);
  /* The pre-pass only yields entries via reuse_check, which needs both a
   * non-empty prev and statics; otherwise it is a full walk of the program
   * for a guaranteed-empty result. */
  let reused_ids =
    IncrEval.is_empty(prev) || !EvalInfo.has_statics(eval_info)
      ? Id.Map.empty
      : Id.Map.map(
          (
            switch (reuse_stream) {
            | Some(stream) => stream
            | None =>
              ReusePass.reuse_pass(
                ~same_elab,
                ~prev,
                ~eval_info,
                ~env,
                ~reuse_map,
                d,
              )
            }
          ).
            entries,
          ~f=_ =>
          ()
        );
  let result =
    evaluate(
      ~same_elab,
      ~prev,
      ~track_reuse,
      ~eval_info,
      ~call_stack=CallStack.empty,
      ~in_place=true,
      ~pinned_tail=
        Option.value_map(eval_info.pinned, ~default=[], ~f=List.rev),
      ~delegations=no_delegations,
      ~reuse_map,
      ~reused_ids,
      ~parent_state=state,
      ~outbox,
      ~current_top_id=None,
      env,
      d,
    );
  (state, result);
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
  let (state, result) =
    prepare_evaluation(~prev, ~eval_info, ~env, ~reuse_map, ~outbox, d);
  switch (
    Trampoline.Yielding.run_slice(
      ~step_budget=step_limit,
      result |> Trampoline.Yielding.start,
    )
  ) {
  | SliceDone(x, _) =>
    LimitedCompleted((finish(~env, x), completed(state^)))
  | SliceYielded(_) => StepLimitExceeded
  };
};

type yielding_evaluation = {
  env: Environment.t(Exp.t),
  state: ref(EvaluatorState.t),
  outbox: ref(IncrEval.outbox(EvaluatorState.t)),
  continuation: Trampoline.Yielding.continuation(DHExp.t),
};

type yielding_result =
  | EvaluationCompleted((Exp.t, EvaluatorState.t))
  | EvaluationYielded(yielding_evaluation);

let start_yielding_evaluation =
    (
      ~same_elab: option(IncrEval.same_elab)=?,
      ~prev: EvaluatorState.incr_eval=IncrEval.empty,
      ~eval_info: EvalInfo.t=EvalInfo.empty,
      ~env,
      ~reuse_map: option(IncrEval.reuse_map)=?,
      ~reuse_stream: option(IncrEval.t(EvaluatorState.t))=?,
      d: DHExp.t,
    )
    : yielding_evaluation => {
  let outbox = ref(IncrEval.empty_outbox);
  let (state, result) =
    prepare_evaluation(
      ~same_elab?,
      ~prev,
      ~eval_info,
      ~env,
      ~reuse_map,
      ~reuse_stream,
      ~outbox=Some(outbox),
      d,
    );
  {
    env,
    state,
    outbox,
    continuation: Trampoline.Yielding.start(result),
  };
};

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
      completed(evaluation.state^),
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
  let (state, result) =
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
  | SliceDone(x, steps) =>
    Some(((finish(~env, x), completed(state^)), steps))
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
      ~prev: EvaluatorState.incr_eval=IncrEval.empty,
      ~eval_info: EvalInfo.t=EvalInfo.empty,
      ~env,
      d: DHExp.t,
    )
    : (Exp.t, EvaluatorState.t) => {
  let (state, result) =
    prepare_evaluation(
      ~prev,
      ~eval_info,
      ~env,
      ~reuse_map=None,
      ~outbox=None,
      d,
    );
  /* Must be sequenced before reading `state`: running the trampoline is what
     populates it, and tuple components are evaluated right-to-left. */
  let value = finish(~env, Trampoline.run(result));
  (value, completed(state^));
};
