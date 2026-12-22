open Transition;
open Trampoline.Syntax;

/* Initialize Ascriptions with the builtin context at module-load time,
   so every entry point into ascription transitions (stepper,
   PatternMatch, Unboxing, projectors) sees it — not just paths that go
   through `evaluate`. The ref lives in Ascriptions because the direct
   dependency is cyclic (Ascriptions → Builtins → … → Ascriptions); it
   is constant after this. */
let () = Ascriptions.set_ctx(Builtins.ctx_init(None));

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
      let.trampoline x' = req_final(f, x => x, x);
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
    | Step({expr, side_effects, kind, is_value: true}) =>
      Trampoline.return((Final, side_effects, Some(kind), expr))
    | Step({expr, side_effects, kind, is_value: false}) =>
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
    ((id, stack): delegation) =>
      Id.equal(id, expr_id)
      /* the continuation runs on the very stack value that was declared */
      && (stack === call_stack || CallStack.equal(stack, call_stack)),
    delegations,
  );

/* The constants are bound once per run, and the recursion is over the
 * rest: the recursive calls used to re-apply evaluate to the constants,
 * which under js_of_ocaml allocated a closure per node and dispatched
 * every call through the generic (arity-mismatch) path, ~8% of evaluating
 * a livelit's view. */
let evaluate =
    // Constants
    (
      ~prev: EvaluatorState.incr_eval,
      ~track_reuse: bool,
      ~reused_ids: Id.Map.t(unit),
      ~eval_info: EvalInfo.t,
      /* calls reused from earlier evaluations (CallMemo): for evaluating
         a livelit's view again; None everywhere else */
      ~call_memo: option(CallMemo.t),
      // Outputs
      ~outbox: option(ref(IncrEval.outbox(EvaluatorState.t))),
    ) => {
  /* The per-node stages are siblings of evaluate, made once per run, not
   * closures made afresh at every node: what they used from the node
   * (current_top_id, reuse_map, in_closure) is passed to them instead. */
  let replay_state = (state: EvaluatorState.t): EvaluatorState.t =>
    EvaluatorState.clear_transient({
      ...state,
      incr_eval: IncrEval.empty,
    });
  let update_outbox_current =
      (current_top_id: option(Id.t), state: EvaluatorState.t) =>
    switch (outbox, current_top_id) {
    | (Some(outbox), Some(id)) =>
      outbox :=
        IncrEval.set_outbox_current(~id, ~state=replay_state(state), outbox^)
    | (None, _)
    | (_, None) => ()
    };
  let rec evaluate =
          // Call Stack
          (
            ~in_closure=?,
            ~call_stack: CallStack.t,
            ~delegations: list(delegation),
            // Inputs
            ~reuse_map: IncrEval.reuse_map,
            env,
            exp: DHExp.t,
            // Outputs
            ~parent_state: ref(EvaluatorState.t),
            ~current_top_id: option(Id.t),
          )
          : Trampoline.t(DHExp.t) => {
    /* NOTE: This trampoline looks like it only returns an expression, but
     * it also mutates the parent_state and outbox references while it's
     * running. */

    let expr_id = DHExp.rep_id(exp);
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
      if (call_stack == [] && EvalInfo.is_program_node(expr_id, eval_info)) {
        Some(expr_id);
      } else if (call_stack == []) {
        None;
      } else {
        current_top_id;
      };
    eval_5_state_merge(
      ~current_top_id,
      ~reuse_map,
      ~in_closure?,
      ~call_stack,
      ~delegations,
      ~state=parent_state,
      ~expr_id,
      env,
      exp,
    );
  }

  // Fully evaluate all children and take this expression one step forward
  and eval_0_main =
      (
        ~current_top_id: option(Id.t),
        ~reuse_map: IncrEval.reuse_map,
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
  }

  // Do the above but also run side effects on state and stack
  and eval_1_effects =
      (
        ~current_top_id: option(Id.t),
        ~reuse_map: IncrEval.reuse_map,
        ~in_closure=?,
        ~call_stack,
        ~delegations,
        ~state,
        env,
        exp: DHExp.t,
      ) => {
    let.trampoline (is_finished, effects, kind, next) =
      eval_0_main(
        ~current_top_id,
        ~reuse_map,
        ~in_closure?,
        ~call_stack,
        ~delegations,
        ~state,
        env,
        exp,
      );

    /* Most steps have no effects: then the step only counts, and taking
       that path first skips update's closures, its fold and its tuple,
       at every step. */
    let call_stack =
      switch (effects) {
      | [] =>
        state := EvaluatorState.tick(state^);
        call_stack;
      | _ =>
        let (call_stack, new_state) =
          EvaluatorState.update(
            eval_info,
            state^,
            call_stack,
            env,
            exp,
            effects,
          );
        state := new_state;
        call_stack;
      };
    update_outbox_current(current_top_id, state^);

    /* Function bodies are not incremental-cache boundaries: we do not record
     * entries while inside a call stack, and reuse_check also refuses reuse
     * there. Skip entirely when nothing downstream can consume the map. */
    let body_reuse_map =
      if (!track_reuse || call_stack != []) {
        reuse_map;
      } else {
        ReusePass.update_reuse_map_after_effects(
          ~rhs_reused=source_id => Id.Map.mem(source_id, reused_ids),
          ~reuse_map,
          effects,
        );
      };

    Trampoline.return((is_finished, call_stack, body_reuse_map, kind, next));
  }

  // Do the above but until the expression is final
  and eval_2_until_final =
      (
        ~current_top_id: option(Id.t),
        ~reuse_map: IncrEval.reuse_map,
        ~in_closure=?,
        ~call_stack,
        ~delegations,
        ~state,
        env,
        exp: DHExp.t,
      ) => {
    let.trampoline (is_finished, call_stack, body_reuse_map, kind, next) =
      eval_1_effects(
        ~current_top_id,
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
        switch (Option.map(provenance_of_kind, kind)) {
        | Some(Administrative({may_delegate: true}))
            when Id.Map.mem(DHExp.rep_id(exp), eval_info.targets) => [
            (DHExp.rep_id(exp), call_stack),
            ...delegations,
          ]
        | _ => delegations
        };
      let continue = () =>
        evaluate(
          ~reuse_map=body_reuse_map,
          ~in_closure?,
          ~call_stack,
          ~delegations,
          ~parent_state=state,
          ~current_top_id,
          env,
          next,
        );
      switch (call_memo, kind, next.term) {
      | (Some(memo), Some(FunAp), Closure(call_env, body))
          when
            !CallMemo.is_costly(memo, body)
            || CallMemo.worth_a_lookup(memo, body) =>
        /* a call: the same call as before gives what it gave before */
        let key =
          CallMemo.is_costly(memo, body)
            ? Some(CallMemo.key(call_env, body)) : None;
        switch (Option.bind(key, key => CallMemo.find(memo, body, key))) {
        | Some(value) => Trampoline.return(value)
        | None =>
          let steps_before = state^.step_count;
          Trampoline.Next(
            () => {
              let.trampoline value = continue();
              CallMemo.record(
                memo,
                ~steps=state^.step_count - steps_before,
                ~key?,
                call_env,
                body,
                value,
              );
              Trampoline.return(value);
            },
          );
        };
      | _ => Trampoline.Next(continue)
      };
    };
  }

  // Do the above but also record probe samples if required
  and eval_3_record_probe_sample =
      (
        ~current_top_id: option(Id.t),
        ~reuse_map: IncrEval.reuse_map,
        ~in_closure=?,
        ~call_stack: CallStack.t,
        ~delegations,
        ~state: ref(EvaluatorState.t),
        ~expr_id,
        env,
        exp: DHExp.t,
      ) => {
    switch (Id.Map.find_opt(expr_id, eval_info.targets)) {
    | None =>
      /* not a probe target: nothing to record around it, so no bind
         (a bind that only returns its value costs a step and three
         allocations, at every node) */
      eval_2_until_final(
        ~current_top_id,
        ~reuse_map,
        ~in_closure?,
        ~call_stack,
        ~delegations,
        ~state,
        env,
        exp,
      )
    | Some(_) =>
      let current_step_count = state^.step_count;

      /* Save original call_stack before update. For probed compound expressions
       * (Uneval case), we need this because:
       * - The updated call_stack (after RecordStackFrame) should be passed to
       *   recursive evaluation so inner expressions see the app_id
       * - But the probe sample for THIS expression should use the original
       *   call_stack (what it was before entering the function) */
      let original_call_stack = call_stack;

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
      let is_target = Id.Map.find_opt(expr_id, eval_info.targets);
      let continues_delegated_span =
        switch (is_target) {
        | None => false
        | Some(_) => continues_delegation(expr_id, call_stack, delegations)
        };
      switch (is_target) {
      | Some(_) when !continues_delegated_span =>
        state :=
          EvaluatorState.record_event(
            state^,
            ObsTrace.SpanOpen({
              syntax_id: expr_id,
              stack: original_call_stack,
              step: current_step_count,
            }),
          )
      | _ => ()
      };

      let.trampoline final_value =
        eval_2_until_final(
          ~current_top_id,
          ~reuse_map,
          ~in_closure?,
          ~call_stack,
          ~delegations,
          ~state,
          env,
          exp,
        );

      // Record probe sample when the span this evaluation opened closes
      switch (is_target) {
      | Some(probe) when !continues_delegated_span =>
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
        update_outbox_current(current_top_id, state^);
      | _ => ()
      };

      Trampoline.return(final_value);
    };
  }

  // Do the above but also reuse the previous result if possible
  and eval_4_reuse =
      (
        ~current_top_id: option(Id.t),
        ~reuse_map: IncrEval.reuse_map,
        ~in_closure=?,
        ~call_stack: CallStack.t,
        ~delegations,
        ~state: ref(EvaluatorState.t),
        ~expr_id,
        env,
        exp: DHExp.t,
      )
      : Trampoline.t(DHExp.t) =>
    if (call_stack != []) {
      /* inside a call: reuse_check refuses, and no entry is recorded, so
         this stage would only pass the value through */
      eval_3_record_probe_sample(
        ~current_top_id,
        ~reuse_map,
        ~in_closure?,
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
          ~call_stack,
          ~prev,
          ~reuse_map,
          ~eval_info,
          ~id=expr_id,
        )
      ) {
      | Some(entry) =>
        // Evaluation cache hit: reuse previous result
        state := EvaluatorState.append(state^, entry.state);
        update_outbox_current(current_top_id, state^);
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
            ~current_top_id,
            ~reuse_map,
            ~in_closure?,
            ~call_stack,
            ~delegations,
            ~state,
            ~expr_id,
            env,
            exp,
          );

        // Record incremental entry if required -- not for an open
        // function: a type application's result is its body, a bare
        // `fun` with no environment, which the caller goes on to close.
        // Reused as a value, it was applied as it stood and the run got
        // stuck (Test_IncrSlides: ^choice@<Style> on the Arms slide).
        let open_function = (d: DHExp.t) =>
          switch (d.term) {
          | Fun(_)
          | TypFun(_)
          | FixF(_, _, None) => true
          | _ => false
          };
        let info_snapshot =
          if (call_stack != [] || open_function(final_value)) {
            None;
          } else {
            EvalInfo.find_opt(expr_id, eval_info);
          };
        switch (info_snapshot) {
        | None => Trampoline.return(final_value)
        | Some({
            elab_term: prev_elab,
            co_ctx,
            probe_targets: prev_probe_targets,
            _,
          }) =>
          let entry: IncrEval.entry(EvaluatorState.t) = {
            prev_elab,
            prev_reuse_map:
              IncrEval.make_clean(
                IncrEval.restrict_to_co_ctx(reuse_map, co_ctx),
              ),
            prev_probe_targets,
            value: final_value,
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
    }

  // [PERF] We collect separate states for top-level expressions so we can replay those states.
  and eval_5_state_merge =
      (
        ~current_top_id: option(Id.t),
        ~reuse_map: IncrEval.reuse_map,
        ~in_closure=?,
        ~call_stack: CallStack.t,
        ~delegations,
        ~state,
        ~expr_id,
        env,
        exp,
      ) =>
    if (call_stack == []) {
      let inner_state = ref(EvaluatorState.empty_at(state^.step_count));
      let.trampoline final_value =
        eval_4_reuse(
          ~current_top_id,
          ~reuse_map,
          ~in_closure?,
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
          incr_eval:
            IncrEval.add_stream(inner_state^.incr_eval, new_state.incr_eval),
        };
      update_outbox_current(current_top_id, inner_state^);
      Trampoline.return(final_value);
    } else {
      eval_4_reuse(
        ~current_top_id,
        ~reuse_map,
        ~in_closure?,
        ~call_stack,
        ~delegations,
        ~state,
        ~expr_id,
        env,
        exp,
      );
    };
  evaluate;
};

[@deriving (show({with_path: false}), sexp, yojson)]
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
    (
      ~prev,
      ~eval_info: EvalInfo.t,
      ~env,
      ~reuse_map: option(IncrEval.reuse_map),
      ~call_memo: option(CallMemo.t)=None,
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
          _ => (),
          (
            switch (reuse_stream) {
            | Some(stream) => stream
            | None =>
              ReusePass.reuse_pass(~prev, ~eval_info, ~env, ~reuse_map, d)
            }
          ).
            entries,
        );
  let result =
    evaluate(
      ~prev,
      ~track_reuse,
      ~eval_info,
      ~call_stack=CallStack.empty,
      ~delegations=[],
      ~reuse_map,
      ~reused_ids,
      ~call_memo,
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
let evaluate_counting_work =
    (
      ~prev: EvaluatorState.incr_eval=IncrEval.empty,
      ~eval_info: EvalInfo.t=EvalInfo.empty,
      ~env,
      d: DHExp.t,
    )
    : ((Exp.t, EvaluatorState.t), int) => {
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
      ~step_budget=max_int,
      Trampoline.Yielding.start(result),
    )
  ) {
  | SliceDone(x, steps) => ((finish(~env, x), completed(state^)), steps)
  /* an unbounded slice runs to the end */
  | SliceYielded(_) => failwith("evaluate_counting_work: slice yielded")
  };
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

/* evaluate, without finish: the value as the evaluator left it, its
   functions still closures over their environments. finish substitutes
   every variable's value in, recursively and unshared, so a value whose
   functions close over many others -- a livelit view's HTML, each handler
   closing over the whole livelit -- comes out with a copy of each, every
   time: 76% of a Polygons click in Firefox. A caller that only reads the
   value's data, and applies its functions by evaluating again, can take
   it as it is. */
let evaluate_open = (~call_memo=?, ~env, d: DHExp.t): Exp.t => {
  let (_, result) =
    prepare_evaluation(
      ~prev=IncrEval.empty,
      ~eval_info=EvalInfo.empty,
      ~env,
      ~reuse_map=None,
      ~call_memo,
      ~outbox=None,
      d,
    );
  Trampoline.run(result);
};
