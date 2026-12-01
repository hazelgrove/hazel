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
    ~f=
      ((id, stack): delegation) =>
        Id.equal(id, expr_id)
        /* the continuation runs on the very stack value that was declared */
        && (
          phys_equal(stack, call_stack) || CallStack.equal(stack, call_stack)
        ),
    delegations,
  );

/* Checking theorems' proofs. Their `step` steps reduce with the stepper
 * (`EvaluatorStep`), not with this module's trampoline. */
module Proofs = {
  /* The steps a `step` proof step passes through silently. One proof
   * step is one meaningful reduction, so besides the stepper's auto-hidden
   * steps it also passes through `VarLookup`s. */
  let advance_hidden = (~max_steps=?, ~env, e) => {
    let hidden_step = e =>
      switch (EvaluatorStep.get_status(~settings=CoreSettings.on, e, env)) {
      | AutoStep(s) => Some(s)
      | AvailableSteps([s, ..._])
          when Poly.equal(EvaluatorStep.get_step_kind(s), VarLookup) =>
        Some(s)
      | AvailableSteps(_) => None
      };
    let rec advance = (~taken, e) =>
      switch (hidden_step(e), max_steps) {
      | (None, _) => Some(([], e))
      | (Some(_), Some(max)) when taken >= max => None
      | (Some(s), _) =>
        switch (EvaluatorStep.take_step(s)) {
        | Some(next) =>
          let justification =
            s |> EvaluatorStep.get_step_kind |> stepper_justification;
          advance(~taken=taken + 1, next)
          |> Option.map(~f=((rest, outgoing)) =>
               ([(e, justification, next), ...rest], outgoing)
             );
        | None => Some(([], e))
        }
      };
    advance(~taken=0, e);
  };

  /* One `step` proof step: the silent steps, the visible step, and the
   * silent steps after it. */
  let step: ProofCheck.step_fn =
    (~env, ~at, e) => {
      /* Unbounded, so never None. */
      let advance_hidden = e =>
        advance_hidden(~env, e) |> Option.value(~default=([], e));
      let (leading_auto_steps, e) = advance_hidden(e);
      let visible_step =
        switch (EvaluatorStep.get_status(~settings=CoreSettings.on, e, env)) {
        | AvailableSteps(steps) =>
          switch (at) {
          | Anywhere => Util.ListUtil.hd_opt(steps)
          | Root => List.find(~f=EvaluatorStep.is_at_root, steps)
          }
        | AutoStep(_) => None
        };
      switch (visible_step) {
      | Some(s) =>
        switch (EvaluatorStep.take_step(s)) {
        | Some(next) =>
          let (trailing_auto_steps, outgoing) = advance_hidden(next);
          Some(
            ProofCheck.{
              auto_incoming:
                List.map(
                  ~f=
                    ((_, justification, output)) => (justification, output),
                  leading_auto_steps,
                ),
              auto_outgoing:
                List.map(
                  ~f=((input, justification, _)) => (input, justification),
                  trailing_auto_steps,
                ),
              outgoing,
            },
          );
        | None => None
        }
      | None => None
      };
    };

  let check_proof =
      (~statics: ProofStatics.t, ~ctx: SemanticCtx.t, ~goal: Exp.t, proof)
      : ProofMap.t =>
    ProofCheck.check(~step, ~statics, ~ctx, Some(goal), proof) |> snd;

  /* A theorem's proof checked in `scope`: the statement's outer `forall`s
   * are introduced first, so their variables enter the proof's context,
   * and the proof is checked against the rest, including any `==>`
   * antecedents. The per-theorem stepper (`Theorems.re`) seeds its
   * goal the same way, so the two agree. */
  let check_theorem =
      (~statics: ProofStatics.t, ~scope: SemanticCtx.t, ~statement, proof)
      : ProofMap.t => {
    let (ctx, goal) = ProofCheck.peel_stmt_binders(scope, statement);
    check_proof(~statics, ~ctx, ~goal, proof);
  };

  /* An explore's steps checked in `scope`, from its expression, with no
   * goal to reach. The expression's free variables that evaluation didn't
   * bind are the ones the statics assumed (`Statics.explore_to_info_map`):
   * they enter the steps' context as a `forall`'s variables do. */
  let check_explore =
      (
        ~statics: ProofStatics.t,
        ~scope: SemanticCtx.t,
        ~env: Environment.t(Exp.t),
        e: Exp.t,
        proof,
      )
      : ProofMap.t => {
    let assumed =
      statics.co_ctx(Exp.rep_id(e))
      |> Option.value(~default=Util.VarMap.empty)
      |> Util.VarMap.to_list
      |> List.filter_map(~f=((name, entries: list(CoCtx.entry))) =>
           switch (Environment.lookup(env, name), entries) {
           | (Some(_), _)
           | (None, []) => None
           | (None, [use, ..._]) =>
             Some((
               name,
               statics.typ(use.id)
               |> Option.value(~default=Typ.fresh(Unknown(Internal))),
             ))
           }
         );
    let ctx =
      List.fold_left(
        ~f=
          (ctx, (name, ty)) =>
            ProofCheck.bind(ctx, Pat.fresh(Var(name)), ty),
        ~init=scope,
        assumed,
      );
    check_proof(~statics, ~ctx, ~goal=e, proof);
  };

  /* The proofs of the theorems evaluation reached, checked in the order it
   * reached them, each knowing the verdicts of the theorems before it, so
   * a proof that cites one can tell whether it rests on an unfinished
   * statement. Returns the proof map and the checks to cache.
   *
   * A check in `prev` is reused while the theorem, its scope and the
   * verdicts in it, and the values it names are the same. `inputs` has
   * the provenance of the values each theorem names where evaluation
   * reached it. A theorem it lacks was replayed from a reused node, and
   * a node is reused only when the values its theorems name are the same
   * (their proofs' variables are in its co-context). */
  let check_theorems =
      (
        ~statics: ProofStatics.t,
        ~prev: IncrEval.t('state),
        ~inputs: Id.Map.t(IncrEval.CheckedProofs.input),
        ~elaborated: Exp.t,
        theorems,
      )
      : (ProofMap.t, Id.Map.t(IncrEval.checked_proof)) => {
    let check = ((proof_map, verdicts, checks), (id, _, env, _)) =>
      switch (Exp.find_by_id(id, elaborated)) {
      | Some({term: Theorem(p, statement, proof, _), _} as theorem) =>
        let namespace =
          statics.namespace(id)
          |> Option.value(~default=ProofStatics.empty_namespace);
        let verdicts_in_scope =
          List.filter_map(
            ~f=
              (entry: Ctx.theorem_entry) =>
                List.Assoc.find(verdicts, entry.id, ~equal=Id.equal)
                |> Option.map(~f=v => (entry.id, v)),
            namespace.theorems,
          );
        let input = Id.Map.find(inputs, id);
        let key =
          IncrEval.CheckedProofs.key(
            ~namespace,
            ~verdicts=verdicts_in_scope,
            theorem,
          );
        let checked =
          switch (IncrEval.CheckedProofs.find(~prev, ~input, id, key)) {
          | Some(proof_map) => proof_map
          | None =>
            let scope = TheoremNamespace.scope(~env, ~verdicts, namespace);
            check_theorem(~statics, ~scope, ~statement, proof);
          };
        let checks =
          switch (
            IncrEval.CheckedProofs.entry(~prev, ~input, id, key, checked)
          ) {
          | Some(entry) => Id.Map.set(checks, ~key=id, ~data=entry)
          | None => checks
          };
        let verdict: SemanticCtx.verdict =
          switch (ProofMap.full_status_of_proof(checked, proof)) {
          | Proven => Proven
          | ProvenModulo(_)
          | Incomplete => Unfinished
          };
        (
          ProofMap.union(proof_map, checked),
          [(Hyp.rep_id(p), verdict), ...verdicts],
          checks,
        );
      /* Recorded with the theorems, in the order evaluation reached it.
       * An explore has no statement, so no verdict. */
      | Some({term: Explore(e, proof), _} as explore) =>
        let namespace =
          statics.namespace(id)
          |> Option.value(~default=ProofStatics.empty_namespace);
        let verdicts_in_scope =
          List.filter_map(
            ~f=
              (entry: Ctx.theorem_entry) =>
                List.Assoc.find(verdicts, entry.id, ~equal=Id.equal)
                |> Option.map(~f=v => (entry.id, v)),
            namespace.theorems,
          );
        let input = Id.Map.find(inputs, id);
        let key =
          IncrEval.CheckedProofs.key(
            ~namespace,
            ~verdicts=verdicts_in_scope,
            explore,
          );
        let checked =
          switch (IncrEval.CheckedProofs.find(~prev, ~input, id, key)) {
          | Some(proof_map) => proof_map
          | None =>
            let scope = TheoremNamespace.scope(~env, ~verdicts, namespace);
            check_explore(~statics, ~scope, ~env, e, proof);
          };
        let checks =
          switch (
            IncrEval.CheckedProofs.entry(~prev, ~input, id, key, checked)
          ) {
          | Some(entry) => Id.Map.set(checks, ~key=id, ~data=entry)
          | None => checks
          };
        (ProofMap.union(proof_map, checked), verdicts, checks);
      | _ => (proof_map, verdicts, checks)
      };
    let (proof_map, _, checks) =
      List.fold_left(
        ~f=check,
        ~init=(ProofMap.empty, [], Id.Map.empty),
        List.rev(theorems),
      );
    (proof_map, checks);
  };
};

let rec evaluate =
        // Constants
        (
          ~prev: EvaluatorState.incr_eval=IncrEval.empty,
          ~track_reuse: bool,
          ~reused_ids: Id.Map.t(unit),
          ~eval_info: EvalInfo.t,
          // Call Stack
          ~in_closure=?,
          ~call_stack: CallStack.t,
          ~delegations: list(delegation),
          // Inputs
          ~reuse_map: IncrEval.reuse_map,
          env,
          exp: DHExp.t,
          // Outputs
          ~parent_state: ref(EvaluatorState.t),
          ~outbox: option(ref(IncrEval.outbox(EvaluatorState.t))),
          /* What evaluation found where it reached each theorem, for
           * reusing the theorem's check (`Proofs.check_theorems`). */
          ~theorem_inputs: ref(Id.Map.t(IncrEval.CheckedProofs.input)),
          ~current_top_id: option(Id.t),
        )
        : Trampoline.t(DHExp.t) => {
  /* NOTE: This trampoline looks like it only returns an expression, but
   * it also mutates the parent_state and outbox references while it's
   * running. */

  let evaluate =
    evaluate(
      ~prev,
      ~track_reuse,
      ~reused_ids,
      ~eval_info,
      ~outbox,
      ~theorem_inputs,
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
  /* What a theorem's check depends on in the env, for reusing it once
   * evaluation is done (`Proofs.check_theorems`). */
  switch (exp.term) {
  | Theorem(_)
  | Explore(_) =>
    theorem_inputs :=
      Id.Map.set(
        theorem_inputs^,
        ~key=expr_id,
        ~data=
          IncrEval.caches_here(call_stack)
            ? IncrEval.CheckedProofs.reached(reuse_map, exp) : InCall,
      )
  | _ => ()
  };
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
    if (List.is_empty(call_stack)
        && EvalInfo.is_program_node(expr_id, eval_info)) {
      Some(expr_id);
    } else if (List.is_empty(call_stack)) {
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
      EvaluatorState.update(eval_info, state^, call_stack, env, exp, effects);

    state := new_state;
    update_outbox_current(state^);

    /* No incremental cache inside a call (IncrEval.caches_here), so
     * nothing downstream consumes the map there: skip the update. */
    let body_reuse_map =
      if (!track_reuse || !IncrEval.caches_here(call_stack)) {
        reuse_map;
      } else {
        ReusePass.update_reuse_map_after_effects(
          ~rhs_reused=source_id => Id.Map.mem(reused_ids, source_id),
          ~reuse_map,
          effects,
        );
      };

    Trampoline.return((is_finished, call_stack, body_reuse_map, kind, next));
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
    let.trampoline (is_finished, call_stack, body_reuse_map, kind, next) =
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
        | Some(Administrative({may_delegate: true}))
            when Id.Map.mem(eval_info.targets, DHExp.rep_id(exp)) => [
            (DHExp.rep_id(exp), call_stack),
            ...delegations,
          ]
        | _ => delegations
        };
      Trampoline.Next(
        () =>
          evaluate(
            ~reuse_map=body_reuse_map,
            ~in_closure?,
            ~call_stack,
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
        when !continues_delegation(expr_id, call_stack, delegations) =>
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
    if (!IncrEval.caches_here(call_stack)) {
      /* inside a call: reuse_check refuses and no entry is recorded, so
         the result passes straight through, with no bind. */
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
     replays; inside a call the caller's state is shared. */
  let eval_5_state_merge =
      (~call_stack: CallStack.t, ~delegations, ~state, ~expr_id, env, exp) =>
    if (IncrEval.caches_here(call_stack)) {
      let inner_state =
        ref(EvaluatorState.empty_at(parent_state^.step_count));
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

/* The statics to check proofs with: the full map when given, or else what
 * `eval_info` carries. None when neither has any, and proofs aren't
 * checked. */
let proof_statics =
    (~statics: Statics.Map.t, eval_info: EvalInfo.t): option(ProofStatics.t) =>
  Id.Map.is_empty(statics)
    ? EvalInfo.proof_statics(eval_info)
    : Some(ProofStatics.of_info_map(statics));

/* `completed`, with the proofs of the theorems evaluation reached checked,
 * in the order it reached them, and their checks cached. */
let completed_with_proofs =
    (
      ~proofs: option(ProofStatics.t),
      ~prev: EvaluatorState.incr_eval,
      ~inputs: Id.Map.t(IncrEval.CheckedProofs.input),
      elaborated: DHExp.t,
      state: EvaluatorState.t,
    )
    : EvaluatorState.t =>
  switch (proofs) {
  | None => completed(state)
  | Some(statics) =>
    let (proof_map, checks) =
      Proofs.check_theorems(
        ~statics,
        ~prev,
        ~inputs,
        ~elaborated,
        EvaluatorState.get_theorems(state),
      );
    let state = completed(EvaluatorState.merge_proof_map(state, proof_map));
    {
      ...state,
      incr_eval: {
        ...state.incr_eval,
        proofs: checks,
      },
    };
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
      /* the reuse pre-pass for THIS request, when the caller already ran
         it (the worker posts it as the reuse plan): the pass is a full
         walk of the program and was costing as much as the evaluation */
      ~reuse_stream: option(IncrEval.t(EvaluatorState.t))=None,
      ~outbox,
      d: DHExp.t,
    )
    : (
        ref(EvaluatorState.t),
        ref(Id.Map.t(IncrEval.CheckedProofs.input)),
        Trampoline.t(DHExp.t),
      ) => {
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
  let theorem_inputs = ref(Id.Map.empty);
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
              ReusePass.reuse_pass(~prev, ~eval_info, ~env, ~reuse_map, d)
            }
          ).
            entries,
          ~f=_ =>
          ()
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
      ~parent_state=state,
      ~outbox,
      ~theorem_inputs,
      ~current_top_id=None,
      env,
      d,
    );
  (state, theorem_inputs, result);
};

let evaluate_and_limit =
    (
      ~step_limit: int,
      ~prev: EvaluatorState.incr_eval=IncrEval.empty,
      ~eval_info: EvalInfo.t=EvalInfo.empty,
      ~statics: Statics.Map.t=Id.Map.empty,
      ~env,
      ~reuse_map: option(IncrEval.reuse_map)=?,
      ~outbox: option(ref(IncrEval.outbox(EvaluatorState.t)))=?,
      d: DHExp.t,
    )
    : limited_result => {
  let (state, theorem_inputs, result) =
    prepare_evaluation(~prev, ~eval_info, ~env, ~reuse_map, ~outbox, d);
  switch (
    Trampoline.Yielding.run_slice(
      ~step_budget=step_limit,
      result |> Trampoline.Yielding.start,
    )
  ) {
  | SliceDone(x, _) =>
    LimitedCompleted((
      finish(~env, x),
      completed_with_proofs(
        ~proofs=proof_statics(~statics, eval_info),
        ~prev,
        ~inputs=theorem_inputs^,
        d,
        state^,
      ),
    ))
  | SliceYielded(_) => StepLimitExceeded
  };
};

type yielding_evaluation = {
  env: Environment.t(Exp.t),
  prev: EvaluatorState.incr_eval,
  eval_info: EvalInfo.t,
  elaborated: DHExp.t,
  state: ref(EvaluatorState.t),
  theorem_inputs: ref(Id.Map.t(IncrEval.CheckedProofs.input)),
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
  let (state, theorem_inputs, result) =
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
    prev,
    eval_info,
    elaborated: d,
    state,
    theorem_inputs,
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
      completed_with_proofs(
        ~proofs=proof_statics(~statics=Id.Map.empty, evaluation.eval_info),
        ~prev=evaluation.prev,
        ~inputs=evaluation.theorem_inputs^,
        evaluation.elaborated,
        evaluation.state^,
      ),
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
  let (state, _, result) =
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
      ~statics: Statics.Map.t=Id.Map.empty,
      ~env,
      d: DHExp.t,
    )
    : (Exp.t, EvaluatorState.t) => {
  let (state, theorem_inputs, result) =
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
  (
    value,
    completed_with_proofs(
      ~proofs=proof_statics(~statics, eval_info),
      ~prev,
      ~inputs=theorem_inputs^,
      d,
      state^,
    ),
  );
};
