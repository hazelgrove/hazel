open Util;
open Calc.Syntax;
open Language;
open Poly;

/* The result box at the bottom of a cell. This is either the TestResutls
   kind where only a summary of test results is shown, or the EvalResults kind
   where users can choose whether they want to use a single-stepper or see the
   result of full evaluation. */

/* This file follows conventions in [docs/ui-architecture.md] */

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type display =
    | Evaluation(Calc.saved(option((Exp.t, CodeSelectable.Model.t))))
    | Stepper(StepperView.Model.t);

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type settled = {
    outcome: Util.Result.t(Exp.t, ProgramResult.error),
    targets: Sample.targets,
    probes: Sample.Map.t,
    stopped_early: bool,
    /* The program has changed since: its samples can still be shown, but
       not together with an expression of the present program. */
    outdated: bool,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    cached_settings: Calc.saved(CoreSettings.t),
    elab: Calc.saved(Exp.t),
    cached_targets: Calc.saved(Sample.targets), /* Input targets for cache invalidation */
    result: Calc.t(ProgramResult.t(ProgramResult.inner)),
    dynamics: Calc.saved(option(Dynamics.t)),
    /* The cache that the last finished evaluation left. */
    incr_eval: Calc.saved(EvaluatorState.incr_eval),
    streaming_outbox: Calc.saved(option(IncrEval.outbox(EvaluatorState.t))),
    streaming_state: Calc.saved(option(EvaluatorState.t)),
    pending_eval_ids: EvalWorklist.t,
    /* The request still owed to this cell, including in undo history. */
    asked: option(int),
    settled: option(settled),
    display,
    theorems: Theorems.Model.t,
    probe_steps: option(ProbeSteps.t),
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    stepper: option(StepperView.Model.persistent),
    theorems: Theorems.Model.persistent,
  };

  let init = {
    cached_settings: Calc.Pending,
    elab: Calc.Pending,
    cached_targets: Calc.Pending,
    result: Calc.NewValue(ProgramResult.awaiting_worker_ack),
    dynamics: Calc.Pending,
    incr_eval: Calc.Pending,
    streaming_outbox: Calc.Pending,
    streaming_state: Calc.Pending,
    pending_eval_ids: Id.Map.empty,
    asked: None,
    settled: None,
    display: Evaluation(Calc.Pending),
    theorems: Theorems.Model.init,
    probe_steps: None,
  };

  let has_samples = (id: Id.t, probes: Sample.Map.t): bool =>
    switch (Id.Map.find(probes, id)) {
    | Some([_, ..._]) => true
    | _ => false
    };

  /* a finished run replaces the last one; a pending one keeps it */
  let settle =
      (
        settled: option(settled),
        r: ProgramResult.t(ProgramResult.inner),
        ~last_expression,
        ~targets: Sample.targets,
        probes: Sample.Map.t,
      )
      : option(settled) =>
    switch (r) {
    | ResultOk({ result, state }) =>
      /* A stuck binding may itself be the last expression's value.
         An unprobed run also records the sites it reached in place,
         including those it reused from an earlier run. */
      let stopped_early =
        Option.is_some(Exp.value_rest(result))
        && Option.exists(last_expression, ~f=id =>
             !has_samples(id, probes)
             && !Id.Map.mem(state.incr_eval.entries, id)
           );
      Some({
        outcome: Ok(result),
        stopped_early,
        outdated: false,
        targets,
        probes,
      });
    | ResultFail(err) =>
      Some({
        outcome: Error(err),
        stopped_early: false,
        outdated: false,
        targets,
        probes,
      })
    | ResultPending(_) => settled
    };

  let persist = (model: t): persistent => {
    stepper:
      switch (model.display) {
      | Stepper(stepper) => Some(StepperView.Model.persist(stepper))
      | _ => None
      },
    theorems: Theorems.Model.persist(model.theorems),
  };

  let unpersist = (p: persistent): t => {
    let theorems = Theorems.Model.unpersist(p.theorems);
    switch (p.stepper) {
    | Some(stepper) => {
        ...init,
        display: Stepper(StepperView.Model.unpersist(stepper)),
        theorems,
      }
    | None => {
        ...init,
        theorems,
      }
    };
  };

  let probe_results = (model: t): option(Sample.Map.t) =>
    model.dynamics
    |> Calc.get_saved(None)
    |> Option.map(~f=(d: Dynamics.t) => d.probe_map);

  let test_results = (model: t): option(TestResults.t) =>
    model.dynamics
    |> Calc.get_saved(None)
    |> Option.map(~f=(d: Dynamics.t) => d.test_results);

  /* Saved dynamics can describe the previous edit while a request is
     pending or after a timeout. Only the current result or stream owns errors. */
  let runtime_errors = (model: t): Id.Map.t(InvalidOperationError.t) =>
    switch (Calc.get_value(model.result)) {
    | ResultOk({ state, _ }) => EvaluatorState.get_errors(state)
    | ResultPending(Evaluating) =>
      Option.value_map(
        Calc.get_saved(None, model.streaming_state),
        ~default=Id.Map.empty,
        ~f=EvaluatorState.get_errors,
      )
    | ResultPending(AwaitingWorkerAck)
    | ResultFail(_) => Id.Map.empty
    };

  let dynamics = (model: t): Dynamics.Map.t =>
    probe_results(model) |> Option.value(~default=Sample.Map.empty);

  /* An incomplete stream has no evidence about a missing site yet.
     Keep the last value and the sample being opened until each arrives. */
  let keep_sample = (settled: option(settled), site, probes) =>
    switch (site, settled) {
    | (Some(id), Some(last))
        when !has_samples(id, probes) && has_samples(id, last.probes) =>
      Id.Map.set(probes, ~key=id, ~data=Id.Map.find_exn(last.probes, id))
    | _ => probes
    };

  /* Those of the samples shown at a site that belong to the present program.
     While it runs, a site can show what the last run, or one that was
     given up, left there. */
  let present_samples =
      (
        ~settled: option(settled),
        ~streaming: bool,
        result: ProgramResult.t(ProgramResult.inner),
        probes: Sample.Map.t,
        site: Id.t,
      )
      : option(list(Sample.t)) => {
    let samples = Id.Map.find(probes, site);
    switch (result, settled) {
    | (ResultOk(_), _) => samples
    | (ResultFail(_), _) => None
    | (ResultPending(_), Some(last))
        when
          Option.equal(phys_equal, samples, Id.Map.find(last.probes, site)) =>
      last.outdated ? None : samples
    | (ResultPending(_), _) => streaming ? samples : None
    };
  };

  /* a finished run that never reached the program's last line: the ⇓
     probe ([tail]) got no value, so its drawer shows how far the program
     got instead (a stuck expression, or the error) */
  type stop =
    | Stuck(Exp.t)
    | Failed(ProgramResult.error);

  /* as of the last finished run, until this one gets a value there. That run
     looked for no value at a last line that is new since, or whose drawer
     was off. */
  let stopped = (~tail: option(Id.t), model: t): option(stop) =>
    switch (tail, model.settled) {
    | (Some(id), Some(s))
        when
          Id.Map.mem(s.targets, id)
          && !has_samples(id, s.probes)
          && !
               has_samples(
                 id,
                 probe_results(model)
                 |> Option.value(~default=Sample.Map.empty),
               ) =>
      switch (s.outcome) {
      | Error(err) => Some(Failed(err))
      | Ok(exp) => s.stopped_early ? Some(Stuck(exp)) : None
      }
    | _ => None
    };

  /* What a cell shows of its result. The view draws this and the cursor
     inspector asks it, so the inspector says nothing of what is not on screen. */
  type shown =
    | Nothing /* evaluation is off: nor a stepper or theorems */
    | Message(ProgramResult.error) /* in place of the result editor */
    | Editor(option(ProgramResult.pending_phase)); /* [Some] while running */

  let shown =
      (~dynamics: bool, result: ProgramResult.t(ProgramResult.inner)): shown =>
    switch (result) {
    | _ when !dynamics => Nothing
    | ResultFail(err) => Message(err)
    | ResultPending(phase) => Editor(Some(phase))
    | ResultOk(_) => Editor(None)
    };

  let current = (model: t) => {
    let dynamics =
      switch (model.cached_settings) {
      | Calculated(settings) => Language.CoreSettings.evaluating(settings)
      | Pending => true
      };
    shown(~dynamics, Calc.get_value(model.result));
  };

  let eval_is_pending = (model: t): bool =>
    switch (current(model)) {
    | Editor(Some(_)) => true
    | Editor(None)
    | Nothing
    | Message(_) => false
    };

  /* The entries of the current evaluation so far, or of the last one if it
     has finished, with what it reused, for the frozen debug tint. */
  let latest_incr_eval = (model: t): EvaluatorState.incr_eval =>
    eval_is_pending(model)
      ? model.streaming_outbox
        |> Calc.get_saved(None)
        |> Option.value_map(~default=IncrEval.empty, ~f=outbox =>
             outbox.IncrEval.completed
           )
      : model.incr_eval |> Calc.get_saved(IncrEval.empty);

  /* Viewport tracking follows the worklist itself. Finishing a run or
     switching evaluation off already empties it. */
  let pending_eval_ids = (model: t): EvalWorklist.t => model.pending_eval_ids;

  /* An answer can come to a state that did not ask for it: the page has gone
     back to an earlier state meanwhile (undo), or on to a later one. */
  let takes_answer = (request_id: int, model: t): bool =>
    Option.equal(Int.equal, Some(request_id), model.asked);

  /* A deferred edit revoked its run, or undo brought back a state waiting
     on a cancelled one. The checked program can be unchanged in both cases. */
  let must_ask_again = (model: t): bool =>
    eval_is_pending(model)
    && Option.value_map(
         model.asked,
         ~default=true,
         ~f=WorkerClient.is_abandoned,
       );

  let get_elaboration = (model: t): option(Exp.t) =>
    model.elab |> Calc.get_saved_opt;

  /* Drop derived evaluation caches (result, probe samples, elaboration,
     incremental state, evaluation display, theorem eval contexts, and what the
     steps of a stepper derive) while keeping user-authored state (an open
     stepper or theorem proofs) and the test results: a page shows those of
     slides it does not recalculate (the check marks on finished tutorial
     lessons). Proofs keep the settings they were calculated with, or their
     steps would all count as changed. Cells with none of these return [init]
     directly. */
  let drop_results = (model: t): t => {
    let init =
      switch (test_results(model)) {
      | Some({ test_map: [_, ..._], _ } as test_results) => {
          ...init,
          dynamics:
            Calc.Calculated(
              Some(
                Dynamics.{
                  probe_map: Sample.Map.empty,
                  test_results,
                  theorems: [],
                },
              ),
            ),
        }
      | Some({ test_map: [], _ })
      | None => init
      };
    let theorems =
      Id.Map.is_empty(model.theorems.thm_map)
        ? Theorems.Model.init
        : {
          thm_map:
            Id.Map.map(
              model.theorems.thm_map, ~f=(thm: Theorems.Model.theorem) =>
              {
                ...thm,
                ctx: Calc.Pending,
                env: Calc.Pending,
                sem_ctx: Calc.Pending,
                goal_exp: Calc.Pending,
                stepper_view: StepperView.Model.drop_caches(thm.stepper_view),
              }
            ),
          thms: Calc.Pending,
        };
    /* A probe stepper also owns selections. Drop the sampled environment
       and derived values while keeping the steps and the selected text. */
    let init =
      switch (model.probe_steps) {
      | None => init
      | Some(ps) => {
          ...init,
          cached_settings: model.cached_settings,
          probe_steps:
            Some({
              ...ps,
              exp: None,
              source: None,
              dirty: true,
              stepper: StepperView.Model.drop_caches(ps.stepper),
            }),
        }
      };
    switch (model.display) {
    | Evaluation(_) when phys_equal(theorems, Theorems.Model.init) => init
    | Evaluation(_) => {
        ...init,
        cached_settings: model.cached_settings,
        theorems,
      }
    | Stepper(stepper) => {
        ...init,
        cached_settings: model.cached_settings,
        display: Stepper(StepperView.Model.drop_caches(stepper)),
        theorems,
      }
    };
  };

  /* For a copy that is put aside while the page goes on: the page's next
     request takes the place of the one this waits for, so calculate has to
     ask again. While statics are deferred, even a finished result belongs
     to the previous edit. Refresh the targets on restore even if the new
     elaboration and capture ids compare equal. */
  let ask_again = (~statics: Haz3lcore.CachedStatics.t, model: t): t =>
    Option.is_some(statics.catch_up) || eval_is_pending(model)
      ? {
        ...model,
        cached_targets: Calc.Pending,
      }
      : model;

  /* The evaluated value, however the model came to hold it. `UpdateResult`
     announces a FRESH evaluation, which is the right signal for work that
     should happen once per evaluation; anything that has to track the value
     itself must read it here instead, because a model restored by undo
     carries a result no `UpdateResult` will ever be sent for. */
  let get_value = (model: t): option(Exp.t) =>
    switch (Calc.get_value(model.result)) {
    | ProgramResult.ResultOk({ result, _ }) => Some(result)
    | ProgramResult.ResultFail(_)
    | ProgramResult.ResultPending(_) => None
    };
};

module Update = {
  open Updated;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | ToggleStepper
    | StepperAction(StepperView.Update.t)
    | ProbeStepperAction(StepperView.Update.t)
    | EvalEditorAction(CodeSelectable.Update.t)
    | UpdateResult(ProgramResult.t(ProgramResult.inner))
    /* The worker has taken the request. */
    | StartStreamingEval
    | MergeStreamingEval(IncrEval.outbox(EvaluatorState.t))
    | Answer(int, t)
    | TheoremsAction(Theorems.Update.t);

  /* Whether a cell the user can't edit still takes this action: evaluation
     results arrive as these whether or not the cell is editable. Exhaustive on
     purpose, so a new action has to be classified here. */
  let rec applies_to_read_only = (action: t): bool =>
    switch (action) {
    | Answer(_, a) => applies_to_read_only(a)
    | UpdateResult(_)
    | StartStreamingEval
    | MergeStreamingEval(_) => true
    | ToggleStepper
    | StepperAction(_)
    | ProbeStepperAction(_)
    | EvalEditorAction(_)
    | TheoremsAction(_) => false
    };

  // Update is meant to make minimal changes to the model, and calculate will do the rest.
  let rec update = (~settings, action, model: Model.t): Updated.t(Model.t) => {
    switch (action, model) {
    /* The worker checks its request on receipt. The scheduled action
       can reach another program or slide by the time it runs. */
    | (Answer(id, a), _) =>
      Model.takes_answer(id, model) && Model.eval_is_pending(model)
        ? update(~settings, a, model) : Updated.return_quiet(model)
    | (ToggleStepper, { display: Stepper(_), _ }) =>
      {
        ...model,
        display: Evaluation(Calc.Pending),
      }
      |> Updated.return
    | (ToggleStepper, { display: Evaluation(_), _ }) =>
      {
        ...model,
        display: Stepper(StepperView.Model.init),
      }
      |> Updated.return
    | (StepperAction(a), { display: Stepper(stepper), _ }) =>
      let* stepper = StepperView.Update.update(~settings, a, stepper);
      {
        ...model,
        display: Stepper(stepper),
      };
    | (StepperAction(_), _) => model |> Updated.raise_invalid_action
    | (ProbeStepperAction(a), { probe_steps: Some(ps), _ }) =>
      let* ps = ProbeSteps.update(~settings, a, ps);
      {
        ...model,
        probe_steps: Some(ps),
      };
    | (ProbeStepperAction(_), _) => model |> Updated.raise_invalid_action
    | (
        EvalEditorAction(a),
        { display: Evaluation(Calculated(Some((exp, editor)))), _ },
      ) =>
      let* editor = CodeSelectable.Update.update(~settings, a, editor);
      {
        ...model,
        display: Evaluation(Calculated(Some((exp, editor)))),
      };
    | (EvalEditorAction(_), _) => model |> Updated.raise_invalid_action
    | (TheoremsAction(action), _) =>
      let* theorems =
        Theorems.Update.update(~settings, action, model.theorems);
      {
        ...model,
        theorems,
      };
    /* No evaluation is under way for a program that is nested too deeply, so
       this is the answer for the one before it. */
    | (
        UpdateResult(_) | StartStreamingEval | MergeStreamingEval(_),
        {
          result:
            NewValue(ResultFail(NestedTooDeeply(_))) |
            OldValue(ResultFail(NestedTooDeeply(_))),
          _,
        },
      ) =>
      model |> Updated.return_quiet
    | (UpdateResult(result), _) =>
      let (asked, pending_eval_ids) =
        switch (result) {
        | ProgramResult.ResultPending(_) => (
            model.asked,
            model.pending_eval_ids,
          )
        | ProgramResult.ResultOk(_)
        | ProgramResult.ResultFail(_) => (None, Id.Map.empty)
        };
      {
        ...model,
        result: Calc.NewValue(result),
        asked,
        pending_eval_ids,
      }
      |> Updated.return_quiet;
    /* A slice can reach the page first. Start the stream only once so
       a delayed or repeated acknowledgement cannot erase it. */
    | (StartStreamingEval, _)
        when Calc.get_value(model.result) != ProgramResult.awaiting_worker_ack =>
      Updated.return_quiet(model)
    | (StartStreamingEval, _) =>
      /* An acknowledgement changes progress only. AwaitingWorkerAck has
         already cleared the old stream. Keep the last samples and tests
         until this run actually sends something. */
      {
        ...model,
        result: Calc.NewValue(ProgramResult.evaluating),
      }
      |> Updated.return_quiet
    | (MergeStreamingEval(stream), _) =>
      let current =
        model.streaming_outbox
        |> Calc.get_saved(None)
        |> Option.value(~default=IncrEval.empty_outbox);
      {
        ...model,
        result: Calc.NewValue(ProgramResult.evaluating),
        streaming_outbox:
          Calc.Calculated(Some(IncrEval.merge_outbox(stream, current))),
        streaming_state: Calc.Pending,
        pending_eval_ids:
          EvalWorklist.remove_streamed_ids(
            ~finished=current,
            stream,
            model.pending_eval_ids,
          ),
      }
      |> Updated.return_quiet;
    };
  };

  let same_program = Equality.for_evaluation(~remember=false, ()).exp;

  let calculate =
      (
        ~settings: CoreSettings.t,
        ~queue_worker: option(WorkerServer.Request.value => int),
        ~result_row=true,
        ~last_expression=None,
        ~tail=None,
        ~stepping=None,
        ~is_edited: bool,
        statics: Haz3lcore.CachedStatics.t,
        {
          cached_settings,
          elab,
          cached_targets,
          result,
          dynamics,
          incr_eval,
          streaming_outbox,
          streaming_state,
          pending_eval_ids,
          asked,
          settled,
          probe_steps,
          display,
          theorems,
        } as model: Model.t,
      ) => {
    // Check whether settings / elab / targets have changed
    let settings =
      cached_settings
      |> Calc.set(settings, ~eq=CoreSettings.eq_ignoring_stepper_modals);
    /* During the typing debounce, the old elaboration is still here. No
       reply for it belongs to the editor now, even before the next request. */
    let checked = Option.is_none(statics.catch_up);
    let reask =
      checked
      && CoreSettings.evaluating(Calc.get_value(settings))
      && Model.must_ask_again(model);
    let elab =
      Calc.set(~eq=same_program, statics.elaborated, elab)
      |> (reask ? Calc.make_new : Fn.id);
    let settled =
      Calc.is_new(elab)
        ? Option.map(settled, ~f=(s: Model.settled) =>
            {
              ...s,
              outdated: true,
            }
          )
        : settled;
    let targets =
      Calc.set(
        ~eq=Sample.equal_targets,
        ProbeSteps.targets(stepping, statics.targets),
        cached_targets,
      );

    /* Previous incremental map, if the last evaluation produced one. Pull
     * from the saved field so it survives intermediate pending states
     * (during which `result` itself is ResultPending). What an evaluation
     * that an edit cut short has sent is not added: entries hold for each
     * other only when one evaluation made or reused them all. */
    let prev_incr =
      Calc.get_value(settings).incremental_eval
        ? Calc.get_saved(IncrEval.empty, incr_eval) : IncrEval.empty;
    /* Project statics to the serializable slice the incremental evaluator
     * needs. The raw info_map can't cross postMessage because LivelitCtx
     * entries contain OCaml closures. Lazy so unchanged updates skip
     * going through the info map. */
    let eval_info_map =
      lazy(
        EvalInfo.of_info_map(
          ~targets=Calc.get_value(targets),
          ~probe_all=CoreSettings.probing_all(Calc.get_value(settings)),
          statics.info_map,
        )
      );
    let asked = ref(checked ? asked : None);
    let result =
      result
      |> {
        let.calc_t elab = elab
        // TODO[Matt]: We could make this more fine-grained, we only care about one setting
        and.calc settings = settings
        and.calc _ = targets;
        switch (queue_worker) {
        | _ when !checked || !Language.CoreSettings.evaluating(settings) =>
          asked := None;
          ProgramResult.awaiting_worker_ack;
        | _ when Haz3lcore.CachedStatics.is_too_deep(statics) =>
          asked := None;
          ProgramResult.ResultFail(NestedTooDeeply(Checking));
        // Using the webworker:
        | Some(queue_worker) =>
          asked :=
            Some(
              queue_worker({
                expr: elab,
                eval_info_map: Lazy.force(eval_info_map),
                prev: prev_incr,
              }),
            );
          ProgramResult.awaiting_worker_ack;
        // Using the main thread:
        | None =>
          asked := None;
          switch (
            WorkerServer.evaluate_sync({
              expr: elab,
              eval_info_map: Lazy.force(eval_info_map),
              prev: prev_incr,
            })
          ) {
          | Ok((exp, state)) =>
            ProgramResult.ResultOk(
              ProgramResult.{
                result: exp,
                state,
              },
            )
          | Error(e) => ProgramResult.ResultFail(e)
          };
        };
      };

    /* Before the first batch, the saved dynamics still belong to the
       previous program. A timeout cannot make them current. */
    let received = Option.is_some(Calc.get_saved(None, streaming_state));
    let streaming_outbox =
      streaming_outbox
      |> {
        let.calc result = result;
        switch (result) {
        | ProgramResult.ResultPending(Evaluating) =>
          streaming_outbox |> Calc.get_saved(None)
        | ProgramResult.ResultPending(AwaitingWorkerAck)
        | ProgramResult.ResultFail(_)
        | ProgramResult.ResultOk(_) => None
        };
      };

    let pending_eval_ids =
      switch (result) {
      | NewValue(ProgramResult.ResultPending(AwaitingWorkerAck)) =>
        if (CoreSettings.evaluating(Calc.get_value(settings))) {
          switch (queue_worker) {
          | Some(_) => EvalWorklist.pending_ids(statics.info_map)
          | None => Id.Map.empty
          };
        } else {
          Id.Map.empty;
        }
      | NewValue(ProgramResult.ResultOk(_))
      | NewValue(ProgramResult.ResultFail(_)) => Id.Map.empty
      | NewValue(ProgramResult.ResultPending(Evaluating))
      | OldValue(ProgramResult.ResultPending(_)) => pending_eval_ids
      | OldValue(ProgramResult.ResultOk(_))
      | OldValue(ProgramResult.ResultFail(_)) => Id.Map.empty
      };

    let streaming_state =
      streaming_state
      |> {
        let.calc elab = elab
        and.calc streaming_outbox = streaming_outbox;
        Option.map(streaming_outbox, ~f=streaming_outbox =>
          StreamCollector.collect_stream_state(streaming_outbox, elab)
        );
      };

    // Turn state into dynamics map
    let dynamics_of_state = (state: EvaluatorState.t) =>
      Dynamics.{
        probe_map: EvaluatorState.finalized_probes(state),
        test_results:
          state |> EvaluatorState.get_tests |> TestResults.mk_results,
        /* The worker records calls newest first. A source theorem has
           one proof, in the first call's environment. Choose it before
           computing either the list of proofs or any of their steps. */
        theorems:
          EvaluatorState.get_theorems(state)
          |> List.rev
          |> List.stable_dedup(~compare=((a, _, _, _), (b, _, _, _)) =>
               Id.compare(a, b)
             ),
      };
    let dynamics =
      dynamics
      |> {
        let.calc result = result
        and.calc streaming_state = streaming_state;
        switch (result, streaming_state) {
        | (ProgramResult.ResultPending(_), Some(state)) =>
          let partial = dynamics_of_state(state);
          /* Only a finished run replaces the proof drawers and count.
             The page filters out theorems that have lost their line. */
          let theorems =
            result_row
              ? partial.theorems
              : Calc.get_saved(None, dynamics)
                |> Option.value_map(~default=[], ~f=(d: Dynamics.t) =>
                     d.theorems
                   );
          let probe_map =
            partial.probe_map
            |> Model.keep_sample(settled, tail)
            |> Model.keep_sample(
                 settled,
                 Option.map(stepping, ~f=s => s.probe_id),
               );
          Some({
            ...partial,
            theorems,
            probe_map,
          });
        /* A failure finishes the run. No old sample or proof may
           displace the error in a drawer. */
        | (ProgramResult.ResultFail(_), _) when !result_row => None
        | (ProgramResult.ResultFail(NestedTooDeeply(_)), _) => None
        | (ProgramResult.ResultPending(_), None) =>
          CoreSettings.evaluating(Calc.get_value(settings))
            ? dynamics |> Calc.get_saved(None) : None
        | (ProgramResult.ResultFail(_), _) =>
          received ? Calc.get_saved(None, dynamics) : None
        | (ProgramResult.ResultOk({ state, _ }), _) =>
          Some(dynamics_of_state(state))
        };
      };

    let incr_eval =
      incr_eval
      |> {
        let.calc result = result;
        switch (result) {
        | ProgramResult.ResultPending(_) =>
          incr_eval |> Calc.get_saved(IncrEval.empty)
        | ProgramResult.ResultFail(_) => IncrEval.empty
        | ProgramResult.ResultOk({ state, _ }) => state.incr_eval
        };
      };

    // Calculate the display
    let display =
      switch (display) {
      /* A slide needs neither a second editor for its value nor a
         whole-program stepper restored from an earlier session. */
      | _ when !result_row => Model.Evaluation(Calc.Calculated(None))
      | Evaluation(ev_display) =>
        let ev_calc =
          ev_display
          |> {
            let.calc settings = settings
            and.calc result = result;
            switch (result) {
            | ResultOk({ result: exp, _ }) =>
              /* Evaluation always produces an Exp-sorted value (Drv-sorted
                 subterms only appear wrapped in DrvQuote, which is itself Exp),
                 so the result editor is rooted at Exp. */
              let ctx =
                Haz3lcore.ExpToSegment.result_context(
                  statics.term,
                  statics.info_map,
                );
              Some((
                exp,
                exp
                |> CodeSelectable.Model.mk_from_exp(
                     ~ctx,
                     ~settings,
                     ~root=Exp,
                   ),
              ));
            | ResultFail(NestedTooDeeply(_)) => None
            | ResultFail(_)
            | ResultPending(_) =>
              ev_display |> Calc.get_saved_opt |> Option.join
            };
          };
        let result_changed = Calc.is_new(ev_calc);
        ev_calc
        |> Calc.make_new  // TODO[Matt]: Could eventually replace this by keeping track of whether the editor selection has changed
        |> Calc.map_if_new(
             Option.map(~f=((exp, editor)) =>
               (
                 exp,
                 CodeSelectable.Update.calculate(
                   ~settings=settings |> Calc.get_value,
                   ~is_dynamic_term=true,
                   ~stitch=_ => exp,
                   ~dynamics=Dynamics.Map.empty,
                   ~is_edited=is_edited || result_changed,
                   editor,
                 ),
               )
             ),
           )
        |> Calc.save
        |> (x => Model.Evaluation(x));
      /* Keep the chosen display for the next edit. The placeholder for
         failed checking has no steps. */
      | Stepper(_) when Haz3lcore.CachedStatics.is_too_deep(statics) => display
      | Stepper(stepper) =>
        Model.Stepper(
          StepperView.Update.calculate(
            ~settings,
            ~ctx=OldValue(ProbeSteps.ctx),
            elab,
            stepper,
          ),
        )
      };

    // HACK[Matt]: say that statics is updated iff dynamics is updated
    let statics: Calc.t('a) =
      switch (dynamics) {
      | NewValue(_) => NewValue(statics)
      | OldValue(_) => OldValue(statics)
      };

    let theorems =
      CoreSettings.evaluating(Calc.get_value(settings))
        ? theorems
          |> Theorems.Update.calculate(~settings, ~statics, ~dynamics)
        : theorems;

    let probes =
      Calc.get_value(dynamics)
      |> Option.value_map(~default=Sample.Map.empty, ~f=(d: Dynamics.t) =>
           d.probe_map
         );
    /* only a new result of the program settles (not of the stand-in
       elaboration a load can briefly run) */
    let settled' =
      switch (result) {
      | NewValue(r)
          when !Haz3lcore.CachedStatics.is_placeholder(Calc.get_value(elab)) =>
        Model.settle(
          settled,
          r,
          ~last_expression,
          ~targets=Calc.get_value(targets),
          probes,
        )
      | NewValue(_)
      | OldValue(_) => settled
      };
    let present_samples =
      Model.present_samples(
        ~settled=settled',
        ~streaming=Option.is_some(Calc.get_value(streaming_state)),
        Calc.get_value(result),
        probes,
      );
    (
      {
        cached_settings: settings |> Calc.save,
        elab: elab |> Calc.save,
        cached_targets: targets |> Calc.save,
        result: result |> Calc.make_old,
        dynamics: dynamics |> Calc.save,
        incr_eval: incr_eval |> Calc.save,
        streaming_outbox: streaming_outbox |> Calc.save,
        streaming_state: streaming_state |> Calc.save,
        pending_eval_ids,
        asked: asked^,
        settled: settled',
        probe_steps:
          ProbeSteps.calculate(
            ~settings,
            ~info_map=Calc.get_value(statics).info_map,
            ~samples=present_samples,
            ~pending=
              switch (Calc.get_value(result)) {
              | ResultPending(_) => true
              | ResultOk(_)
              | ResultFail(_) => false
              },
            ~stepping,
            probe_steps,
          ),
        display,
        theorems,
      }: Model.t
    );
  };

  /* Preparing the request or displaying the answer can exhaust the
     stack here as well as in the worker. Keep the keys so the same
     program is not retried on every update, and drop the stream. */
  let calculate =
      (
        ~settings,
        ~queue_worker,
        ~result_row=?,
        ~last_expression=?,
        ~tail=?,
        ~stepping=?,
        ~is_edited,
        statics: Haz3lcore.CachedStatics.t,
        model: Model.t,
      )
      : Model.t =>
    try(
      calculate(
        ~settings,
        ~queue_worker,
        ~result_row?,
        ~last_expression?,
        ~tail?,
        ~stepping?,
        ~is_edited,
        statics,
        model,
      )
    ) {
    | Stack_overflow => {
        ...Model.init,
        theorems: model.theorems,
        cached_settings: Calculated(settings),
        cached_targets: Calculated(statics.targets),
        elab: Calculated(statics.elaborated),
        display: Evaluation(Calculated(None)),
        result: OldValue(ResultFail(NestedTooDeeply(Evaluation))),
      }
    };
};

module Selection = {
  open Cursor;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Evaluation(CodeSelectable.Selection.t)
    | Stepper(StepperView.Focus.t)
    | ProbeSteps(Language.Sample.span_ref, StepperView.Focus.t)
    | Theorems(Theorems.Focus.t);

  let get_cursor_info =
      (~inject, ~selection: t, mr: Model.t): cursor(Update.t) => {
    let of_selection = () =>
      switch (selection, mr.display) {
      | (Evaluation(selection), Evaluation(Calculated(Some((_, editor))))) =>
        let+ ci =
          CodeSelectable.Selection.get_cursor_info(
            ~inject=x => inject(Update.EvalEditorAction(x)),
            ~selection,
            editor,
          );
        Update.EvalEditorAction(ci);
      | (Stepper(focus), Stepper(s)) =>
        let+ ci =
          StepperView.Focus.get_cursor_info(
            ~inject=x => inject(Update.StepperAction(x)),
            ~focus,
            s,
          );
        Update.StepperAction(ci);
      | (Evaluation(_), _) => Cursor.empty
      | (Stepper(_), _) => Cursor.empty
      | (ProbeSteps(span, focus), _) =>
        switch (mr.probe_steps) {
        | Some(ps) when Sample.equal_span_ref(span, ps.span) =>
          let+ ci =
            StepperView.Focus.get_cursor_info(
              ~inject=x => inject(Update.ProbeStepperAction(x)),
              ~focus,
              ps.stepper,
            );
          Update.ProbeStepperAction(ci);
        | _ => Cursor.empty
        }
      | (Theorems(focus), _) =>
        let+ ci =
          Theorems.Focus.get_cursor_info(
            ~inject=x => inject(Update.TheoremsAction(x)),
            ~focus,
            mr.theorems,
          );
        Update.TheoremsAction(ci);
      };
    switch (Model.current(mr), selection, mr.display) {
    | (Nothing, _, _)
    | (Message(NestedTooDeeply(Checking)), Stepper(_), Stepper(_))
    | (Message(_), Evaluation(_), Evaluation(_)) => Cursor.empty
    | (Message(_) | Editor(_), _, _) => of_selection()
    };
  };
};

module View = {
  open Virtual_dom.Vdom;
  open WebUtil.Node;

  type event =
    | MakeActive(Selection.t)
    | JumpTo(Id.t);

  let error_msg = (err: ProgramResult.error) =>
    switch (err) {
    | EvaulatorError(err) => EvaluatorError.show(err)
    | UnknownException(str) => str
    | NestedTooDeeply(stage) => ProgramResult.depth_message(stage)
    | Timeout =>
      Printf.sprintf(
        "Evaluation timed out after %d s",
        WorkerClient.eval_timeout_ms / 1000,
      )
    };

  let status_classes_of = (r: ProgramResult.t('a)) =>
    switch (r) {
    | ResultPending(AwaitingWorkerAck) => ["pending", "pending-ack"]
    | ResultPending(Evaluating) => ["pending", "pending-evaluating"]
    | ResultOk(_) => ["ok"]
    | ResultFail(_) => ["fail"]
    };

  /* A failed evaluation has no result to show: just its message, with
     neither the status block (spinner and ≡) nor the result editor. The
     result editor is only built (via [code_view]) when there is a result. */
  let result_bar =
      (
        ~code_view: unit => option(Node.t),
        result: ProgramResult.t(ProgramResult.inner),
      )
      : list(Node.t) => {
    let status_and_result = status => [
      div(
        ~attrs=[Attr.classes(["status", ...status_classes_of(result)])],
        [
          div(~attrs=[Attr.classes(["spinner"])], []),
          div(~attrs=[Attr.classes(["eq"])], [text("≡")]),
        ],
      ),
      div(
        ~attrs=[Attr.classes(["result", status])],
        Option.to_list(code_view()),
      ),
    ];
    /* [footer] has already ruled out evaluation being off. */
    switch (Model.shown(~dynamics=true, result)) {
    | Nothing => []
    | Message(err) => [
        div(
          ~attrs=[Attr.classes(["error-msg"])],
          [text(error_msg(err))],
        ),
      ]
    | Editor(Some(_)) => status_and_result("pending")
    | Editor(None) => status_and_result("ok")
    };
  };

  let live_eval =
      (
        ~globals: Globals.t,
        ~signal: event => Ui_effect.t(unit),
        ~inject: Update.t => Ui_effect.t(unit),
        ~selected,
        ~locked,
        result: ProgramResult.t(ProgramResult.inner),
        editor: option(('a, CodeSelectable.Model.t)),
      ) => {
    let editor = Option.map(~f=snd, editor);
    let code_view = () =>
      Option.map(
        ~f=
          (editor: CodeSelectable.Model.t) =>
            CodeSelectable.View.view(
              ~signal=
                fun
                | MakeActive => signal(MakeActive(Evaluation())),
              ~edit_mode=
                EditMode.Editable({
                  inject: a => inject(EvalEditorAction(a)),
                  escape: _ => Ui_effect.Ignore,
                  take_focus: _ => Ui_effect.Ignore,
                  focus: selected ? Some() : None,
                }),
              ~globals,
              /* a result, not a program cell */
              ~lines=false,
              ~dynamics=editor.dynamics,
              editor,
            ),
        editor,
      );
    Node.(
      div(
        ~attrs=[Attr.classes(["cell-item", "cell-result"])],
        result_bar(~code_view, result)
        @ (
          locked
            ? []
            : [
              Widgets.toggle(~tooltip="Show Stepper", "s", false, _ =>
                inject(ToggleStepper)
              ),
            ]
        ),
      )
    );
  };

  /* the ⇓ drawer when the program stopped before its last line: how far
     it got, marked as such */
  let stopped_view = (~globals: Globals.t, stop: Model.stop): Node.t =>
    div(
      ~attrs=[Attr.classes(["value-stopped", "program-value"])],
      [
        span(
          ~attrs=[
            Attr.classes(["value-stopped-label"]),
            Attr.title(
              "The program stopped before its last line: this is how far it got",
            ),
          ],
          [text("Stopped")],
        ),
        switch (stop) {
        | Stuck(exp) =>
          div(
            ~attrs=[Attr.classes(["value-stopped-code"])],
            [
              CodeViewable.view_any(
                ~globals,
                ~settings=
                  Haz3lcore.ExpToSegment.Settings.of_core(
                    ~inline=false,
                    ~fold_fn_bodies=`Text,
                    globals.settings.core,
                  ),
                Exp(exp),
              ),
            ],
          )
        | Failed(err) =>
          div(
            ~attrs=[Attr.classes(["value-stopped-error"])],
            [text(error_msg(err))],
          )
        },
      ],
    );

  /* the program's dynamics, at the cursor inspector's right end: the ⇓
     toggle (the value in a drawer below the last line), whether it ran,
     the error if not and, after a finished run, the proofs. A run under
     way keeps the last finished one, dimmed */
  let dynamics =
      /* the ⇓ toggle: the last expression's value in a drawer below it */
      (~proofs, ~tail=false, ~toggle_tail=Effect.Ignore, model: Model.t)
      : Node.t => {
    let result = Calc.get_value(model.result);
    let (mark, msg, outcome) =
      switch (model.settled) {
      | None => ("", {js|Running…|js}, "pending")
      | Some({ stopped_early: true, _ }) => ("!", "Stopped early", "stuck")
      | Some({ outcome: Ok(_), _ }) => ({js|✓|js}, "Ran", "ok")
      | Some({ outcome: Error(err), _ }) => (
          {js|✗|js},
          error_msg(err),
          "fail",
        )
      };
    let running =
      switch (result) {
      | ResultPending(_) => ["running"]
      | ResultOk(_)
      | ResultFail(_) => []
      };
    let proofs =
      switch (outcome, Theorems.Model.get_score(~ids=proofs, model.theorems)) {
      | ("fail", _)
      | (_, None)
      | (_, Some((_, 0.0))) => []
      | (_, Some((proven, all))) => [
          div(
            ~attrs=[
              Attr.classes(["dyn-chip"]),
              Attr.title("Theorems proven, of the proofs shown"),
            ],
            [text(Printf.sprintf("Proofs %.0f of %.0f", proven, all))],
          ),
        ]
      };
    div(
      ~attrs=[Attr.id("dynamics"), Attr.classes([outcome] @ running)],
      [
        div(
          ~attrs=[
            Attr.classes(["dyn-glyph"] @ (tail ? ["on"] : [])),
            Attr.title(
              tail
                ? "Hide the program's value"
                : "Show the program's value below its last line",
            ),
            Attr.on_mousedown(e => {
              e##preventDefault;
              Effect.Ignore;
            }),
            Attr.on_click_js_of_ocaml(_ => toggle_tail),
          ],
          [text({js|⇓|js})],
        ),
        div(
          ~attrs=[Attr.classes(["status"] @ status_classes_of(result))],
          [
            div(~attrs=[Attr.classes(["spinner"])], []),
            div(~attrs=[Attr.classes(["eq"])], [text(mark)]),
          ],
        ),
        div(
          ~attrs=[Attr.classes(["dyn-msg"]), Attr.title(msg)],
          [text(msg)],
        ),
      ]
      @ proofs,
    );
  };

  let footer =
      (
        ~globals: Globals.t,
        ~signal,
        ~inject,
        ~selected: option(Selection.t),
        ~locked,
        model: Model.t,
      ) => {
    let result = Calc.get_value(model.result);
    let evaluation = (~locked, editor) =>
      live_eval(
        ~globals,
        ~signal,
        ~inject,
        ~selected=selected == Some(Evaluation()),
        ~locked,
        result,
        editor,
      );
    switch (
      Model.shown(
        ~dynamics=Language.CoreSettings.evaluating(globals.settings.core),
        result,
      ),
      model.display,
    ) {
    | (Nothing, _) => []
    /* A failed evaluation still has a program to step through. A failed
       check has only the message, so omit the stepper toggle too. */
    | (Message(NestedTooDeeply(Checking)), _) => [
        evaluation(~locked=true, None),
      ]
    | (Message(_) | Editor(_), Evaluation(editor)) => [
        evaluation(
          ~locked,
          editor |> Calc.get_saved_exc(~print="result editor missing"),
        ),
      ]
    | (Message(_) | Editor(_), Stepper(s)) =>
      StepperView.View.view(
        ~globals,
        ~selected=
          switch (selected) {
          | Some(Stepper(s)) => Some(s)
          | _ => None
          },
        ~signal=
          fun
          | HideStepper => inject(ToggleStepper)
          | MakeActive(s) => signal(MakeActive(Stepper(s))),
        ~inject=x => inject(StepperAction(x)),
        s,
      )
    };
  };

  let test_status_icon_view =
      (~font_metrics, insts, ms: Haz3lcore.Measured.Shards.t): option(Node.t) =>
    switch (ms) {
    | [(_, { origin: _, last }), ..._] =>
      let status = insts |> TestMap.joint_status |> TestStatus.to_string;
      let pos = DecUtil.abs_position(~font_metrics, last);
      Some(
        Node.div(~attrs=[Attr.classes(["test-result", status]), pos], []),
      );
    | _ => None
    };

  let report_visits = ref(0);

  let test_result_layer =
      (
        ~font_metrics,
        ~measured: Haz3lcore.Measured.t,
        reports: list(TestMap.report),
      )
      : WebUtil.Node.t =>
    WebUtil.div_c(
      "test-decos",
      List.filter_map(
        ~f=
          ((id, insts)) => {
            incr(report_visits);
            Haz3lcore.Measured.shards(id, measured)
            |> Option.bind(~f=ms =>
                 test_status_icon_view(~font_metrics, insts, ms)
               );
          },
        reports,
      ),
    );

  let view =
      (
        ~globals: Globals.t,
        ~signal: event => Ui_effect.t(unit),
        ~inject: Update.t => Ui_effect.t(unit),
        ~selected: option(Selection.t),
        ~test_reports=?,
        ~result_kind: [
           | `NoResults
           | `TestSigilsOnly
           | `TestResults
           | `EvalResults
           /* Slide results live in the inspector and drawers. */
           | `StatusLine
           | `NoTheorems
           | `JustTheorems
           | `Custom(Node.t)
         ]=`EvalResults,
        ~locked: bool,
        model: Model.t,
      ) => {
    let test_overlay = (editor: Haz3lcore.Editor.t) =>
      switch (Model.test_results(model)) {
      | Some(result) => [
          test_result_layer(
            ~font_metrics=globals.live.font_metrics,
            ~measured=editor.syntax.measured,
            Option.value(test_reports, ~default=result.test_map),
          ),
        ]
      | None => []
      };
    switch (result_kind) {
    // Normal case:
    | `EvalResults
    | `StatusLine
    | `NoTheorems
    | `JustTheorems when CoreSettings.evaluating(globals.settings.core) =>
      let result =
        result_kind == `JustTheorems || result_kind == `StatusLine
          ? [] : footer(~globals, ~signal, ~inject, ~selected, ~locked, model);
      let theorems =
        result_kind == `NoTheorems || result_kind == `StatusLine
          ? []
          : Theorems.View.view(
              ~globals,
              ~take_focus=f => signal(MakeActive(Theorems(f))),
              ~inject=a => inject(TheoremsAction(a)),
              ~selected=
                switch (selected) {
                | Some(Theorems(f)) => Some(f)
                | _ => None
                },
              model.theorems,
            );
      let theorems =
        List.is_empty(theorems)
          ? [] : [WebUtil.div_c("theorems", theorems)];
      (result @ theorems, test_overlay);

    // Just showing elaboration because evaluation is off:
    | `EvalResults
    | `StatusLine
    | `NoTheorems
        when Language.CoreSettings.elaborating(globals.settings.core) =>
      let result = [
        text("Evaluation disabled, showing elaboration:"),
        switch (Model.get_elaboration(model)) {
        | Some(elab) =>
          elab
          |> Haz3lcore.ExpToSegment.(
               exp_to_segment(
                 ~ctx=in_scope_everywhere,
                 ~settings=
                   Settings.of_core(~inline=false, globals.settings.core),
               )
             )
          |> Haz3lcore.PrettySegment.prettify
          |> CodeViewable.view_segment(~globals)
        | None => text("No elaboration found")
        },
      ];
      (result, (_ => []));

    // test forms keep pass/fail sigils but no result footer (tutorial mode)
    | `TestSigilsOnly
        when Language.CoreSettings.evaluating(globals.settings.core) => (
        [],
        test_overlay,
      )

    // Not showing any results:
    | `EvalResults
    | `StatusLine
    | `NoTheorems
    | `JustTheorems
    | `TestSigilsOnly
    | `NoResults => ([], (_ => []))

    | `Custom(node) => ([node], test_overlay)

    // Just showing test results (school mode)
    | `TestResults =>
      let test_results = Model.test_results(model);
      (
        [
          CellCommon.report_footer_view([
            TestView.test_summary(
              ~inject_jump=tile => signal(JumpTo(tile)),
              ~test_results,
            ),
          ]),
        ],
        test_overlay,
      );
    };
  };
};
