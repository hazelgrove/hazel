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
    display,
    theorems: Theorems.Model.t,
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
    display: Evaluation(Calc.Pending),
    theorems: Theorems.Model.init,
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
        cached_settings: Calc.Pending,
        elab: Calc.Pending,
        cached_targets: Calc.Pending,
        result: Calc.NewValue(ProgramResult.awaiting_worker_ack),
        dynamics: Calc.Pending,
        incr_eval: Calc.Pending,
        streaming_outbox: Calc.Pending,
        streaming_state: Calc.Pending,
        pending_eval_ids: Id.Map.empty,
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
    switch (probe_results(model)) {
    | Some(dynamics_map) => Dynamics.Map.mk(dynamics_map)
    | None => Dynamics.Map.mk(Sample.Map.empty)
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

  let eval_is_pending = (model: t): bool =>
    switch (Calc.get_value(model.result)) {
    | ProgramResult.ResultPending(_) => true
    | ProgramResult.ResultOk(_)
    | ProgramResult.ResultFail(_) => false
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

  let pending_eval_ids = (model: t): EvalWorklist.t =>
    eval_is_pending(model) ? model.pending_eval_ids : Id.Map.empty;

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
    | EvalEditorAction(CodeSelectable.Update.t)
    | UpdateResult(ProgramResult.t(ProgramResult.inner))
    /* The worker has taken the request. */
    | StartStreamingEval
    | MergeStreamingEval(IncrEval.outbox(EvaluatorState.t))
    | TheoremsAction(Theorems.Update.t);

  /* Whether a cell the user can't edit still takes this action: evaluation
     results arrive as these whether or not the cell is editable. Exhaustive on
     purpose, so a new action has to be classified here. */
  let applies_to_read_only = (action: t): bool =>
    switch (action) {
    | UpdateResult(_)
    | StartStreamingEval
    | MergeStreamingEval(_) => true
    | ToggleStepper
    | StepperAction(_)
    | EvalEditorAction(_)
    | TheoremsAction(_) => false
    };

  // Update is meant to make minimal changes to the model, and calculate will do the rest.
  let update = (~settings, action, model: Model.t): Updated.t(Model.t) => {
    switch (action, model) {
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
      {
        ...model,
        result: Calc.NewValue(result),
        pending_eval_ids:
          switch (result) {
          | ProgramResult.ResultPending(_) => model.pending_eval_ids
          | ProgramResult.ResultOk(_)
          | ProgramResult.ResultFail(_) => Id.Map.empty
          },
      }
      |> Updated.return_quiet
    | (StartStreamingEval, _) =>
      {
        ...model,
        result: Calc.NewValue(ProgramResult.evaluating),
        streaming_outbox: Calc.Calculated(Some(IncrEval.empty_outbox)),
        streaming_state: Calc.Pending,
      }
      |> Updated.return_quiet
    | (MergeStreamingEval(stream), _) =>
      let current =
        model.streaming_outbox
        |> Calc.get_saved(None)
        |> Option.value(~default=IncrEval.empty_outbox);
      {
        ...model,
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

  let calculate =
      (
        ~settings: CoreSettings.t,
        ~queue_worker: option(WorkerServer.Request.value => unit),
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
          display,
          theorems,
        }: Model.t,
      ) => {
    // Check whether settings / elab / targets have changed
    let settings =
      cached_settings
      |> Calc.set(settings, ~eq=CoreSettings.eq_ignoring_stepper_modals);
    let elab =
      Calc.set(~eq=Exp.fast_equal_with_annotations, statics.elaborated, elab);
    let targets =
      Calc.set(
        ~eq=Id.Map.equal(Sample.equal_capture_spec),
        statics.targets,
        cached_targets,
      );

    /* Previous incremental map, if the last evaluation produced one. Pull
     * from the saved field so it survives intermediate pending states
     * (during which `result` itself is ResultPending). What an evaluation
     * that an edit cut short has sent is not added: entries hold for each
     * other only when one evaluation made or reused them all. */
    let prev_incr = incr_eval |> Calc.get_saved(IncrEval.empty);
    /* Project statics to the serializable slice the incremental evaluator
     * needs. The raw info_map can't cross postMessage because LivelitCtx
     * entries contain OCaml closures. Lazy so unchanged updates skip
     * going through the info map. */
    let eval_info_map =
      lazy(
        EvalInfo.of_info_map(
          ~targets=Calc.get_value(targets),
          ~probe_all=Calc.get_value(settings).probe_all,
          statics.info_map,
        )
      );
    let result =
      result
      |> {
        let.calc_t elab = elab
        // TODO[Matt]: We could make this more fine-grained, we only care about one setting
        and.calc settings = settings
        and.calc _ = targets;
        switch (queue_worker) {
        // Dynamics is off:
        | _ when !settings.dynamics => ProgramResult.awaiting_worker_ack
        | _ when Haz3lcore.CachedStatics.is_too_deep(statics) =>
          ProgramResult.ResultFail(NestedTooDeeply(Checking))
        // Using the webworker:
        | Some(queue_worker) =>
          queue_worker({
            expr: elab,
            eval_info_map: Lazy.force(eval_info_map),
            prev: prev_incr,
          });
          ProgramResult.awaiting_worker_ack;
        // Using the main thread:
        | None =>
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
          }
        };
      };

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
        if (Calc.get_value(settings).dynamics) {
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
        theorems: state |> EvaluatorState.get_theorems,
      };
    let dynamics =
      dynamics
      |> {
        let.calc result = result
        and.calc streaming_state = streaming_state;
        switch (result, streaming_state) {
        | (ProgramResult.ResultPending(_), Some(state)) =>
          Some(dynamics_of_state(state))
        | (ProgramResult.ResultFail(NestedTooDeeply(_)), _) => None
        | (ProgramResult.ResultPending(_), None)
        | (ProgramResult.ResultFail(_), _) =>
          dynamics |> Calc.get_saved(None)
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
            ~ctx=
              OldValue(
                SemanticCtx.of_ctx_and_env(
                  Builtins.ctx_init(None),
                  Builtins.env_init,
                ),
              ),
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
      Calc.get_value(settings).dynamics
        ? theorems
          |> Theorems.Update.calculate(~settings, ~statics, ~dynamics)
        : theorems;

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
        ~is_edited,
        statics: Haz3lcore.CachedStatics.t,
        model: Model.t,
      )
      : Model.t =>
    try(calculate(~settings, ~queue_worker, ~is_edited, statics, model)) {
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
      | (Theorems(focus), _) =>
        let+ ci =
          Theorems.Focus.get_cursor_info(
            ~inject=x => inject(Update.TheoremsAction(x)),
            ~focus,
            mr.theorems,
          );
        Update.TheoremsAction(ci);
      };
    let dynamics =
      switch (Calc.get_saved_opt(mr.cached_settings)) {
      | Some(settings) => settings.dynamics
      | None => true
      };
    switch (
      Model.shown(~dynamics, Calc.get_value(mr.result)),
      selection,
      mr.display,
    ) {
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

  /* A failed evaluation has no result to show: just its message, with
     neither the status block (spinner and ≡) nor the result editor. The
     result editor is only built (via [code_view]) when there is a result. */
  let result_bar =
      (
        ~code_view: unit => option(Node.t),
        result: ProgramResult.t(ProgramResult.inner),
      )
      : list(Node.t) => {
    let status_and_result = (~status, ~status_classes) => [
      div(
        ~attrs=[Attr.classes(["status", ...status_classes])],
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
    | Editor(Some(AwaitingWorkerAck)) =>
      status_and_result(
        ~status="pending",
        ~status_classes=["pending", "pending-ack"],
      )
    | Editor(Some(Evaluating)) =>
      status_and_result(
        ~status="pending",
        ~status_classes=["pending", "pending-evaluating"],
      )
    | Editor(None) =>
      status_and_result(~status="ok", ~status_classes=["ok"])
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
      Model.shown(~dynamics=globals.settings.core.dynamics, result),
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

  let test_result_layer =
      (
        ~font_metrics,
        ~measured: Haz3lcore.Measured.t,
        test_results: TestResults.t,
      )
      : WebUtil.Node.t =>
    WebUtil.div_c(
      "test-decos",
      List.filter_map(
        ~f=
          ((id, insts)) =>
            Haz3lcore.Measured.shards(id, measured)
            |> Option.bind(~f=ms =>
                 test_status_icon_view(~font_metrics, insts, ms)
               ),
        test_results.test_map,
      ),
    );

  let view =
      (
        ~globals: Globals.t,
        ~signal: event => Ui_effect.t(unit),
        ~inject: Update.t => Ui_effect.t(unit),
        ~selected: option(Selection.t),
        ~result_kind: [
           | `NoResults
           | `TestSigilsOnly
           | `TestResults
           | `EvalResults
           | `NoTheorems
           | `JustTheorems
           | `Custom(Node.t)
         ]=`EvalResults,
        ~locked: bool,
        model: Model.t,
      ) =>
    switch (result_kind) {
    // Normal case:
    | `EvalResults
    | `NoTheorems
    | `JustTheorems when globals.settings.core.dynamics =>
      let result =
        result_kind == `JustTheorems
          ? [] : footer(~globals, ~signal, ~inject, ~selected, ~locked, model);
      let test_overlay = (editor: Haz3lcore.Editor.t) =>
        switch (Model.test_results(model)) {
        | Some(result) => [
            test_result_layer(
              ~font_metrics=globals.live.font_metrics,
              ~measured=editor.syntax.measured,
              result,
            ),
          ]
        | None => []
        };
      let theorems =
        result_kind == `NoTheorems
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
    | `NoTheorems when globals.settings.core.elaborate =>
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
    | `TestSigilsOnly when globals.settings.core.dynamics =>
      let test_overlay = (editor: Haz3lcore.Editor.t) =>
        switch (Model.test_results(model)) {
        | Some(result) => [
            test_result_layer(
              ~font_metrics=globals.live.font_metrics,
              ~measured=editor.syntax.measured,
              result,
            ),
          ]
        | None => []
        };
      ([], test_overlay);

    // Not showing any results:
    | `EvalResults
    | `NoTheorems
    | `JustTheorems
    | `TestSigilsOnly
    | `NoResults => ([], (_ => []))

    | `Custom(node) => (
        [node],
        (
          (editor: Haz3lcore.Editor.t) =>
            switch (Model.test_results(model)) {
            | Some(result) => [
                test_result_layer(
                  ~font_metrics=globals.live.font_metrics,
                  ~measured=editor.syntax.measured,
                  result,
                ),
              ]
            | None => []
            }
        ),
      )

    // Just showing test results (school mode)
    | `TestResults =>
      let test_results = Model.test_results(model);
      let test_overlay = (editor: Haz3lcore.Editor.t) =>
        switch (Model.test_results(model)) {
        | Some(result) => [
            test_result_layer(
              ~font_metrics=globals.live.font_metrics,
              ~measured=editor.syntax.measured,
              result,
            ),
          ]
        | None => []
        };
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
