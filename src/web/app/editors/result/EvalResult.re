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
    /* ForeignStore.version at the last run: a write to foreign data runs
       the program again, since its queries read the store (^ticket(1071)) */
    cached_foreign: Calc.saved(int),
    result: Calc.t(ProgramResult.t(ProgramResult.inner)),
    dynamics: Calc.saved(option(Dynamics.t)),
    incr_eval: Calc.saved(EvaluatorState.incr_eval),
    /* ReusePass prediction for the current/last eval. Feeds the frozen debug
     * tint; kept after completion so fast evals remain inspectable. */
    predicted_reuse: EvaluatorState.incr_eval,
    streaming_outbox: Calc.saved(option(IncrEval.outbox(EvaluatorState.t))),
    streaming_state: Calc.saved(option(EvaluatorState.t)),
    pending_eval_ids: list(Id.t),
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
    cached_foreign: Calc.Pending,
    result: Calc.NewValue(ProgramResult.awaiting_worker_ack),
    dynamics: Calc.Pending,
    incr_eval: Calc.Pending,
    predicted_reuse: IncrEval.empty,
    streaming_outbox: Calc.Pending,
    streaming_state: Calc.Pending,
    pending_eval_ids: [],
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
        cached_foreign: Calc.Pending,
        result: Calc.NewValue(ProgramResult.awaiting_worker_ack),
        dynamics: Calc.Pending,
        incr_eval: Calc.Pending,
        predicted_reuse: IncrEval.empty,
        streaming_outbox: Calc.Pending,
        streaming_state: Calc.Pending,
        pending_eval_ids: [],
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

  let dynamics = (model: t): Dynamics.Map.t =>
    switch (probe_results(model)) {
    | Some(dynamics_map) => Dynamics.Map.mk(dynamics_map)
    | None => Dynamics.Map.mk(Sample.Map.empty)
    };

  let predicted_reuse = (model: t): EvaluatorState.incr_eval =>
    model.predicted_reuse;

  let eval_is_pending = (model: t): bool =>
    switch (Calc.get_value(model.result)) {
    | ProgramResult.ResultPending(_) => true
    | ProgramResult.ResultOk(_)
    | ProgramResult.ResultFail(_) => false
    };

  let pending_eval_ids = (model: t): list(Id.t) =>
    eval_is_pending(model) ? model.pending_eval_ids : [];

  let get_elaboration = (model: t): option(Exp.t) =>
    model.elab |> Calc.get_saved_opt;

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
    | UpdateStreamingEval(IncrEval.outbox(EvaluatorState.t))
    | MergeStreamingEval(IncrEval.outbox(EvaluatorState.t))
    /* What UpdateStreamingEval, MergeStreamingEval and UpdateResult do, in
       order, as one action: the reuse plan if it was held back (see
       EvalRequest), streams, and the result if it has come. The page
       recomputes its view after every action, so as separate actions they
       cost a redraw each, most of them showing nothing new. */
    | ApplyWorkerMessages(
        option(IncrEval.outbox(EvaluatorState.t)),
        list(IncrEval.outbox(EvaluatorState.t)),
        option(ProgramResult.t(ProgramResult.inner)),
      )
    | TheoremsAction(Theorems.Update.t);

  /* Whether a cell the user can't edit still takes this action: evaluation
     results arrive as these whether or not the cell is editable. Exhaustive on
     purpose, so a new action has to be classified here. */
  let applies_to_read_only = (action: t): bool =>
    switch (action) {
    | UpdateResult(_)
    | UpdateStreamingEval(_)
    | MergeStreamingEval(_)
    | ApplyWorkerMessages(_) => true
    | ToggleStepper
    | StepperAction(_)
    | EvalEditorAction(_)
    | TheoremsAction(_) => false
    };

  let with_result = (result, model: Model.t): Model.t => {
    ...model,
    result: Calc.NewValue(result),
    pending_eval_ids:
      switch (result) {
      | ProgramResult.ResultPending(_) => model.pending_eval_ids
      | ProgramResult.ResultOk(_)
      | ProgramResult.ResultFail(_) => []
      },
  };

  /* Worker ReusePlan arrives here (via on_ack). Snapshot it for the
   * frozen debug tint; also seed the streaming outbox / pending worklist. */
  let with_plan =
      (
        ~settings: Settings.t,
        stream: IncrEval.outbox(EvaluatorState.t),
        model: Model.t,
      )
      : Model.t => {
    ...model,
    result: Calc.NewValue(ProgramResult.evaluating),
    predicted_reuse: stream.completed,
    streaming_outbox: Calc.Calculated(Some(stream)),
    streaming_state: Calc.Pending,
    pending_eval_ids:
      /* The pending sweep feeds only the (default-off) incremental
         deco, and clearing it walks every reused elaboration subtree
         — skip the walk when nothing will read it. */
      settings.show_incremental_deco
        ? EvalWorklist.remove_streamed_ids(stream, model.pending_eval_ids)
        : [],
  };

  let with_merged_stream =
      (~settings: Settings.t, stream, model: Model.t): Model.t => {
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
        settings.show_incremental_deco
          ? EvalWorklist.remove_streamed_ids(stream, model.pending_eval_ids)
          : [],
    };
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
    | (UpdateResult(result), _) =>
      with_result(result, model) |> Updated.return_quiet
    | (ApplyWorkerMessages(plan, streams, result), _) =>
      let model =
        List.fold_left(
          streams,
          ~init=
            switch (plan) {
            | Some(plan) => with_plan(~settings, plan, model)
            | None => model
            },
          ~f=(model, stream) =>
          with_merged_stream(~settings, stream, model)
        );
      (
        switch (result) {
        | Some(result) => with_result(result, model)
        | None => model
        }
      )
      |> Updated.return_quiet;
    | (UpdateStreamingEval(stream), _) =>
      with_plan(~settings, stream, model) |> Updated.return_quiet
    | (MergeStreamingEval(stream), _) =>
      with_merged_stream(~settings, stream, model) |> Updated.return_quiet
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
          cached_foreign,
          result,
          dynamics,
          incr_eval,
          predicted_reuse,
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
    let foreign = Calc.set(Language.ForeignStore.version^, cached_foreign);

    /* Previous incremental map, if the last evaluation produced one. Pull
     * from the saved field so it survives intermediate pending states
     * (during which `result` itself is ResultPending). */
    let prev_incr = incr_eval |> Calc.get_saved(IncrEval.empty);
    /* Project statics to the serializable slice the incremental evaluator
     * needs. The raw info_map can't cross postMessage because LivelitCtx
     * entries contain OCaml closures. LAZY: the projection folds the
     * WHOLE info_map (O(program)), and this calculate runs on every
     * action — including each streaming-eval update, where nothing
     * forces it. Post-load stream processing on mega programs was
     * paying it hundreds of times. */
    let eval_info_map =
      lazy(
        EvalInfo.of_info_map(
          ~probe_all=Calc.get_value(settings).probe_all,
          ~targets=Calc.get_value(targets),
          statics.info_map,
        )
      );
    let result =
      result
      |> {
        let.calc_t elab = elab
        // TODO[Matt]: We could make this more fine-grained, we only care about one setting
        and.calc settings = settings
        and.calc _ = targets
        and.calc _ = foreign;
        switch (queue_worker) {
        // Dynamics is off:
        | _ when !settings.dynamics => ProgramResult.awaiting_worker_ack
        // Using the webworker:
        | Some(queue_worker) =>
          queue_worker({
            expr: elab,
            eval_info_map: Lazy.force(eval_info_map),
            /* The worker keeps its own cache from this key's last run. */
            prev: IncrEval.empty,
            use_held_prev: true,
            foreign: Language.ForeignStore.snapshot(),
            foreign_version: Language.ForeignStore.version^,
          });
          ProgramResult.awaiting_worker_ack;
        // Using the main thread:
        | None =>
          switch (
            WorkerServer.evaluate_sync({
              expr: elab,
              eval_info_map: Lazy.force(eval_info_map),
              /* a cache from before a foreign write may hold a query's
                 old answer */
              prev: Calc.is_new(foreign) ? IncrEval.empty : prev_incr,
              use_held_prev: false,
              foreign: Language.ForeignStore.snapshot(),
              foreign_version: Language.ForeignStore.version^,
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
          | None => []
          };
        } else {
          [];
        }
      | NewValue(ProgramResult.ResultOk(_))
      | NewValue(ProgramResult.ResultFail(_)) => []
      | NewValue(ProgramResult.ResultPending(Evaluating))
      | OldValue(ProgramResult.ResultPending(_)) => pending_eval_ids
      | OldValue(ProgramResult.ResultOk(_))
      | OldValue(ProgramResult.ResultFail(_)) => []
      };

    /* Clear on a fresh eval request; ReusePlan / sync path re-fills it.
     * Otherwise keep the last prediction so the frozen tint stays useful
     * after a fast eval completes. */
    let predicted_reuse =
      switch (result, queue_worker) {
      | (NewValue(ProgramResult.ResultPending(AwaitingWorkerAck)), _) => IncrEval.empty
      | (NewValue(ProgramResult.ResultOk(_)), None) =>
        ReusePass.reuse_pass(
          ~prev=prev_incr,
          ~eval_info=Lazy.force(eval_info_map),
          ~env=Builtins.env_init,
          Calc.get_value(elab),
        )
      | _ => predicted_reuse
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
        probe_map: state |> EvaluatorState.get_probes |> Sample.Map.finalize,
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
          let fresh = dynamics_of_state(state);
          /* Streaming restarts with empty results on every eval, so for
             short evaluations test marks blink out and probe/livelit
             samples drop to nothing (livelits then dim to their
             last-good view). Keep the previous run's entries for
             anything the stream hasn't reached yet — fresh results win
             per id, and entries for deleted ids are harmless (nothing
             looks them up) and are replaced wholesale at ResultOk. */
          switch (dynamics |> Calc.get_saved(None)) {
          | Some(old) =>
            let fresh_ids =
              List.map(~f=fst, fresh.Dynamics.test_results.test_map);
            let carried =
              List.filter(
                ~f=((id, _)) => !List.mem(fresh_ids, id, ~equal=Id.equal),
                old.Dynamics.test_results.test_map,
              );
            Some({
              ...fresh,
              test_results:
                TestResults.mk_results(
                  fresh.Dynamics.test_results.test_map @ carried,
                ),
              probe_map:
                Id.Map.merge_skewed(
                  fresh.Dynamics.probe_map,
                  old.Dynamics.probe_map,
                  ~combine=(~key as _, fresh_samples, _old) =>
                  fresh_samples
                ),
            });
          | None => Some(fresh)
          };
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
        let.calc result = result
        and.calc streaming_outbox = streaming_outbox;
        switch (result, streaming_outbox) {
        | (ProgramResult.ResultPending(_), Some(streaming_outbox)) => {
            ...streaming_outbox.completed,
            steps: Calc.get_saved(IncrEval.empty, incr_eval).steps,
          }
        | (ProgramResult.ResultPending(_), None) =>
          incr_eval |> Calc.get_saved(IncrEval.empty)
        | (ProgramResult.ResultFail(_), _) => IncrEval.empty
        | (ProgramResult.ResultOk({ state, _ }), _) => state.incr_eval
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
              Some((
                exp,
                exp |> CodeSelectable.Model.mk_from_exp(~settings, ~root=Exp),
              ))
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
      | Stepper(stepper) =>
        Model.Stepper(
          StepperView.Update.calculate(
            ~settings,
            ~ctx=
              OldValue(
                SemanticCtx.of_ctx_and_env(
                  Builtins.ctx_init(None),
                  Builtins.closure_env,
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
        cached_foreign: foreign |> Calc.save,
        result: result |> Calc.make_old,
        dynamics: dynamics |> Calc.save,
        incr_eval: incr_eval |> Calc.save,
        predicted_reuse,
        streaming_outbox: streaming_outbox |> Calc.save,
        streaming_state: streaming_state |> Calc.save,
        pending_eval_ids,
        display,
        theorems,
      }: Model.t
    );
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
      (~inject, ~selection: t, mr: Model.t): cursor(Update.t) =>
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
    switch (result) {
    | ResultFail(err) => [
        div(
          ~attrs=[Attr.classes(["error-msg"])],
          [text(error_msg(err))],
        ),
      ]
    | ResultPending(AwaitingWorkerAck) =>
      status_and_result(
        ~status="pending",
        ~status_classes=["pending", "pending-ack"],
      )
    | ResultPending(Evaluating) =>
      status_and_result(
        ~status="pending",
        ~status_classes=["pending", "pending-evaluating"],
      )
    | ResultOk(_) => status_and_result(~status="ok", ~status_classes=["ok"])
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
      ) =>
    switch (model.display) {
    | _ when !globals.settings.core.dynamics => []
    | Evaluation(editor) => [
        live_eval(
          ~globals,
          ~signal,
          ~inject,
          ~selected=selected == Some(Evaluation()),
          ~locked,
          model.result |> Calc.get_value,
          editor |> Calc.get_saved_exc(~print="result editor missing"),
        ),
      ]
    | Stepper(s) =>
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
            Id.Map.find(measured.tiles, id)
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
              ~font_metrics=globals.font_metrics,
              ~measured=Haz3lcore.CachedSyntax.measured(editor.syntax),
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
              ~font_metrics=globals.font_metrics,
              ~measured=Haz3lcore.CachedSyntax.measured(editor.syntax),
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
                  ~font_metrics=globals.font_metrics,
                  ~measured=Haz3lcore.CachedSyntax.measured(editor.syntax),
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
              ~font_metrics=globals.font_metrics,
              ~measured=Haz3lcore.CachedSyntax.measured(editor.syntax),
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
