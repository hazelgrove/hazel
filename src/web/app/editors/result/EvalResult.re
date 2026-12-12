open Util;
open Calc.Syntax;
open Language;

/* The result box at the bottom of a cell. This is either the TestResutls
   kind where only a summary of test results is shown, or the EvalResults kind
   where users can choose whether they want to use a single-stepper or see the
   result of full evaluation. */

/* This file follows conventions in [docs/ui-architecture.md] */

module Model = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type display =
    | Evaluation(Calc.saved(option((Exp.t, CodeSelectable.Model.t))))
    | Stepper(StepperView.Model.t);

  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    cached_settings: Calc.saved(CoreSettings.t),
    elab: Calc.saved(Exp.t),
    cached_targets: Calc.saved(Sample.targets), /* Input targets for cache invalidation */
    result: Calc.t(ProgramResult.t(ProgramResult.inner)),
    dynamics: Calc.saved(option(Dynamics.t)),
    streaming_outbox: Calc.saved(option(IncrEval.outbox(EvaluatorState.t))),
    streaming_state: Calc.saved(option(EvaluatorState.t)),
    /* this editor's incremental stream-collector state, so folding its
       stream stays O(chunk) however the worker orders editors' runs */
    stream_inc:
      [@sexp.opaque] [@yojson.opaque] [@opaque]
      Calc.saved(option(StreamCollector.Inc.t)),
    pending_eval_ids: list(Id.t),
    /* the pending-eval highlight is for re-evaluation after user edits;
       load-time evals (the whole program pending) show none. load frames
       also claim is_edited, so an edit counts only once a result exists */
    edited_since_load: bool,
    /* a run has finished (ok or failed), so an edit is a re-evaluation */
    settled: bool,
    display,
    theorems: Theorems.Model.t,
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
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
    streaming_outbox: Calc.Pending,
    streaming_state: Calc.Pending,
    stream_inc: Calc.Pending,
    pending_eval_ids: [],
    edited_since_load: false,
    settled: false,
    display: Evaluation(Calc.Pending),
    theorems: Theorems.Model.init,
  };

  /* a finished run settles the model; a pending one leaves it as is */
  let settle = (settled: bool, r: ProgramResult.t('a)): bool =>
    switch (r) {
    | ResultOk(_)
    | ResultFail(_) => true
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
    ...init,
    display:
      switch (p.stepper) {
      | Some(stepper) => Stepper(StepperView.Model.unpersist(stepper))
      | None => init.display
      },
    theorems: Theorems.Model.unpersist(p.theorems),
  };

  let probe_results = (model: t): option(Sample.Map.t) =>
    model.dynamics
    |> Calc.get_saved(None)
    |> Option.map((d: Dynamics.t) => d.probe_map);

  let test_results = (model: t): option(TestResults.t) =>
    model.dynamics
    |> Calc.get_saved(None)
    |> Option.map((d: Dynamics.t) => d.test_results);

  let dynamics = (model: t): Dynamics.Map.t =>
    switch (probe_results(model)) {
    | Some(dynamics_map) => Dynamics.Map.mk(dynamics_map)
    | None => Dynamics.Map.mk(Sample.Map.empty)
    };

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
     carries a result no `UpdateResult` will ever be sent for.
     The value is the one the worker shipped, which may be pruned: closure
     environments emptied, and parts past `WorkerServer.value_ship_budget`
     nodes elided as holes (`TermPrune.has_elision` tells). */
  let get_value = (model: t): option(Exp.t) =>
    switch (Calc.get_value(model.result)) {
    | ProgramResult.ResultOk({result, _}) => Some(result)
    | ProgramResult.ResultFail(_)
    | ProgramResult.ResultPending(_) => None
    };
};

/* result values can be giant shared graphs (a module value embeds every
   member AST) that tree walks unshare. the pruned copy feeds both the
   display and its statics; the model keeps the shipped value, which the
   worker may already have pruned */
let display_budget = 5_000;

let exceeds_display_budget = (e: Exp.t): bool =>
  TermPrune.size_within(display_budget, e) == None;

/* single-slot memo: the view asks per render, the value is stable */
let exceeds_memo: Slot.t(Exp.t, bool) = Slot.mk();
let value_truncated = (e: Exp.t): bool =>
  Slot.get(exceeds_memo, e, () =>
    exceeds_display_budget(e) || TermPrune.has_elision(e)
  );

/* single-slot memo too: a result's display, its statics and the
   view's statics ask for the same value */
let prune_memo: Slot.t(Exp.t, Exp.t) = Slot.mk();
let prune_for_display = (e: Exp.t): Exp.t =>
  Slot.get(prune_memo, e, () =>
    TermPrune.prune_noting(~budget=display_budget, ~purpose="display", e)
  );

module Update = {
  open Updated;

  [@deriving (show({with_path: false}), sexp, yojson)]
  type t =
    | ToggleStepper
    | StepperAction(StepperView.Update.t)
    | EvalEditorAction(CodeSelectable.Update.t)
    | UpdateResult(ProgramResult.t(ProgramResult.inner))
    | UpdateStreamingEval(IncrEval.outbox(EvaluatorState.t))
    | MergeStreamingEval(IncrEval.outbox(EvaluatorState.t))
    | TheoremsAction(Theorems.Update.t);

  /* Whether a cell the user can't edit still takes this action: evaluation
     results arrive as these whether or not the cell is editable. Exhaustive on
     purpose, so a new action has to be classified here. */
  let applies_to_read_only = (action: t): bool =>
    switch (action) {
    | UpdateResult(_)
    | UpdateStreamingEval(_)
    | MergeStreamingEval(_) => true
    | ToggleStepper
    | StepperAction(_)
    | EvalEditorAction(_)
    | TheoremsAction(_) => false
    };

  // Update is meant to make minimal changes to the model, and calculate will do the rest.
  let update = (~settings, action, model: Model.t): Updated.t(Model.t) => {
    switch (action, model) {
    | (ToggleStepper, {display: Stepper(_), _}) =>
      {
        ...model,
        display: Evaluation(Calc.Pending),
      }
      |> Updated.return
    | (ToggleStepper, {display: Evaluation(_), _}) =>
      {
        ...model,
        display: Stepper(StepperView.Model.init),
      }
      |> Updated.return
    | (StepperAction(a), {display: Stepper(stepper), _}) =>
      let* stepper = StepperView.Update.update(~settings, a, stepper);
      {
        ...model,
        display: Stepper(stepper),
      };
    | (StepperAction(_), _) => model |> Updated.raise_invalid_action
    | (
        EvalEditorAction(a),
        {display: Evaluation(Calculated(Some((exp, editor)))), _},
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
      {
        ...model,
        result: Calc.NewValue(result),
        pending_eval_ids:
          switch (result) {
          | ProgramResult.ResultPending(_) => model.pending_eval_ids
          | ProgramResult.ResultOk(_)
          | ProgramResult.ResultFail(_) => []
          },
      }
      |> Updated.return_quiet
    | (UpdateStreamingEval(stream), _) =>
      {
        ...model,
        result: Calc.NewValue(ProgramResult.evaluating),
        streaming_outbox: Calc.Calculated(Some(stream)),
        streaming_state: Calc.Pending,
        pending_eval_ids:
          EvalWorklist.remove_streamed_ids(stream, model.pending_eval_ids),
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
          EvalWorklist.remove_streamed_ids(stream, model.pending_eval_ids),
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
          streaming_outbox,
          streaming_state,
          stream_inc,
          pending_eval_ids,
          edited_since_load,
          settled,
          display,
          theorems,
        }: Model.t,
      ) => {
    // Check whether settings / elab / targets have changed
    let settings =
      cached_settings
      |> Calc.set(settings, ~eq=CoreSettings.eq_ignoring_stepper_modals);
    let elab =
      Calc.set(~eq=Exp.fast_equal_with_lexemes, statics.elaborated, elab);
    let targets =
      Calc.set(
        ~eq=Id.Map.equal(Sample.equal_capture_spec),
        statics.targets,
        cached_targets,
      );

    /* Project statics to the serializable slice the incremental evaluator
     * needs. The raw info_map can't cross postMessage because LivelitCtx
     * entries contain OCaml closures. Lazy: the projection is O(program)
     * and most calls (e.g. each stream update) never force it. */
    let eval_info_map =
      lazy(
        EvalInfo.of_info_map(
          ~probe_all=Calc.get_value(settings).probe_all,
          ~targets=Calc.get_value(targets),
          statics.info_map,
        )
      );
    /* this run seeds the pending-eval worklist: user edits since load,
       the highlight on, dynamics on. the one predicate decides both the
       worklist and what the worker streams, so the two can't drift */
    let wants_progress =
      edited_since_load
      && EvalWorklist.compute_enabled^
      && Calc.get_value(settings).dynamics;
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
        // Using the webworker:
        | Some(queue_worker) =>
          /* the worker keeps its own incremental cache; shipping prev
             would dominate the payload. the program goes in pieces, so
             only definitions that changed are encoded and posted */
          queue_worker({
            program:
              EvalSplit.program(
                ~probe_all=settings.probe_all,
                ~targets=Calc.get_value(targets),
                statics,
              ),
            prev: UseResident,
            /* no worklist to drain: stream only effect-bearing entries
               (tests, probes); each streamed chunk costs a main-thread
               render */
            stream: wants_progress ? Full : Effects,
          });
          ProgramResult.awaiting_worker_ack;
        // Using the main thread:
        | None =>
          switch (
            WorkerServer.evaluate_sync(
              ~eval_info=Lazy.force(eval_info_map),
              elab,
            )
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
        if (wants_progress) {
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

    /* the collector state after this call: unchanged unless the stream
       is folded below */
    let stream_inc = ref(Calc.get_saved(None, stream_inc));
    let streaming_state =
      streaming_state
      |> {
        let.calc elab = elab
        and.calc streaming_outbox = streaming_outbox;
        switch (streaming_outbox) {
        | Some(streaming_outbox) =>
          /* incremental: O(chunk) per stream message, not O(program) */
          let (inc, state) =
            StreamCollector.collect_stream_state_inc(
              ~prev=stream_inc^,
              streaming_outbox,
              elab,
            );
          stream_inc := inc;
          Some(state);
        | None =>
          /* run over: drop the collector state (its frontier pins the
             finished run's entry slices) */
          stream_inc := None;
          None;
        };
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
          Some(dynamics_of_state(state))
        | (ProgramResult.ResultPending(_), None)
        | (ProgramResult.ResultFail(_), _) =>
          dynamics |> Calc.get_saved(None)
        | (ProgramResult.ResultOk({state, _}), _) =>
          Some(dynamics_of_state(state))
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
            | ResultOk({result: exp, _}) =>
              /* Evaluation always produces an Exp-sorted value (Drv-sorted
                 subterms only appear wrapped in DrvQuote, which is itself Exp),
                 so the result editor is rooted at Exp. */
              Some((
                exp,
                prune_for_display(exp)
                |> CodeSelectable.Model.mk_from_exp(~settings, ~root=Exp),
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
             Option.map(((exp, editor)) => {
               let display_exp = prune_for_display(exp);
               let settings = settings |> Calc.get_value;
               /* statics from the value itself (not its printed text), and
                  only when it changed: a giant value would tax every edit */
               (
                 exp,
                 CodeSelectable.Update.calculate(
                   ~settings,
                   ~is_dynamic_term=true,
                   ~stitch=_ => display_exp,
                   ~projected=?
                     result_changed
                       ? Some(
                           Haz3lcore.CachedStatics.init_from_term(
                             ~settings,
                             ~is_dynamic_term=true,
                             display_exp,
                           ),
                         )
                       : None,
                   ~dynamics=Dynamics.Map.empty,
                   ~is_edited=result_changed,
                   editor,
                 ),
               );
             }),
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

    let model: Model.t = {
      cached_settings: settings |> Calc.save,
      elab: elab |> Calc.save,
      cached_targets: targets |> Calc.save,
      result: result |> Calc.make_old,
      dynamics: dynamics |> Calc.save,
      streaming_outbox: streaming_outbox |> Calc.save,
      streaming_state: streaming_state |> Calc.save,
      stream_inc: Calc.Calculated(stream_inc^),
      pending_eval_ids,
      edited_since_load: edited_since_load || is_edited && settled,
      settled: Model.settle(settled, Calc.get_value(result)),
      display,
      theorems,
    };
    model;
  };
};

module Selection = {
  open Cursor;
  [@deriving (show({with_path: false}), sexp, yojson)]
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
    | Timeout => "Evaluation timed out"
    };

  let result_status_of: ProgramResult.t('a) => string =
    fun
    | ResultPending(_) => "pending"
    | ResultOk(_) => "ok"
    | ResultFail(_) => "fail";

  let status_classes_of: ProgramResult.t('a) => list(string) =
    fun
    | ResultPending(AwaitingWorkerAck) => ["pending", "pending-ack"]
    | ResultPending(Evaluating) => ["pending", "pending-evaluating"]
    | ResultOk(_) => ["ok"]
    | ResultFail(_) => ["fail"];

  let live_eval =
      (
        ~globals: Globals.t,
        ~signal: event => Ui_effect.t(unit),
        ~inject: Update.t => Ui_effect.t(unit),
        ~selected,
        ~locked,
        result: ProgramResult.t(ProgramResult.inner),
        editor: option((Exp.t, CodeSelectable.Model.t)),
      ) => {
    let truncated =
      switch (editor) {
      | Some((exp, _)) => value_truncated(exp)
      | None => false
      };
    let editor = Option.map(snd, editor);
    let code_view =
      Option.map(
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
    let exn_view =
      switch (result) {
      | ResultFail(err) => [
          div(
            ~attrs=[Attr.classes(["error-msg"])],
            [text(error_msg(err))],
          ),
        ]
      | _ => []
      };
    let truncated_note =
      truncated
        ? [
          div(
            ~attrs=[
              Attr.classes(["result-truncated-note"]),
              Attr.title(
                "The result is too large to display in full; elided parts are shown as holes.",
              ),
            ],
            [text({js|⚠ large value — display truncated|js})],
          ),
        ]
        : [];
    Node.(
      div(
        ~attrs=[Attr.classes(["cell-item", "cell-result"])],
        exn_view
        @ [
          /* a spinner while it runs, then the mark */
          div(
            ~attrs=[Attr.classes(["status"] @ status_classes_of(result))],
            [
              div(~attrs=[Attr.classes(["spinner"])], []),
              div(~attrs=[Attr.classes(["eq"])], [text("≡")]),
            ],
          ),
          div(
            ~attrs=[Attr.classes(["result", result_status_of(result)])],
            Option.to_list(code_view),
          ),
        ]
        @ truncated_note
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
    | [(_, {origin: _, last}), ..._] =>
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
        ((id, insts)) =>
          switch (Haz3lcore.Measured.find_shards_by_id(id, measured)) {
          | Some(ms) => test_status_icon_view(~font_metrics, insts, ms)
          | None => None
          },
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
        List.length(theorems) == 0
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
                  ~font_metrics=globals.font_metrics,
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
              ~font_metrics=globals.font_metrics,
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
