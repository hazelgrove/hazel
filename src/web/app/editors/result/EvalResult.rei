module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type display =
    | Evaluation(
        Util.Calc.saved(option((Language.Exp.t, CodeSelectable.Model.t))),
      )
    | Stepper(StepperView.Model.t);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type settled = {
    outcome: Util.Result.t(Language.Exp.t, Language.ProgramResult.error),
    targets: Language.Sample.targets,
    probes: Language.Sample.Map.t,
    stopped_early: bool,
    outdated: bool,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    cached_settings: Util.Calc.saved(Language.CoreSettings.t),
    elab: Util.Calc.saved(Language.Exp.t),
    cached_targets: Util.Calc.saved(Language.Sample.targets),
    cached_pinned: option(list(Language.Id.t)),
    result:
      Util.Calc.t(Language.ProgramResult.t(Language.ProgramResult.inner)),
    dynamics: Util.Calc.saved(option(Language.Dynamics.t)),
    incr_eval: Util.Calc.saved(Language.EvaluatorState.incr_eval),
    streaming_outbox:
      Util.Calc.saved(
        option(Language.IncrEval.outbox(Language.EvaluatorState.t)),
      ),
    streaming_state: Util.Calc.saved(option(Language.EvaluatorState.t)),
    pending_eval_ids: Language.EvalWorklist.t,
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
  let init: t;
  let settle:
    (
      option(settled),
      Language.ProgramResult.t(Language.ProgramResult.inner),
      ~last_expression: option(Language.Id.t),
      ~targets: Language.Sample.targets,
      Language.Sample.Map.t
    ) =>
    option(settled);
  let persist: t => persistent;
  let unpersist: persistent => t;
  let probe_results: t => option(Language.Sample.Map.t);
  let test_results: t => option(Language.TestResults.t);
  let dynamics: t => Language.Dynamics.Map.t;
  /* How far a finished run got when it never reached [tail]. */
  type stop =
    | Stuck(Language.Exp.t)
    | Failed(Language.ProgramResult.error);
  let stopped: (~tail: option(Language.Id.t), t) => option(stop);

  type shown =
    | Nothing
    | Message(Language.ProgramResult.error)
    | Editor(option(Language.ProgramResult.pending_phase));
  let shown:
    (
      ~dynamics: bool,
      Language.ProgramResult.t(Language.ProgramResult.inner)
    ) =>
    shown;
  let latest_incr_eval: t => Language.EvaluatorState.incr_eval;
  let eval_is_pending: t => bool;
  /* The run that `dynamics` come from. */
  let run: t => Language.Dynamics.run;
  let pending_eval_ids: t => Language.EvalWorklist.t;
  /* Whether this is the request that the model waits for. */
  let takes_answer: (int, t) => bool;
  /* The model does without the answer to this request: once its program is
     checked it asks again. */
  let drop_answer: (int, t) => t;
  let get_elaboration: t => option(Language.Exp.t);
  let get_value: t => option(Language.Exp.t);
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | ToggleStepper
    | StepperAction(StepperView.Update.t)
    | ProbeStepperAction(StepperView.Update.t)
    | EvalEditorAction(CodeSelectable.Update.t)
    | UpdateResult(Language.ProgramResult.t(Language.ProgramResult.inner))
    /* The worker has taken the request. */
    | StartStreamingEval
    | MergeStreamingEval(Language.IncrEval.outbox(Language.EvaluatorState.t))
    /* What the worker says to the request of this number: one of the three
       above. Ignored by a model that did not ask it. */
    | Answer(int, t)
    | TheoremsAction(Theorems.Update.t);
  let applies_to_read_only: (~prove: bool, t) => bool;
  let update: (~settings: Settings.t, t, Model.t) => Updated.t(Model.t);
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      ~queue_worker: option(WorkerServer.Request.value => int),
      ~result_row: bool=?,
      ~last_expression: option(Language.Id.t)=?,
      ~tail: option(Language.Id.t)=?,
      ~stepping: option(Language.Sample.span_ref)=?,
      ~is_edited: bool,
      ~pinned: option(list(Language.Id.t)),
      Haz3lcore.CachedStatics.t,
      Model.t
    ) =>
    Model.t;
};
module Selection: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Evaluation(CodeSelectable.Selection.t)
    | Stepper(StepperView.Focus.t)
    | ProbeSteps(Language.Sample.span_ref, StepperView.Focus.t)
    | Theorems(Theorems.Focus.t);
  let get_cursor_info:
    (~inject: Update.t => Ui_effect.t(unit), ~selection: t, Model.t) =>
    Cursor.cursor(Update.t);
};
module View: {
  type event =
    | MakeActive(Selection.t)
    | JumpTo(Language.Id.t);
  let error_msg: Language.ProgramResult.error => string;
  let result_bar:
    (
      ~code_view: unit => option(Virtual_dom.Vdom.Node.t),
      Language.ProgramResult.t(Language.ProgramResult.inner)
    ) =>
    list(Virtual_dom.Vdom.Node.t);
  let live_eval:
    (
      ~globals: Globals.t,
      ~signal: event => Ui_effect.t(unit),
      ~inject: Update.t => Ui_effect.t(unit),
      ~selected: bool,
      ~locked: bool,
      Language.ProgramResult.t(Language.ProgramResult.inner),
      option(('a, CodeSelectable.Model.t))
    ) =>
    Virtual_dom.Vdom.Node.t;
  let dynamics:
    (
      ~proofs: list(Language.Id.t),
      ~tail: bool=?,
      ~toggle_tail: Ui_effect.t(unit)=?,
      Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
  let stopped_view:
    (~globals: Globals.t, Model.stop) => Virtual_dom.Vdom.Node.t;
  let footer:
    (
      ~globals: Globals.t,
      ~signal: event => Ui_effect.t(unit),
      ~inject: Update.t => Ui_effect.t(unit),
      ~selected: option(Selection.t),
      ~locked: bool,
      Model.t
    ) =>
    list(Virtual_dom.Vdom.Node.t);
  let test_status_icon_view:
    (
      ~font_metrics: FontMetrics.t,
      list(Language.TestMap.instance_report),
      Haz3lcore.Measured.Shards.t
    ) =>
    option(Virtual_dom.Vdom.Node.t);
  let test_result_layer:
    (
      ~font_metrics: FontMetrics.t,
      ~measured: Haz3lcore.Measured.t,
      Language.TestResults.t
    ) =>
    Util.WebUtil.Node.t;
  let view:
    (
      ~globals: Globals.t,
      ~signal: event => Ui_effect.t(unit),
      ~inject: Update.t => Ui_effect.t(unit),
      ~selected: option(Selection.t),
      ~result_kind:
        [
          | `Custom(Virtual_dom.Vdom.Node.t)
          | `EvalResults
          | `StatusLine
          | `JustTheorems
          | `NoResults
          | `NoTheorems
          | `TestResults
          | `TestSigilsOnly
        ]
          =?,
      ~locked: bool,
      Model.t
    ) =>
    (
      list(Virtual_dom.Vdom.Node.t),
      Haz3lcore.Editor.t => list(Util.WebUtil.Node.t),
    );
};
