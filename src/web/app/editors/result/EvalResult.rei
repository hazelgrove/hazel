module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type display =
    | Evaluation(
        Util.Calc.saved(option((Language.Exp.t, CodeSelectable.Model.t))),
      )
    | Stepper(StepperView.Model.t);
  /* What the last finished run gave. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type settled = {
    failed: option(Language.ProgramResult.error),
    value: option(Language.Exp.t),
    probes: Language.Sample.Map.t,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    cached_settings: Util.Calc.saved(Language.CoreSettings.t),
    elab: Util.Calc.saved(Language.Exp.t),
    cached_targets: Util.Calc.saved(Language.Sample.targets),
    result:
      Util.Calc.t(Language.ProgramResult.t(Language.ProgramResult.inner)),
    dynamics: Util.Calc.saved(option(Language.Dynamics.t)),
    incr_eval: Util.Calc.saved(Language.EvaluatorState.incr_eval),
    predicted_reuse: Language.EvaluatorState.incr_eval,
    streaming_outbox:
      Util.Calc.saved(
        option(Language.IncrEval.outbox(Language.EvaluatorState.t)),
      ),
    streaming_state: Util.Calc.saved(option(Language.EvaluatorState.t)),
    pending_eval_ids: list(Language.Id.t),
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
  /* A finished run replaces the last one; a pending one keeps it. */
  let settle:
    (
      option(settled),
      Language.ProgramResult.t(Language.Exp.t),
      Language.Sample.Map.t
    ) =>
    option(settled);
  let persist: t => persistent;
  let unpersist: persistent => t;
  let probe_results: t => option(Language.Sample.Map.t);
  let test_results: t => option(Language.TestResults.t);
  /* The probe on [tail] keeps the last finished run's value until this run
     has one. */
  let dynamics:
    (~tail: option(Language.Id.t)=?, t) => Language.Dynamics.Map.t;
  /* How far a finished run got when it never reached [tail]. */
  type stop =
    | Stuck(Language.Exp.t)
    | Failed(Language.ProgramResult.error);
  let stopped: (~tail: option(Language.Id.t), t) => option(stop);
  let predicted_reuse: t => Language.EvaluatorState.incr_eval;
  let eval_is_pending: t => bool;
  let pending_eval_ids: t => list(Language.Id.t);
  let get_elaboration: t => option(Language.Exp.t);
  let get_value: t => option(Language.Exp.t);
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | ToggleStepper
    | StepperAction(StepperView.Update.t)
    | ProbeStepperAction(StepperView.Update.t)
    | ProbeStepperFocus(option(StepperView.Focus.t))
    | EvalEditorAction(CodeSelectable.Update.t)
    | UpdateResult(Language.ProgramResult.t(Language.ProgramResult.inner))
    | UpdateStreamingEval(
        Language.IncrEval.outbox(Language.EvaluatorState.t),
      )
    | MergeStreamingEval(Language.IncrEval.outbox(Language.EvaluatorState.t))
    | TheoremsAction(Theorems.Update.t);
  let applies_to_read_only: t => bool;
  let update: (~settings: Settings.t, t, Model.t) => Updated.t(Model.t);
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      ~queue_worker: option(WorkerServer.Request.value => unit),
      ~is_edited: bool,
      ~stepping: option(Language.Sample.span_ref)=?,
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
  let result_status_of: Language.ProgramResult.t('a) => string;
  let status_classes_of: Language.ProgramResult.t('a) => list(string);
  let stopped_view:
    (~globals: Globals.t, Model.stop) => Virtual_dom.Vdom.Node.t;
  /* The program's dynamics, for the cursor inspector's right end. */
  let dynamics:
    (
      ~tail: bool=?,
      ~toggle_tail: Ui_effect.t(unit)=?,
      ~stopped: bool=?,
      Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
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
  let footer:
    (
      ~globals: Globals.t,
      ~signal: event => Ui_effect.t(unit),
      ~inject: Update.t => Ui_effect.t(unit),
      ~selected: option(Selection.t),
      ~locked: bool,
      ~status: bool=?,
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
          | `JustTheorems
          | `NoResults
          | `NoTheorems
          | `StatusLine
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
