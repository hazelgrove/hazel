module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type display =
    | Evaluation(
        Util.Calc.saved(option((Language.Exp.t, CodeSelectable.Model.t))),
      )
    | Stepper(StepperView.Model.t);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type settled = {
    failed: option(Language.ProgramResult.error),
    value: option(Language.Exp.t),
    probes: Language.Sample.Map.t,
  };
  let settle:
    (
      option(settled),
      Language.ProgramResult.t(Language.Exp.t),
      Language.Sample.Map.t
    ) =>
    option(settled);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    cached_settings: Util.Calc.saved(Language.CoreSettings.t),
    elab: Util.Calc.saved(Language.Exp.t),
    cached_targets: Util.Calc.saved(Language.Sample.targets),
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
    settled: option(settled),
    asked: option(int),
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
  let persist: t => persistent;
  let unpersist: persistent => t;
  let probe_results: t => option(Language.Sample.Map.t);
  let test_results: t => option(Language.TestResults.t);
  type stop =
    | Stuck(Language.Exp.t)
    | Failed(Language.ProgramResult.error);
  let stopped: (~tail: option(Util.Id.t), t) => option(stop);
  let dynamics: (~tail: option(Util.Id.t)=?, t) => Language.Dynamics.Map.t;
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
  let pending_eval_ids: t => Language.EvalWorklist.t;
  let takes_answer: (int, t) => bool;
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
    | StartStreamingEval
    | MergeStreamingEval(Language.IncrEval.outbox(Language.EvaluatorState.t))
    /* Each worker action carries the number of the request it answers. */
    | Answer(int, t)
    | TheoremsAction(Theorems.Update.t);
  let applies_to_read_only: t => bool;
  let update: (~settings: Settings.t, t, Model.t) => Updated.t(Model.t);
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      ~queue_worker: option(WorkerServer.Request.value => int),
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
  let stopped_view:
    (~globals: Globals.t, Model.stop) => Virtual_dom.Vdom.Node.t;
  let dynamics:
    (
      ~tail: bool=?,
      ~toggle_tail: Ui_effect.t(unit)=?,
      ~stopped: bool=?,
      Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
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
          | `TestResults
          | `TestSigilsOnly
          | `StatusLine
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
