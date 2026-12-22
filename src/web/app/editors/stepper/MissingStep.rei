module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type open_box =
    | AxiomsOpen(AxiomsBox.Model.t)
    | RewritesOpen({
        editor: CodeEditable.Model.t,
        cached_exp: Util.Calc.saved(Language.Exp.t),
        cached_result: option(bool),
      })
    | NoneOpen;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type assumptions = list(AssumptionBox.Model.t);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    next_steps: Util.Calc.saved(Language.EvaluatorStep.status),
    refls: Util.Calc.saved(list(Language.Exp.t)),
    selected_id: Util.Calc.saved(option(Haz3lcore.Id.t)),
    selected_exp: Util.Calc.saved(option(Language.Exp.t)),
    full_exp: Util.Calc.saved(Language.Exp.t),
    assumptions: Util.Calc.saved(option(assumptions)),
    open_box,
    cached_env: Util.Calc.saved(Language.Environment.t(Language.Exp.t)),
  };
  let init: t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = unit;
  let persist: t => persistent;
  let unpersist: persistent => t;
  let has_open_box: t => bool;
  let drop_caches: t => t;
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | ToggleAxioms
    | ProposeRewrite
    | UpdateResult(bool)
    | RewriteEditorAction(CodeEditable.Update.t)
    | AxiomBoxAction(AxiomsBox.Update.t);
  let update: (~settings: Settings.t, t, Model.t) => Updated.t(Model.t);
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      Util.Calc.t(Language.Exp.t),
      Util.Calc.t(Language.Statics.Map.t),
      Util.Calc.t(Language.SemanticCtx.t),
      Util.Calc.t(Language.EvaluatorStep.status),
      Model.t,
      Util.Calc.t(CodeSelectable.Model.t)
    ) =>
    Model.t;
};
module Selection: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | RewriteEditor(CodeEditable.Selection.t)
    | AxiomBoxSelection(AxiomsBox.Selection.t);
  let get_cursor_info:
    (~inject: Update.t => Ui_effect.t(unit), ~selection: t, Model.t) =>
    Cursor.cursor(Update.t);
};
module View: {
  type event =
    | AddInduction(option(Language.Exp.t))
    | AddForall
    | HideStepper
    | AddAxiomStep(string, int, Language.Exp.t, Util.Direction.t, string)
    | AddAlgebriteStep(int, Language.Exp.t, Language.Exp.t)
    | MakeActive(Selection.t)
    | TakeStep(int)
    | Refl(int);
  let get_segment_bounds:
    (~measured: Haz3lcore.Measured.t, Haz3lcore.Segment.t) =>
    option((int, int, Util.Point.row, int));
  let view_overlay:
    (
      ~globals: Globals.t,
      ~signal: event => Ui_effect.t(unit),
      ~inject: Update.t => Ui_effect.t(unit),
      ~editor: CodeSelectable.Model.t,
      ~selected: option(Selection.t),
      ~info_map: Language.Statics.Map.t,
      Model.t
    ) =>
    list(Util.WebUtil.Node.t);
  let view_justification:
    (
      ~globals: Globals.t,
      ~hide_stepper: Ui_effect.t(unit),
      ~undo: option(Ui_effect.t(unit)),
      ~is_toplevel: bool,
      Model.t
    ) =>
    Util.WebUtil.Node.t;
};
