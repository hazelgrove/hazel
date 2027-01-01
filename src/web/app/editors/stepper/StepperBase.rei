type step_kind_model =
  | SingleStep(SingleStep.model'(step_model))
  | InductionStep(InductionStep.model'(step_model))
  | ForallStep(ForallStep.model'(step_model))
  | MissingStep(MissingStep.Model.t)
  | AxiomStep(AxiomStep.model'(step_model))
  | AlgebriteStep(AlgebriteStep.model'(step_model))
[@deriving (show({ with_path: false }), sexp, yojson)]
and step_model = {
  width: int,
  expr: Util.Calc.saved(Language.Exp.t),
  editor: Util.Calc.saved(CodeSelectable.Model.t),
  step_kind: step_kind_model,
  next_step: option(step_model),
  hidden: Util.Calc.saved(bool),
  proof_validity: Util.Calc.saved(option(bool)),
  editor_info_map: Util.Calc.saved(Language.Statics.Map.t),
};
let init_step: step_model;
type persistent_step_kind =
  | SingleStep(SingleStep.persistent'(persistent_step))
  | InductionStep(InductionStep.persistent'(persistent_step))
  | ForallStep(ForallStep.persistent'(persistent_step))
  | MissingStep(MissingStep.Model.persistent)
  | AxiomStep(AxiomStep.persistent'(persistent_step))
  | AlgebriteStep(AlgebriteStep.persistent'(persistent_step))
[@deriving (show({ with_path: false }), sexp, yojson)]
and persistent_step = {
  step_kind: persistent_step_kind,
  next_step: option(persistent_step),
};
type step_kind_action =
  | SingleStep(SingleStep.action'(step_action))
  | InductionStep(InductionStep.action'(step_action))
  | ForallStep(ForallStep.action'(step_action))
  | MissingStep(MissingStep.Update.t)
  | AxiomStep(AxiomStep.action'(step_action))
  | AlgebriteStep(AlgebriteStep.action'(step_action))
[@deriving (show({ with_path: false }), sexp, yojson)]
and step_action =
  | Resize(int)
  | StepKindAction(step_kind_action)
  | EditorAction(CodeSelectable.Update.t)
  | NextStep(step_action)
  | RemoveStep
  | StepForward(int)
  | AddInduction(option(Language.Exp.t))
  | AddForall
  | AddAxiomStep(string, int, Language.Exp.t, Util.Direction.t, string)
  | AddAlgebriteStep(int, Language.Exp.t, Language.Exp.t);
type step_kind_focus =
  | SingleStep(SingleStep.focus'(step_focus))
  | InductionStep(InductionStep.focus'(step_focus))
  | ForallStep(ForallStep.focus'(step_focus))
  | MissingStep(MissingStep.Selection.t)
  | AxiomStep(AxiomStep.focus'(step_focus))
  | AlgebriteStep(AlgebriteStep.focus'(step_focus))
[@deriving (show({ with_path: false }), sexp, yojson)]
and step_focus =
  | StepKindFocus(step_kind_focus)
  | Here(CodeSelectable.Selection.t)
  | Next(step_focus);
module rec StepKind: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = step_kind_model;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = persistent_step_kind;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = step_kind_action;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type focus = step_kind_focus;
  let persist: model => persistent;
  let unpersist: persistent => model;
  let drop_caches: model => model;
  let update: (~settings: Settings.t, action, model) => Updated.t(model);
  let calculate:
    (
      ~settings: Util.Calc.t(Language.CoreSettings.t),
      ~hidden: Util.Calc.saved(bool),
      ~exp: Util.Calc.t(Language.Exp.t),
      ~ctx: Util.Calc.t(Language.SemanticCtx.t),
      ~editor: Util.Calc.t(CodeSelectable.Model.t),
      ~info_map: Util.Calc.t(Language.Statics.Map.t),
      ~ana: Util.Calc.t(Language.Typ.t),
      model
    ) =>
    option(
      (
        model,
        Util.Calc.t(bool),
        option(Util.Calc.t(Language.Exp.t)),
        Util.Calc.t(option(bool)),
      ),
    );
  let get_cursor_info:
    (~inject: action => Ui_effect.t(unit), ~focus: focus, model) =>
    Cursor.cursor(action);
  let view_justification:
    (
      ~globals: Globals.t,
      ~focus: option(focus),
      ~inject: action => Ui_effect.t(unit),
      ~take_focus: focus => Ui_effect.t(unit),
      ~hide_stepper: Ui_effect.t(unit),
      ~undo: option(Ui_effect.t(unit)),
      ~is_toplevel: bool,
      model
    ) =>
    Util.WebUtil.Node.t;
  let view_content:
    (
      ~globals: Globals.t,
      ~focus: option(focus),
      ~inject: action => Ui_effect.t(unit),
      ~take_focus: focus => Ui_effect.t(unit),
      ~hide_stepper: Ui_effect.t(unit),
      ~undo: option(Ui_effect.t(unit)),
      ~is_toplevel: bool,
      model
    ) =>
    list(Util.WebUtil.Node.t);
  let is_missing_step: step_kind_model => bool;
}

and Stepper: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = step_model;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = persistent_step;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = step_action;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type focus = step_focus;
  let init: model;
  let persist: model => persistent;
  let unpersist: persistent => model;
  let drop_caches: model => model;
  let update: (~settings: Settings.t, action, model) => Updated.t(model);
  let calculate:
    (
      ~settings: Util.Calc.t(Language.CoreSettings.t),
      ~exp: Util.Calc.t(Language.Exp.t),
      ~ctx: Util.Calc.t(Language.SemanticCtx.t),
      ~ana: Util.Calc.t(Language.Typ.t),
      model
    ) =>
    (model, Util.Calc.t(Language.Exp.t), Util.Calc.t(option(bool)));
  let get_cursor_info:
    (~inject: action => Ui_effect.t(unit), ~focus: focus, model) =>
    Cursor.cursor(action);
  let view:
    (
      ~globals: Globals.t,
      ~take_focus: focus => Ui_effect.t(unit),
      ~inject: action => Ui_effect.t(unit),
      ~hide_stepper: Ui_effect.t(unit),
      ~focus: option(focus),
      ~is_toplevel: bool,
      model
    ) =>
    list(Util.WebUtil.Node.t);
  let this_step_shown:
    (~settings: Language.CoreSettings.t, step_model) => bool;
  let get_validity: step_model => option(bool);
};
