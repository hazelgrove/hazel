[@deriving (show({ with_path: false }), sexp, yojson)]
type model'('stepper) = {
  pattern: CodeEditable.Model.t,
  elab_pattern: Util.Calc.saved(Language.Pat.t),
  inner_exp: Util.Calc.saved(Language.Exp.t),
  step: 'stepper,
  last_exp: Util.Calc.saved(Language.Exp.t),
  inner_ctx: Util.Calc.saved(Language.SemanticCtx.t),
  hypotheses: Util.Calc.saved(list((Language.Binding.t, Language.Exp.t))),
  constraint_: Util.Calc.saved(option(Language.Coverage.Constraint.t)),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent'('stepper) = {
  pattern: CodeEditable.Model.persistent,
  stepper: 'stepper,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type action'('stepper) =
  | PatternUpdate(CodeEditable.Update.t)
  | StepUpdate('stepper);
[@deriving (show({ with_path: false }), sexp, yojson)]
type focus'('stepper) =
  | Pattern(CodeSelectable.Selection.t)
  | Stepper('stepper);
module F:
  (Stepper: StepInterface.STEPPER) =>
   {
    type model = model'(Stepper.model);
    type persistent = persistent'(Stepper.persistent);
    type action = action'(Stepper.action);
    type focus = focus'(Stepper.focus);
    let init: model'(Stepper.model);
    let persist: model => persistent'(Stepper.persistent);
    let unpersist: persistent => model'(Stepper.model);
    let drop_caches: model => model'(Stepper.model);
    let update:
      (~settings: Settings.t, action, model) =>
      Updated.t(model'(Stepper.model));
    let calculate:
      (
        ~settings: Util.Calc.t(Language.CoreSettings.t),
        ~elab_scrut: Util.Calc.t(Language.Exp.t),
        ~scrut_co_ctx: Util.Calc.t(Language.CoCtx.t),
        ~scrut_ty: Util.Calc.t(Language.Typ.t),
        ~exp: Util.Calc.t(Language.Exp.t),
        ~ctx: Util.Calc.t(Language.SemanticCtx.t),
        ~info_map: Util.Calc.t(Language.Statics.Map.t),
        ~ana: Util.Calc.t(Language.Typ.t),
        model
      ) =>
      (
        model'(Stepper.model),
        Util.Calc.t(option(Language.Coverage.Constraint.t)),
        Util.Calc.t(option(bool)),
      );
    let get_cursor_info:
      (
        ~inject: action'(Stepper.action) => Ui_effect.t(unit),
        ~focus: focus,
        model
      ) =>
      Cursor.cursor(action'(Stepper.action));
    let view:
      (
        ~globals: Globals.t,
        ~focus: option(focus),
        ~inject: action => Ui_effect.t(unit),
        ~take_focus: focus => Ui_effect.t(unit),
        ~hide_stepper: Ui_effect.t(unit),
        ~remove_case: Ui_effect.t(unit),
        model
      ) =>
      Util.WebUtil.Node.t;
  };
