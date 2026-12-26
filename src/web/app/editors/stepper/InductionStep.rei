[@deriving (show({ with_path: false }), sexp, yojson)]
type model'('stepper) = {
  scrut: CodeEditable.Model.t,
  cases: list(InductionCase.model'('stepper)),
  elab_scrut_raw: Util.Calc.saved(Language.Exp.t),
  elab_scrut_sub: Util.Calc.saved(Language.Exp.t),
  scrut_ty: Util.Calc.saved(Language.Typ.t),
  scrut_co_ctx: Util.Calc.saved(Language.CoCtx.t),
  result: Util.Calc.saved(Language.Exp.t),
  join_exp: Util.Calc.saved(Language.Exp.t),
  is_exhaustive: Util.Calc.saved(bool),
  validity: Util.Calc.saved(option(bool)),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent'('stepper) = {
  scrut: CodeEditable.Model.persistent,
  cases: list(InductionCase.persistent'('stepper)),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type action'('step) =
  | ScrutUpdate(CodeEditable.Update.t)
  | CaseUpdate(int, InductionCase.action'('step))
  | AddCase
  | RemoveCase(int);
[@deriving (show({ with_path: false }), sexp, yojson)]
type focus'('step) =
  | Scrut(CodeEditable.Selection.t)
  | Case(int, InductionCase.focus'('step));
let init: (~exp: Language.Exp.t=?, unit) => model'('a);
module F:
  (Stepper: StepInterface.STEPPER) =>
   {
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type model = model'(Stepper.model);
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type persistent = persistent'(Stepper.persistent);
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type action = action'(Stepper.action);
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type focus = focus'(Stepper.focus);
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
  };
