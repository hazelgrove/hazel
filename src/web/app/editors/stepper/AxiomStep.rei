[@deriving (show({ with_path: false }), sexp, yojson)]
type model'('stepper) = {
  name: string,
  at_idx: int,
  at_exp: Language.Exp.t,
  direction: Util.Direction.t,
  equality: string,
  next_exp: Util.Calc.saved(Language.Exp.t),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent'('stepper) = {
  name: string,
  at_idx: int,
  at_exp: Language.Exp.t,
  direction: Util.Direction.t,
  equality: string,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type action'('step) =
  |;
[@deriving (show({ with_path: false }), sexp, yojson)]
type focus'('step) =
  |;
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
