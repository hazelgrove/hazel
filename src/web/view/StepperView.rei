module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    cached_elab_subst: Util.Calc.saved(Language.Exp.t),
    root: StepperBase.step_model,
  };
  let init: t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {root: StepperBase.persistent_step};
  let persist: t => persistent;
  let unpersist: persistent => t;
  let drop_caches: t => t;
  let get_validity: t => option(bool);
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = StepperBase.step_action;
  /* Takes back the last step shown. */
  let undo: Model.t => option(t);
  let update:
    (~settings: Settings.t, StepperBase.Stepper.action, Model.t) =>
    Updated.t(Model.t);
  let calculate:
    (
      ~settings: Util.Calc.t(Language.CoreSettings.t),
      ~ctx: Util.Calc.t(Language.SemanticCtx.t),
      Util.Calc.t(Language.Exp.t),
      ~ana: Util.Calc.t(Language.Typ.t)=?,
      Model.t
    ) =>
    Model.t;
};
module Focus: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = StepperBase.step_focus;
  let get_cursor_info:
    (
      ~inject: StepperBase.Stepper.action => Ui_effect.t(unit),
      ~focus: t,
      Model.t
    ) =>
    Cursor.cursor(Update.t);
};
module View: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type event =
    | MakeActive(Focus.t)
    | HideStepper;
  let view:
    (
      ~globals: Globals.t,
      ~signal: event => Ui_effect.t(unit),
      ~inject: Update.t => Ui_effect.t(unit),
      ~selected: option(Focus.t),
      ~is_toplevel: bool=?,
      Model.t
    ) =>
    list(Virtual_dom.Vdom.Node.t);
};

/* Rows occupied by the visible steps. */
let rows: (~settings: Language.CoreSettings.t, Model.t) => int;
