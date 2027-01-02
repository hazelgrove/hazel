module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type theorem = {
    name: string,
    ctx: Util.Calc.saved(Language.Ctx.t),
    env: Util.Calc.saved(Language.Environment.t(Language.Exp.t)),
    sem_ctx: Util.Calc.saved(Language.SemanticCtx.t),
    goal_exp: Util.Calc.saved(Language.Exp.t),
    stepper_view: StepperView.Model.t,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent_theorem = {stepper_view: StepperView.Model.persistent};
  let theorem_init: string => theorem;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    thm_map: Language.Id.Map.t(theorem),
    thms: Util.Calc.saved(list(Language.Id.t)),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {thm_map: Language.Id.Map.t(persistent_theorem)};
  let init: t;
  let persist: t => persistent;
  let same_persisted: (t, t) => bool;
  let unpersist: persistent => t;
  let get_score: t => option((float, float));
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | TheoremUpdate(int, StepperView.Update.t);
  let update: (~settings: Settings.Model.t, t, Model.t) => Updated.t(Model.t);
  let calculate:
    (
      ~settings: Util.Calc.t(Language.CoreSettings.t),
      ~statics: Util.Calc.t(Haz3lcore.CachedStatics.t),
      ~dynamics: Util.Calc.t(option(Language.Dynamics.t)),
      Model.t
    ) =>
    Model.t;
};
module Focus: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = (int, StepperView.Focus.t);
  let get_cursor_info:
    (~inject: Update.t => Ui_effect.t(unit), ~focus: t, Model.t) =>
    Cursor.cursor(Update.t);
};
module View: {
  let view:
    (
      ~globals: Globals.t,
      ~take_focus: Focus.t => Ui_effect.t(unit),
      ~inject: Update.t => Ui_effect.t(unit),
      ~selected: option(Focus.t),
      Model.t
    ) =>
    list(Util.WebUtil.Node.t);
};
