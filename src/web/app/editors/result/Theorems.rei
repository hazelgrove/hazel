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
    focus: option((int, StepperView.Focus.t)),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {thm_map: Language.Id.Map.t(persistent_theorem)};
  let init: t;
  let persist: t => persistent;
  let unpersist: persistent => t;
  /* (proven, all) */
  let get_score: t => option((float, float));
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | TheoremUpdate(int, StepperView.Update.t)
    | TheoremFocus(option((int, StepperView.Focus.t)));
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
type group = list((int, Language.Id.t));
let groups:
  (~measured: Haz3lcore.Measured.t, Model.t) => list((Language.Id.t, group));
let rows:
  (
    ~measured: Haz3lcore.Measured.t,
    ~settings: Language.CoreSettings.t,
    Model.t
  ) =>
  Language.Id.Map.t(int);
module View: {
  /* One theorem's proof, for its drawer. */
  let view_one:
    (
      ~globals: Globals.t,
      ~inject: Update.t => Ui_effect.t(unit),
      Model.t,
      (int, Language.Id.t)
    ) =>
    option(Virtual_dom.Vdom.Node.t);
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
