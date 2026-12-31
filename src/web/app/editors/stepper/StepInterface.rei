module type STEP = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type focus;
  let persist: model => persistent;
  let unpersist: persistent => model;

  /* The model without what [calculate] rebuilds, keeping what the user did. */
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
module type STEPPER = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type focus;
  let init: model;
  let persist: model => persistent;
  let unpersist: persistent => model;

  /* The model without what [calculate] rebuilds, keeping what the user did. */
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
};
