module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    editor: CodeSelectable.Model.t,
    taken_steps: list(Haz3lcore.Id.t),
    next_steps: list(Haz3lcore.Id.t),
    refls: list(Haz3lcore.Id.t),
  };
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = CodeSelectable.Update.t;
};
module Selection: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = CodeSelectable.Selection.t;
  let get_cursor_info:
    (
      ~inject: CodeSelectable.Update.t => Ui_effect.t(unit),
      ~selection: unit,
      CodeEditable.Model.t
    ) =>
    Cursor.cursor(CodeSelectable.Update.t);
};
module View: {
  type event =
    | MakeActive
    | TakeStep(int)
    | Refl(int);
  let deco:
    (
      ~syntax: Haz3lcore.CachedSyntax.t,
      ~font_metrics: FontMetrics.t,
      ~inject: Update.t => Ui_effect.t(unit),
      ~selected_id: option(Haz3lcore.Id.t),
      event => Ui_effect.t(unit),
      Model.t
    ) =>
    list(Util.WebUtil.Node.t);
  let view:
    (
      ~globals: Globals.t,
      ~inject: Update.t => Virtual_dom.Vdom.Effect.t(unit),
      ~signal: event => Ui_effect.t(unit),
      ~overlays: list(Util.WebUtil.Node.t)=?,
      ~selected: bool,
      ~selected_id: option(Haz3lcore.Id.t),
      ~_dynamics: Language.Dynamics.Map.t=?,
      Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
