module Model = CodeEditable.Model;
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Move(Haz3lcore.Action.move)
    | Select(Haz3lcore.Action.select)
    | Unselect
    | Copy;
  let update: (~settings: Settings.t, t, Model.t) => Updated.t(Model.t);
  let convert_action: CodeEditable.Update.t => option(t);
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      ~autoprobe_mode: Haz3lcore.AutoProbe.t=?,
      ~tail_probe: bool=?,
      ~test_drawers: bool=?,
      ~proofs: Haz3lcore.AutoProbePerform.proofs=?,
      ~is_edited: bool,
      ~statics_mode: StaticsMode.t=?,
      ~ctx: Language.Ctx.t=?,
      ~stitch: Language.Exp.t => Language.Exp.t,
      ~dynamics: Language.Dynamics.Map.t,
      ~is_dynamic_term: bool,
      ~ana: Language.Typ.t=?,
      CodeWithStatics.Model.t
    ) =>
    CodeWithStatics.Model.t;
};
module Selection: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = CodeEditable.Selection.t;
  let get_cursor_info:
    (
      ~inject: Update.t => Ui_effect.t(unit),
      ~selection: unit,
      CodeEditable.Model.t
    ) =>
    Cursor.cursor(Update.t);
};
module View: {
  type event = CodeEditable.View.event;
  let wrap_edit_mode:
    EditMode.t(Update.t, unit) => EditMode.t(CodeEditable.Update.t, unit);
  let view:
    (
      ~edit_mode: EditMode.t(Update.t, unit),
      ~globals: Globals.t,
      ~signal: CodeEditable.View.event => Ui_effect.t(unit),
      ~overlays: list(Virtual_dom.Vdom.Node.t)=?,
      ~lines: bool=?,
      ~cull: bool=?,
      ~dynamics: Language.Dynamics.Map.t,
      ~predicted_reuse: Language.EvaluatorState.incr_eval=?,
      ~pending_eval_ids: list(Util.Id.t)=?,
      ~show_active_eval: bool=?,
      ~expand_selection: bool=?,
      ~drawers: Haz3lcore.ProjectorBase.View.drawers=?,
      CodeEditable.Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
