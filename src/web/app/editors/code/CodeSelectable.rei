module Model = CodeEditable.Model;
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Move(Haz3lcore.Action.move)
    | Select(Haz3lcore.Action.select)
    | Unselect
    | Copy
    | ContextMenu(ContextMenu.Model.action);
  let update: (~settings: Settings.t, t, Model.t) => Updated.t(Model.t);
  let convert_action: CodeEditable.Update.t => option(t);
  let takes_command: ContextMenu.command => bool;
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      ~autoprobe_mode: Haz3lcore.AutoProbe.t=?,
      ~tail_probe: bool=?,
      ~is_edited: bool,
      ~statics_mode: StaticsMode.t=?,
      ~ctx: Language.Ctx.t=?,
      ~stitch: Language.Exp.t => Language.Exp.t,
      ~dynamics: Language.Dynamics.Map.t,
      ~run: Language.Dynamics.run,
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
      ~lines: bool,
      ~cull: bool=?,
      ~dynamics: Language.Dynamics.Map.t,
      ~drawer:
        Haz3lcore.ProjectorBase.info => option(Virtual_dom.Vdom.Node.t)=?,
      ~proofs: list((Util.Id.t, Virtual_dom.Vdom.Node.t))=?,
      ~incr_eval: Language.EvaluatorState.incr_eval=?,
      ~pending_eval_ids: Language.EvalWorklist.t=?,
      ~show_active_eval: bool=?,
      ~expand_selection: bool=?,
      CodeEditable.Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
