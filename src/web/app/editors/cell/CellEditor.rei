module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    editor: CodeEditable.Model.t,
    result: EvalResult.Model.t,
  };
  let mk: Haz3lcore.Editor.t => t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    editor: CodeEditable.Model.persistent,
    result: EvalResult.Model.persistent,
  };
  let persist: t => persistent;
  let unpersist: (~settings: 'a=?, persistent) => t;
  let from_persistent_zipper:
    (~root: Language.Sort.t, Haz3lcore.PersistentZipper.t) => persistent;
  let with_stitched_editor: (~clear_replay: bool, Haz3lcore.Editor.t, t) => t;
  let to_string: t => string;
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | MainEditor(CodeEditable.Update.t)
    | ResultAction(EvalResult.Update.t);
  let update_source:
    (
      ~settings: Settings.t,
      CodeEditable.Update.t,
      Haz3lcore.Editor.t,
      Model.t
    ) =>
    Updated.t((CodeEditable.Model.t, bool));
  let update: (~settings: Settings.t, t, Model.t) => Updated.t(Model.t);
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      ~autoprobe_mode: Haz3lcore.AutoProbe.t=?,
      ~tail_probe: bool=?,
      ~test_drawers: bool=?,
      ~proofs: Haz3lcore.AutoProbePerform.proofs=?,
      ~measured_drawers: Util.Id.Map.t(int)=?,
      ~is_edited: bool,
      ~statics_mode: StaticsMode.t=?,
      ~queue_worker: option(WorkerServer.Request.value => unit),
      ~stitch: Language.Exp.t => Language.Exp.t,
      ~ana: Language.Typ.t=?,
      Model.t
    ) =>
    Model.t;
};
module Selection: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | MainEditor
    | Result(EvalResult.Selection.t);
  let get_cursor_info:
    (~inject: Update.t => Ui_effect.t(unit), ~selection: t, Model.t) =>
    Cursor.cursor(Update.t);
  let jump_to_tile: (Util.Id.t, Model.t) => option((Update.t, t));
};
module View: {
  type event =
    | MakeActive(Selection.t);
  let view:
    (
      ~globals: Globals.t,
      ~signal: event => Ui_effect.t(unit),
      ~inject: Update.t => Ui_effect.t(unit),
      ~selected: option(Selection.t),
      ~caption: Virtual_dom.Vdom.Node.t=?,
      ~result_kind:
        [
          | `Custom(Virtual_dom.Vdom.Node.t)
          | `EvalResults
          | `JustTheorems
          | `NoResults
          | `NoTheorems
          | `TestResults
          | `TestSigilsOnly
          | `StatusLine
        ]
          =?,
      ~locked: bool=?,
      ~lines: bool=?,
      ~cull: bool=?,
      ~scroll_code: bool=?,
      Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
