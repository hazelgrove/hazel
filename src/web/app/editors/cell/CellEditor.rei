module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    editor: CodeEditable.Model.t,
    result: EvalResult.Model.t,
  };
  let mk: Haz3lcore.Editor.t => t;
  let dismiss_rename: t => t;
  let with_editor: (Haz3lcore.Editor.t, t) => t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    editor: CodeEditable.Model.persistent,
    result: EvalResult.Model.persistent,
  };
  let persist: t => persistent;
  let unpersist: (~settings: 'a=?, persistent) => t;
  let from_persistent_zipper:
    (~root: Language.Sort.t, Haz3lcore.PersistentZipper.t) => persistent;
  let to_string: t => string;
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | MainEditor(CodeEditable.Update.t)
    | ResultAction(EvalResult.Update.t)
    | DrawerRows(Haz3lcore.CachedSyntax.content, int);
  type mode =
    | Editable
    | ReadOnly
    | ProveOnly;
  let takes: (mode, ContextMenu.command) => bool;
  let update:
    (~settings: Settings.t, ~mode: mode, t, Model.t) => Updated.t(Model.t);
  let update_stitched:
    (
      ~settings: Settings.t,
      ~mode: mode,
      ~put: ('m, Model.t) => 'm,
      ~map_programs: ('m, (Model.t, Language.Exp.t) => Model.t) => 'm,
      t,
      Model.t,
      'm
    ) =>
    Updated.t('m);
  /* The run that the result's dynamics come from; Unsettled also while an
     edit awaits statics or the slide awaits newly placed probes. */
  let run: Model.t => Language.Dynamics.run;
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      ~autoprobe_mode: Haz3lcore.AutoProbe.t=?,
      ~tail_probe: bool=?,
      ~drawers: bool=?,
      ~is_edited: bool,
      ~statics_mode: StaticsMode.t=?,
      ~queue_worker: option(WorkerServer.Request.value => int),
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
    (
      ~inject: Update.t => Ui_effect.t(unit),
      ~selection: t,
      ~mode: Update.mode,
      Model.t
    ) =>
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
      ~mode: Update.mode,
      ~result_kind:
        [
          | `Custom(Virtual_dom.Vdom.Node.t)
          | `EvalResults
          | `StatusLine
          | `JustTheorems
          | `NoResults
          | `NoTheorems
          | `TestResults
          | `TestSigilsOnly
        ]
          =?,
      ~locked: bool=?,
      ~lines: bool,
      ~cull: bool=?,
      ~scroll_code: bool=?,
      ~escape: Util.Direction.t => Ui_effect.t(unit)=?,
      Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
