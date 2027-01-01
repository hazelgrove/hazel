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
  /* The cell with its editor as an exercise mode stores it. The open drawers
     and their heights are the cell's, not the stored editor's. */
  let with_editor: (Haz3lcore.Editor.t, t) => t;
  let mounted_proofs: t => list(Util.Id.t);
  /* Whether an answer of the worker to this request is for the program as it
     now is. Everything that follows from a result waits on this. */
  let takes_answer: (int, t) => bool;
  let to_string: t => string;
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | MainEditor(CodeEditable.Update.t)
    | ResultAction(EvalResult.Update.t)
    | DrawerRows(Haz3lcore.CachedSyntax.owner, int);
  [@deriving eq]
  type mode =
    | Editable
    | ReadOnly
    | ProveOnly;
  let takes: (mode, ContextMenu.command) => bool;
  /* The editor for a cell that now takes this: a probe's open steps are closed
     if the cell would take neither a step nor the closing of them. */
  let without_rejected_steps: (mode, Haz3lcore.Editor.t) => Haz3lcore.Editor.t;
  let update:
    (~settings: Settings.t, ~mode: mode, t, Model.t) => Updated.t(Model.t);
  /* The run that the result's dynamics come from; Unsettled also while an
     edit's deferred statics are waiting. */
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
  let dynamics:
    (~tail: bool, ~toggle_tail: Ui_effect.t(unit)=?, Model.t) =>
    Virtual_dom.Vdom.Node.t;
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
      Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
