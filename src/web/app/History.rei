let capped_undo_stack_size: int;
/* How many of the newest entries on each stack keep evaluation results. */
let entries_with_results: int;
let slim_editor: Haz3lcore.Editor.t => Haz3lcore.Editor.t;
let slim_cell: (~drop_results: bool, CellEditor.Model.t) => CellEditor.Model.t;
let slim: (~drop_results: bool=?, Page.Model.t) => Page.Model.t;
module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = Page.Model.t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type change =
    | Added
    | Deleted
    | Replaced
    | Renamed;

  /* An edit follows its slide through position changes. While that slide
     is absent only the inverse of the same layout step can bring it back. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type scope =
    | Slide(int)
    | Hidden(Haz3lcore.Id.t)
    | Layout({
        change,
        before: int,
        after: int,
        id: Haz3lcore.Id.t,
      });

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type entry = {
    scope,
    state,
    focus: option(Haz3lcore.FocusEffect.snapshot),
    /* Only a removed slide has no live conversation to come back to. */
    removed: option((string, Agent.Persistent.t)),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: state,
    undo_stack: list(Updated.t(entry)),
    redo_stack: list(Updated.t(entry)),
  };
  let equal: (t, t) => bool;
  let load: unit => t;
  let reset: unit => t;
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Page.Update.t;
  let update:
    (
      ~import_log: string => unit,
      ~get_log_and: (string => unit) => unit,
      ~schedule_action: t => unit,
      t,
      Model.t
    ) =>
    Updated.t(Model.t);
  let calculate:
    (
      ~schedule_action: t => unit,
      ~is_edited: bool,
      ~dynamics: bool,
      Model.t
    ) =>
    Model.t;
};
module View: {
  let view:
    (
      ~get_log_and: (string => unit) => unit,
      ~inject: Update.t => Ui_effect.t(unit),
      Model.t,
      ~log_model: LogSidebar.Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
