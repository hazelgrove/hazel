/* The most steps on a stack. */
let capped_undo_stack_size: int;
/* How many of the newest entries on each stack keep statics and evaluation
   results. */
let entries_with_results: int;
let slim_editor: Haz3lcore.Editor.t => Haz3lcore.Editor.t;
let slim_cell: (~drop_results: bool, CellEditor.Model.t) => CellEditor.Model.t;
let slim: (~drop_results: bool=?, Page.Model.t) => Page.Model.t;
module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = Page.Model.t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type entry = {
    state,
    editor_key: string,
    focus: option(Haz3lcore.FocusEffect.snapshot),
    gone_chats: list((string, Agent.Persistent.t)),
    step: UndoStep.t,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: state,
    undo_stack: list(Updated.t(entry)),
    redo_stack: list(Updated.t(entry)),
    tail: option(UndoStep.tail),
  };
  let equal: (t, t) => bool;
  let load: unit => t;
  let reset: unit => t;
};
module Update: {
  let keep_environment: (~from: Model.state, Model.state) => Model.state;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Page.Update.t;
  /* `now` is when the action happened, in milliseconds. */
  let update:
    (
      ~import_log: string => unit,
      ~get_log_and: (string => unit) => unit,
      ~schedule_action: t => unit,
      ~now: float,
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
