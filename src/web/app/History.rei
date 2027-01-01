module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = Page.Model.t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type snapshot = {
    page: state,
    group: int,
    focus: option(Haz3lcore.FocusEffect.snapshot),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type entry = Updated.t(snapshot);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: state,
    undo_stack: list(entry),
    redo_stack: list(entry),
    typing_group: int,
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
  type row = {
    label: string,
    steps: int,
  };
  let history_rows: (~undo: bool, list(Model.entry)) => (list(row), bool);
  let row_action: (~undo: bool, row) => Page.Update.t;
  let view:
    (
      ~log_model: LogSidebar.Model.t,
      ~get_log_and: (string => unit) => unit,
      ~inject: Update.t => Ui_effect.t(unit),
      Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
