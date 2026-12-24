module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = Page.Model.t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type entry = {
    state,
    focus: option(Haz3lcore.FocusEffect.snapshot),
    full_import: bool,
    user_autoprobe: Haz3lcore.AutoProbe.t,
    stored_work: option(list((string, string))),
    gone_chats: list((string, Agent.Persistent.t)),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: state,
    undo_stack: list(Updated.t(entry)),
    redo_stack: list(Updated.t(entry)),
  };
  let equal: (t, t) => bool;
  let load: unit => t;
  let reset: (~font_metrics: FontMetrics.t=?, unit) => t;
};
module Update: {
  let keep_environment:
    (~from: Model.state, ~full_import: bool, Model.state) => Model.state;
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
