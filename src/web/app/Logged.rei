module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = History.Model.t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: state,
    future_log: list((float, History.Update.t)),
    past_log: list((float, History.Update.t)),
    replay_messages: list(string),
    replay_toggle: bool,
  };
  let equal: (t, t) => bool;
  let load: (~link: option(DeepLink.place)) => t;
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = History.Update.t;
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
      Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
