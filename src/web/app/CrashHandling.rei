type current_exception =
  | Update(string)
  | Calculate(string)
  | View(string);
let current_exception: ref(option(current_exception));
let last_known_good: ref(option(Logged.Model.t));
module Model: {
  [@deriving (sexp, yojson)]
  type state = Logged.Model.t;
  [@deriving (sexp, yojson)]
  type t = {model: state};
  let equal: (t, t) => bool;
  let load: unit => t;
};
module Update: {
  [@deriving (sexp, yojson)]
  type t = Logged.Update.t;
  let update:
    (
      ~import_log: ActionLog.Entry.s => unit,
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
      Model.t,
      Model.t
    ) =>
    Model.t;
};
module View: {
  let hsod_view:
    (
      ~title: string,
      ~msg: string,
      ~inject_backtrack: Ui_effect.t(unit),
      ~inject_rethrow: Ui_effect.t(unit)
    ) =>
    Util.WebUtil.Node.t;
  /* Page.View.follow_rows, for after each display */
  let follow_rows: Model.t => option(Update.t);
  let view:
    (
      ~get_log_and: (string => unit) => unit,
      ~inject: Update.t => Ui_effect.t(unit),
      Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
