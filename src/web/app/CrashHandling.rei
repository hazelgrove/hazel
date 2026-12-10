type current_exception =
  | Update(string)
  | Calculate(string)
  | View(string);
let last_exception: ref(option(exn));
let current_exception: ref(option(current_exception));
let last_known_good: ref(option(Logged.Model.t));
let set_last_exception: exn => unit;
let clear_last_exception: unit => unit;
let set_current_exception: current_exception => unit;
let clear_current_exception: unit => unit;
module Model: {
  [@deriving (sexp, yojson)]
  type state = Logged.Model.t;
  [@deriving (sexp, yojson)]
  type t = {model: state};
  let equal: ('a, 'a) => bool;
  let load: unit => t;
};
module Update: {
  [@deriving (sexp, yojson)]
  type t = Logged.Update.t;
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
  let view:
    (
      ~get_log_and: (string => unit) => unit,
      ~inject: Update.t => Ui_effect.t(unit),
      Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
