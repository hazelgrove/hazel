[@deriving (show({ with_path: false }), sexp, yojson)]
type selection = Editors.Selection.t;
module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    globals: Globals.Model.t,
    editors: Editors.Model.t,
    explain_this: ExplainThisModel.t,
    selection,
  };
  let equal: (t, t) => bool;
  /* The current lesson's reference panel, if in Tutorial and it has one. */
  let tutorial_reference_of:
    Editors.Model.t => option(TutorialReferencePanel.context);
  let with_meta_down: (bool, t) => t;
  let with_live: (Globals.Live.t, t) => t;
  let keep_environment: (~live_rows: bool=?, ~from: t, t) => t;
  let reset: unit => t;
};
module Store: {
  type phase =
    | Idle
    | Reading
    | Saving;
  let phase: ref(phase);
  let load: unit => Model.t;
  let save: (~autosave: bool=?, Model.t) => unit;
  /* Saves the page, then downloads all that is saved. */
  let export_submission:
    (~get_log_and: (string => unit) => unit, Model.t, ~filename: string) =>
    unit;
};
module Update: {
  let get_editor: Model.t => CodeEditable.Model.t;
  let get_problem_editors:
    Model.t => list((option(string), list(CodeEditable.Model.t)));
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type benchmark_action =
    | Start
    | Finish;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Globals(Globals.Update.t)
    | Editors(Editors.Update.t)
    | ExplainThis(ExplainThisUpdate.update)
    | MakeActive(selection)
    | Benchmark(benchmark_action)
    | ImportFinished(bool)
    | Refresh
    | Start
    | Save;
  let equal: (t, t) => bool;
  let schedule_reply: (t => unit, t) => unit;
  let read_import:
    (
      Js_of_ocaml.Js.t(Js_of_ocaml.File.file),
      option(string) => unit,
      Model.t
    ) =>
    Model.t;
  let finish_import: (~schedule_action: t => unit, ~replaced: bool) => unit;
  let update_global:
    (
      ~import_log: string => unit,
      ~schedule_action: t => unit,
      ~globals: Globals.Model.t,
      Globals.Update.t,
      Model.t
    ) =>
    Updated.t(Model.t);
  let update_model:
    (
      ~import_log: string => unit,
      ~get_log_and: (string => unit) => unit,
      ~schedule_action: t => unit,
      t,
      Model.t
    ) =>
    Updated.t(Model.t);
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
module Selection: {
  type t = selection;
  let get_cursor_info:
    (~inject: Update.t => Ui_effect.t(unit), ~selection: t, Model.t) =>
    Cursor.cursor(Editors.Update.t);
};
module View: {
  let handlers:
    (~inject: Update.t => Ui_effect.t(unit), Model.t) =>
    list(Virtual_dom.Vdom.Attr.t);
  let nut_menu:
    (
      ~globals: Globals.t,
      ~inject: Editors.Update.t => Virtual_dom__.Effect.t(unit),
      ~editors: Editors.Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
  let build_info_view: Virtual_dom.Vdom.Node.t;
  let top_bar:
    (
      ~globals: Globals.t,
      ~inject: Update.t => Ui_effect.t(unit),
      ~editors: Editors.Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
  /* The action that brings the visible rows up to date, if they are tracked
     and other ones are on the screen */
  let follow_rows: Model.t => option(Update.t);
  let main_view:
    (
      ~get_log_and: (string => unit) => unit,
      ~log_model: LogSidebar.Model.t,
      ~inject: Update.t => Ui_effect.t(unit),
      ~cursor: Cursor.cursor(Editors.Update.t),
      Model.t
    ) =>
    list(Virtual_dom.Vdom.Node.t);
  let view:
    (
      ~log_model: LogSidebar.Model.t,
      ~get_log_and: (string => unit) => unit,
      ~inject: Update.t => Ui_effect.t(unit),
      Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
