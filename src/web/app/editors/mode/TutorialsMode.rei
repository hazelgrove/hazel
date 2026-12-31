module Deferred: {
  type t = Lazy.t(TutorialMode.Model.t);
  let pp: (Ppx_deriving_runtime.Format.formatter, t) => unit;
  let sexp_of_t: t => Sexplib0.Sexp.t;
  let t_of_sexp: Sexplib0.Sexp.t => t;
  let yojson_of_t: t => Yojson.Safe.t;
  let t_of_yojson: Yojson.Safe.t => t;
};
module Exercise: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    title: string,
    model: Deferred.t,
  };
  let of_model: TutorialMode.Model.t => t;
};
module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: int,
    exercises: list(Exercise.t),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    cur_exercise: Haz3lcore.Id.t,
    exercise_data: list((Haz3lcore.Id.t, TutorialMode.Model.persistent)),
  };
  let unpersist: (~settings: 'a, ~instructor_mode: bool, persistent) => t;
  let get_current: t => TutorialMode.Model.t;
  let put_current: (t, TutorialMode.Model.t) => t;
  let paths: t => list(SlidePath.t);
  let titles: t => list(string);
};
module StoreTutorialKey: {
  type t = Haz3lcore.Id.t;
  let pp: (Ppx_deriving_runtime.Format.formatter, t) => unit;
  let show: t => string;
  let t_of_sexp: Sexplib0.Sexp.t => t;
  let sexp_of_t: t => Sexplib0.Sexp.t;
  let t_of_yojson: Yojson.Safe.t => t;
  let yojson_of_t: t => Yojson.Safe.t;
  let default: unit => t;
  let key: Store.key;
  let key_string: string;
  let serialize: t => string;
  let save: t => unit;
  let reset: unit => t;
  let load: unit => t;
  let export: unit => string;
  let import: string => unit;
};
module Store: {
  let save_exercise: TutorialMode.Model.t => unit;
  let init_exercise:
    (~settings: 'a, Tutorial.p(Haz3lcore.Zipper.t), ~instructor_mode: bool) =>
    TutorialMode.Model.t;
  let load_exercise:
    (Haz3lcore.Id.t, ~default: unit => TutorialMode.Model.persistent) =>
    TutorialMode.Model.persistent;
  let save: Model.t => unit;
  /* Saves what went off screen or changed there when `from` became the
     given model. */
  let save_left: (~from: Model.t, Model.t) => unit;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type exercise_export = Model.persistent;
  let load: unit => Model.persistent;
  let export: (~settings: 'a, ~instructor_mode: bool) => string;
  let prepare_import:
    (
      ~settings: 'a,
      string,
      ~tutorial_lessons: list(TutorialText.lesson),
      ~instructor_mode: bool
    ) =>
    Store.prepared;
  let import:
    (
      ~settings: 'a,
      string,
      ~tutorial_lessons: list(TutorialText.lesson),
      ~instructor_mode: bool
    ) =>
    unit;
  let reset: (~settings: 'a, ~instructor_mode: bool) => unit;
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | SwitchExercise(int)
    | Tutorial(TutorialMode.Update.t)
    | ExportModule
    | ExportSubmission
    | ExportTransitionary;
  let export_exercise_module: Model.t => unit;
  let export_transitionary: Model.t => unit;
  let update:
    (~globals: Globals.t, ~schedule_action: 'a, t, Model.t) =>
    Updated.t(Model.t);
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      ~autoprobe_mode: Haz3lcore.AutoProbe.t,
      ~is_edited: bool,
      ~schedule_action: t => unit,
      Model.t
    ) =>
    Model.t;
};
module Selection: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = TutorialMode.Selection.t;
  let get_cursor_info:
    (
      ~inject: Update.t => Ui_effect.t(unit),
      ~selection: TutorialMode.Selection.t,
      Model.t
    ) =>
    Cursor.cursor(Update.t);
  let jump_to_tile:
    (~settings: Settings.t, Util.Id.t, Model.t) => option((Update.t, t));
};
module View: {
  let view:
    (
      ~globals: Globals.t,
      ~inject: Update.t => Virtual_dom__.Effect.t(unit),
      Model.t,
      ~signal: TutorialMode.View.event => Virtual_dom__.Effect.t(unit),
      ~inject_explainthis:
        ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
      ~selection: option(TutorialMode.Selection.t)
    ) =>
    list(Virtual_dom.Vdom.Node.t);
  let file_menu:
    (
      ~globals: Globals.t,
      ~inject: Update.t => Virtual_dom__.Effect.t(unit),
      Model.t
    ) =>
    list(Util.WebUtil.Node.t);
  let instructor_toggle:
    (
      ~inject: Globals.Update.t => Virtual_dom__.Effect.t(unit),
      ~instructor_mode: bool
    ) =>
    list(Virtual_dom.Vdom.Node.t);
  let top_bar:
    (
      ~globals: Globals.t,
      ~inject: Update.t => Virtual_dom__.Effect.t(unit),
      Model.t
    ) =>
    list(Virtual_dom.Vdom.Node.t);
};
