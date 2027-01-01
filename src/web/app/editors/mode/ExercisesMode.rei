module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type exercise =
    | Code(CodeExerciseMode.Model.t)
    | Derivation(DerivationExerciseMode.Model.t)
    | Theorem(TheoremExerciseMode.Model.t);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: int,
    exercises: list(exercise),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type exercise_spec = Exercise.t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent_exercise =
    | PCode(CodeExerciseMode.Model.persistent)
    | PDerivation(DerivationExerciseMode.Model.persistent_exercise)
    | PTheorem(TheoremExerciseMode.Model.persistent);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type entries('a) = {
    cur_exercise: Haz3lcore.Id.t,
    exercise_data: list((Haz3lcore.Id.t, 'a)),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = entries(persistent_exercise);
  /* Once paired, every consumer sees the assignment and answer of the same kind. */
  type matched_answer =
    | CodeAnswer(CodeExercise.spec, CodeExerciseMode.Model.persistent)
    | DerivationAnswer(
        DerivationExercise.spec,
        DerivationExerciseMode.Model.persistent_exercise,
      )
    | TheoremAnswer(
        TheoremExercise.spec,
        TheoremExerciseMode.Model.persistent,
      );
  let match_answer:
    (exercise_spec, persistent_exercise) => option(matched_answer);
  let persist_exercise: exercise => persistent_exercise;
  let get_exercise_id: exercise => Haz3lcore.Id.t;
  let id_of_spec: exercise_spec => Haz3lcore.Id.t;
  let unpersist_exercise:
    (
      ~settings: 'a,
      ~instructor_mode: bool,
      exercise_spec,
      persistent_exercise
    ) =>
    exercise;
  let unpersist: (~settings: 'a, ~instructor_mode: bool, persistent) => t;
  let exercise_of_spec:
    (~settings: 'a, ~instructor_mode: bool, exercise_spec) => exercise;
  let get_current: t => exercise;
  let with_present_editing: (~live: option(t), t) => t;
  let get_exercise_module_name: exercise => string;
  let export_exercise_module: exercise => string;
  let export_transitionary_module: exercise => string;
  let get_editor: t => CodeEditable.Model.t;
  let get_problem_editors:
    (~instructor_mode: bool, t) =>
    list((option(string), list(CodeEditable.Model.t)));
};
module StoreExerciseKey: {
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
  let save_exercise: Model.exercise => unit;
  let init_exercise:
    (~settings: 'a, Model.exercise_spec, ~instructor_mode: bool) =>
    Model.exercise;
  let load_exercise:
    (
      ~settings: 'a,
      Haz3lcore.Id.t,
      Model.exercise_spec,
      ~instructor_mode: bool
    ) =>
    Model.persistent_exercise;
  let save: Model.t => unit;
  /* Saves what went off screen or changed there when `from` became the
     given model. */
  let save_left: (~from: Model.t, Model.t) => unit;
  /* Read the keys before decoding answers so both import and grading can
     identify an unreadable exercise. */
  let read_export: string => Model.entries(Sexplib.Sexp.t);
  let write_export: Model.persistent => string;
  let decode_exercise: Sexplib.Sexp.t => option(Model.persistent_exercise);
  let load: (~settings: 'a, ~instructor_mode: bool) => Model.persistent;
  let export: (~settings: 'a, ~instructor_mode: bool) => string;
  /* Passing the file and specs checks the version and reads the keys.
     Supplying settings and instructor mode commits the import. */
  let import:
    (
      ~report: string => unit=?,
      string,
      ~exercise_specs: list(Model.exercise_spec),
      ~settings: 'a,
      ~instructor_mode: bool
    ) =>
    unit;
  let reset: (~settings: 'a, ~instructor_mode: bool) => unit;
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | SwitchExercise(int)
    | Exercise(CodeExerciseMode.Update.t)
    | Derivation(DerivationExerciseMode.Update.t)
    | TheoremExercise(TheoremExerciseMode.Update.t)
    | ResetExercise
    | ExportModule
    | ExportSubmission
    | ExportTransitionary;
  let export_exercise_module: Model.t => unit;
  let export_transitionary: Model.t => unit;
  /* For the user who now has the page: what is left open of a probe's steps in
     a cell that no longer takes them is closed. */
  let without_rejected_steps: (~instructor_mode: bool, Model.t) => Model.t;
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
  type t =
    | Code(CodeExerciseMode.Selection.t)
    | Derivation(DerivationExerciseMode.Selection.t)
    | TheoremExercise(TheoremExerciseMode.Selection.t);
  let clamp: (~selection: t, Model.t) => t;
  let get_cursor_info:
    (
      ~settings: Settings.t,
      ~inject: Update.t => Ui_effect.t(unit),
      ~selection: t,
      Model.t
    ) =>
    Cursor.cursor(Update.t);
  let jump_to_tile:
    (~settings: Settings.t, Util.Id.t, Model.t) => option((Update.t, t));
  let get_derivation_info:
    (~selection: t, Model.t) => option(DrvGrading.VerifiedTree.info);
};
module View: {
  let view:
    (
      ~globals: Globals.t,
      ~take_focus: Selection.t => Virtual_dom__.Effect.t(unit),
      ~inject: Update.t => Virtual_dom__.Effect.t(unit),
      ~inject_explainthis:
        ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
      ~selection: option(Selection.t),
      Model.t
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
