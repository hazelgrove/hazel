module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type mode =
    EditorMode.t = | Scratch | Documentation | Exercises | Config | Tutorial;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Scratch(ScratchMode.Model.t)
    | Documentation(ScratchMode.Model.t)
    | Exercises(ExercisesMode.Model.t)
    | Config(ConfigurationMode.Model.t)
    | Tutorial(TutorialsMode.Model.t);
  let mode_of: t => mode;
  /* `model` as an undo entry holds it, with none of the assistant's state. */
  let without_chats: t => t;
  /* `model`, from the undo history, with the assistant of each slide as it is
     now; `from` is what the page shows. */
  let with_present_chats: (~from: t, t) => t;
  /* `model`, from the undo history, with the header editors of its exercises
     open or closed as they are now; `from` is what the page shows. */
  let with_present_editing: (~from: t, t) => t;
  /* Whether two pages have the same slides with chats on screen and in
     memory. */
  let same_chat_slides: (t, t) => bool;
  /* Whether a mode's list of slides is unchanged. */
  let same_slide_names: (t, t) => bool;
  /* The slides of `from` that `model`, in the same mode, no longer has, with
     their chats; and `model` with such chats put back. */
  let gone_chats: (~from: t, t) => list((string, Agent.Persistent.t));
  let with_chats: (list((string, Agent.Persistent.t)), t) => t;
  let mode_string: t => string;
  let supports_viewport_culling: t => bool;
  let editor_key: t => string;
  let open_content: t => option((string, string, string));
  let extra_main_classes: t => list(string);
  let map_editors:
    (
      ~editor: Haz3lcore.Editor.t => Haz3lcore.Editor.t=?,
      ~cell: CellEditor.Model.t => CellEditor.Model.t=?,
      t
    ) =>
    t;
};
module StoreMode: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Model.mode;
  let key_string: string;
  let default: unit => Model.mode;
  let serialize: t => string;
  let deserialize: (string, t) => t;
  let save: t => unit;
  let load: unit => t;
};
module Store: {
  let scratch_defaults: unit => (int, list(string));
  let doc_defaults: unit => (int, list(string));
  let load_scratch:
    (~settings: Language.CoreSettings.t) => ScratchMode.Model.t;
  let load_documentation: (~settings: 'a) => ScratchMode.Model.t;
  let load_config: (~settings: 'a) => ConfigurationMode.Model.t;
  let load:
    (~settings: Language.CoreSettings.t, ~instructor_mode: bool) => Model.t;
  let save: (~autosave: bool=?, ~instructor_mode: bool, Model.t) => unit;
  /* Saves what left the screen when `from` became the given model. */
  let save_left: (~instructor_mode: bool, ~from: Model.t, Model.t) => unit;
  /* Saves all lessons with their hidden tests. */
  let save_lessons: Model.t => unit;
  /* The list of slides, and the one on screen. */
  let save_slides: Model.t => unit;
  /* See ScratchMode.Persist.save_chats. */
  let save_chats: Model.t => unit;
  let reset:
    (~settings: Language.CoreSettings.t, ~instructor_mode: bool) => Model.t;
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | SwitchMode(Model.mode)
    | ShowConfig(ConfigurationMode.Model.config_type)
    | Scratch(ScratchMode.Update.t)
    | Configuration(ConfigurationMode.Update.t)
    | Tutorial(TutorialsMode.Update.t)
    | Exercises(ExercisesMode.Update.t);
  let update:
    (
      ~globals: Globals.t,
      ~schedule_action: t => unit,
      ~schedule_global: Globals.Update.t => unit,
      t,
      Model.t
    ) =>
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
    | Scratch(ScratchMode.Selection.t)
    | Exercises(ExercisesMode.Selection.t)
    | Tutorial(TutorialMode.Selection.t)
    | Configuration(ConfigurationMode.Selection.t)
    | Assistant;
  /** `selection`, moved to an existing cell if an edit removed its own. */
  let clamp: (~selection: t, Model.t) => t;
  let get_cursor_info:
    (~inject: Update.t => Ui_effect.t(unit), ~selection: t, Model.t) =>
    Cursor.cursor(Update.t);
  let jump_to_tile:
    (~settings: Settings.t, Util.Id.t, Model.t) => option((Update.t, t));
  let default_selection: Model.t => t;
  let get_derivation_info:
    (~selection: t, Model.t) => option(DrvGrading.VerifiedTree.info);
};
module View: {
  type signal =
    | MakeActive(Selection.t);
  let view:
    (
      ~globals: Globals.t,
      ~selection: option(Selection.t),
      ~signal: signal => Virtual_dom__.Effect.t(unit),
      ~inject: Update.t => Virtual_dom__.Effect.t(unit),
      ~inject_explainthis:
        ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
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
  let top_bar:
    (
      ~globals: Globals.t,
      ~inject: Update.t => Virtual_dom__.Effect.t(unit),
      ~editors: Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
