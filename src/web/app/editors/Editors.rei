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
  let mode_string: t => string;
  let code_slide: t => option(ScratchMode.Scratchpad.code);
  let open_editors:
    t =>
    option((Util.Id.t, CodeEditable.Model.t, list(CodeEditable.Model.t)));
  let tracks_visible_rows: (~settings: Settings.t, t) => bool;
  let active_cell: t => option(Util.Id.t);
  let editor_key: t => string;
  let extra_main_classes: t => list(string);
  /* For cache maintenance only. The store treats each mapped slide as the
     same version, so these functions must preserve all saved edits. */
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
  let save: (~autosave: bool=?, Model.t) => unit;
  let link_followed: Model.t => unit;
  /* Saves what left the screen when `from` became the given model. */
  let save_left: (~from: Model.t, Model.t) => unit;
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
      ~apply_settings: Settings.Update.t => unit,
      t,
      Model.t
    ) =>
    Updated.t(Model.t);
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      ~autoprobe_mode: Haz3lcore.AutoProbe.t,
      ~tail_probe: bool=?,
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
  let fits: (~switched: bool=?, t, Model.t) => bool;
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
