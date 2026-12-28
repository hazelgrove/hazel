module Scratchpad: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type code = {
    stack: CellStack.t,
    editor: CellEditor.Model.t,
    agent: Agent.Model.t,
    outline:
      [@opaque] [@sexp.opaque] [@yojson.opaque] Lazy.t(OutlineControl.t),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type kind =
    | Code(code)
    | Drv(DerivationExerciseMode.Model.t);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    name: string,
    kind,
    dormant: bool,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type code_persistent = {
    editor: option(CellEditor.Model.persistent),
    agent: Agent.Persistent.t,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type kind_persistent =
    | CodePersist(code_persistent)
    | DrvPersist(DerivationExerciseMode.Model.persistent);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    name: string,
    kind: kind_persistent,
  };
  let persist: t => persistent;
  let mk_code: (~name: string, ~editor: CellEditor.Model.t, unit) => t;
  let blank_code: string => t;
  let dormant_code: string => t;
  let blank_drv: (~settings: 'a, string) => t;
};
module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: int,
    scratchpads: list(Scratchpad.t),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = (int, list(Scratchpad.persistent));
  let scratchpad_names: t => list(string);
  /* `model` as an undo entry holds it, with none of the assistant's state. */
  let for_history:
    (
      ~cell: CellEditor.Model.t => CellEditor.Model.t,
      ~derivation:
        DerivationExerciseMode.Model.t => DerivationExerciseMode.Model.t,
      t
    ) =>
    t;
  /* The loaded slides of `from` that `model` no longer has, with their chats. */
  let gone_chats: (~from: t, t) => list((string, Agent.Persistent.t));
  /* `model` with these chats, on the slides of these names. */
  let with_chats: (list((string, Agent.Persistent.t)), t) => t;
};
module Persist: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type slide_meta = {
    current: int,
    names: list(string),
  };
  let meta_key: string => string;
  let slide_key: (string, string) => string;
  let agent_key: (string, string) => string;
  let save_meta: (string, slide_meta) => unit;
  let load_meta: string => option(slide_meta);
  let save_slide_kind: (string, string, Scratchpad.kind_persistent) => unit;
  let load_slide_kind: (string, string) => option(Scratchpad.kind_persistent);
  let save_agent: (string, string, Agent.Persistent.t) => unit;
  let load_agent: (string, string) => option(Agent.Persistent.t);
  let last_saved_agent: Core.Hashtbl.t(string, Agent.Model.t);
  let last_agent_save_ts: Core.Hashtbl.t(string, float);
  /* `~autosave` spaces out the saves of a conversation in progress. */
  let save_current: (~autosave: bool, string, Model.t) => unit;
  /* Saves what went off screen or changed there when `from` became the
     given model. */
  let save_left: (string, ~from: Model.t, Model.t) => unit;
  let load_scratchpad: (~settings: 'a, string, string) => Scratchpad.t;
  let load_all:
    (
      string,
      ~settings: 'a,
      ~default_names: list(string),
      ~default_current: int
    ) =>
    Model.t;
  let hydrate_current: (~settings: 'a, string, Model.t) => Model.t;
  /* `restored`, a state from the undo history, with the assistant of each slide
     as it is now: `live`, if the page shows this mode, or else storage. From
     `live` it takes the open definitions as well. */
  let with_present_chats:
    (string, ~live: option(Model.t), Model.t) => Model.t;
  let export_all:
    (string, ~default_names: list(string), ~default_current: int) => string;
  let import_all: (string, string) => unit;
};
/* Opens the text of a share link, without writing over any scratchpad. */
let add_shared:
  (
    ~settings: Language.CoreSettings.t,
    ~name: string,
    ~text: string,
    Model.t
  ) =>
  Model.t;
let integrate_share: (~settings: Language.CoreSettings.t, Model.t) => Model.t;
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | CellAction(CellEditor.Update.t)
    | Stack(CellStack.action)
    | RefreshStatics
    | AgentAction(Agent.Update.Action.t)
    | DrvAction(DerivationExerciseMode.Update.t)
    | SwitchSlide(int)
    | FoldOutline(Util.Id.t)
    | ResetCurrent
    | InitImportScratchpad(Js_of_ocaml.Js.t(Js_of_ocaml.File.file))
    | FinishImportScratchpad(option(string))
    | Export
    | Encode
    | AddSlide
    | AddDrvSlide
    | RenameSlide
    | DeleteSlide;
  let export_scratch_slide: Model.t => unit;
  let share_params: Scratchpad.t => list((string, option(string)));
  let encode_scratch_slide: Model.t => unit;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type new_slide_kind =
    | NewCode
    | NewDrv;
  let add_new_slide:
    (
      ~kind: new_slide_kind,
      ~settings: Language.CoreSettings.t,
      Model.t,
      bool
    ) =>
    Model.t;
  let update:
    (
      ~schedule_action: t => unit,
      ~settings: Settings.t,
      ~is_documentation: bool,
      t,
      Model.t
    ) =>
    Updated.t(Model.t);
  let calculate:
    (
      ~starting: bool=?,
      ~show_incremental_deco: bool=?,
      ~settings: Language.CoreSettings.t,
      ~autoprobe_mode: Haz3lcore.AutoProbe.t,
      ~tail_probe: bool=?,
      ~schedule_action: t => unit,
      ~is_edited: bool,
      Model.t
    ) =>
    Model.t;
};
module Selection: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Cell(CellEditor.Selection.t)
    | Drv(DerivationExerciseMode.Selection.t)
    | TextBox;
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
  type event =
    | MakeActive(Selection.t);
  let view:
    (
      ~globals: Globals.t,
      ~signal: event => Virtual_dom__.Effect.t(unit),
      ~inject: Update.t => Virtual_dom__.Effect.t(unit),
      ~inject_explainthis:
        ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
      ~selected: option(Selection.t),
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
  let add_drv_slide_button:
    (
      ~is_documentation: bool,
      ~inject: Update.t => Virtual_dom__.Effect.t(unit)
    ) =>
    Virtual_dom.Vdom.Node.t;
  let top_bar:
    (
      ~globals: 'a,
      ~is_documentation: bool,
      ~inject: Update.t => Virtual_dom__.Effect.t(unit),
      Model.t
    ) =>
    list(Virtual_dom.Vdom.Node.t);
};
