module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
  type config_type =
    | ColorScheme
    | Shortcuts;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type slide = AgentSlide.t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: int,
    configs: list((config_type, slide)),
    dormant_agents: list(config_type),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = (
    int,
    list((string, option(CellEditor.Model.persistent))),
  );
  let mk_slide: CellEditor.Model.t => slide;
  let get_current_slide: t => (config_type, slide);
  let get_slide: (config_type, t) => slide;
  let get_current_config: t => (config_type, CellEditor.Model.t);
  let get_current_config_type: t => config_type;
  let switch_config: (config_type, t) => t;
  let config_name_of_type: config_type => string;
  let persistence_key: config_type => string;
  let type_of_persistence_key: string => option(config_type);
  let default_source: config_type => Haz3lcore.PersistentZipper.t;
  let expected_type: config_type => option(Language.Typ.t);
  let persist: t => persistent;
  let unpersist: (~settings: 'a, persistent) => t;
};
module AgentStore: {
  let export_all: unit => string;
  let import_all: string => unit;
  let save: (~autosave: bool, Model.t) => unit;
  let save_left: (~from: Model.t, Model.t) => unit;
  let load: Model.t => Model.t;
  let activate: Model.t => Model.t;
};
module StoreConfig: {
  type t = Model.persistent;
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
let colors_source: Model.persistent => Haz3lcore.PersistentZipper.t;
let theme_key: Model.persistent => string;
let encode_theme: (~key: string, list((string, string))) => string;
let decode_theme: string => option((string, list((string, string))));
let apply_theme_at_startup: unit => unit;
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | CellAction(CellEditor.Update.t)
    | SlideResult(Model.config_type, Util.Id.t, EvalResult.Update.t)
    | AgentAction(Model.config_type, Agent.Update.Action.t)
    | SwitchConfig(int)
    | ResetCurrent
    | RefreshStatics;
  let update:
    (
      ~schedule_action: t => unit,
      ~schedule_global: Globals.Update.t => unit,
      ~settings: Settings.t,
      t,
      Model.t
    ) =>
    Updated.t(Model.t);
  let restore:
    (~settings: Settings.t, ~schedule_action: t => unit, Model.t) => Model.t;
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      ~autoprobe_mode: Haz3lcore.AutoProbe.t,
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
    | TextBox;
  let get_cursor_info:
    (~inject: Update.t => Ui_effect.t(unit), ~selection: t, Model.t) =>
    Cursor.cursor(Update.t);
  let jump_to_tile: (Util.Id.t, Model.t) => option((Update.t, t));
};
module View: {
  type event =
    | MakeActive(Selection.t);
  let view:
    (
      ~globals: Globals.t,
      ~signal: event => Ui_effect.t(unit),
      ~inject: Update.t => Ui_effect.t(unit),
      ~selected: option(Selection.t),
      Model.t
    ) =>
    list(Virtual_dom.Vdom.Node.t);
  let top_bar:
    (~inject: Update.t => Virtual_dom__.Effect.t(unit), Model.t) =>
    list(Virtual_dom.Vdom.Node.t);
  let file_menu:
    (
      ~globals: Globals.t,
      ~inject: Update.t => Virtual_dom__.Effect.t(unit),
      Model.t
    ) =>
    list(Util.WebUtil.Node.t);
};
