module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type context_menu_state = Util.Menu.t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    editor: Haz3lcore.Editor.t,
    /* A web view owns its event handlers, even when two editors have
       the very same program and share measurements. Not persisted. */
    view_id: int,
    context_menu: context_menu_state,
    rename: option(RenameField.t),
    /* Consumed by the calculation immediately following a checked cell edit. */
    checked_edit: bool,
    statics: Haz3lcore.CachedStatics.t,
    dynamics: Language.Dynamics.Map.t,
  };
  let context_menu_is_open: t => bool;
  let mk:
    (
      ~dynamics: Language.Dynamics.Map.t=?,
      ~statics: Haz3lcore.CachedStatics.t=?,
      Haz3lcore.Editor.t
    ) =>
    t;
  let mk_from_exp:
    (
      ~settings: Language.CoreSettings.t,
      ~inline: bool=?,
      ~root: Haz3lcore.Sort.t,
      Language.Exp.t
    ) =>
    t;
  let get_statics: t => Haz3lcore.CachedStatics.t;
  let get_cursor_info: t => Cursor.cursor(Haz3lcore.Action.t);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = Haz3lcore.Editor.Model.persistent;
  let persist: t => Haz3lcore.Editor.Model.persistent;
  let to_string: t => string;
  let unpersist: Haz3lcore.Editor.Model.persistent => t;
};
module StaticsDebounce: {
  let debounce_ms: float;
  let timer_id: ref(option(Js_of_ocaml.Dom_html.timeout_id));
  let force_on_next: ref(bool);
  let pending: unit => bool;
  let consume:
    (~is_edited: bool, ~schedule_refresh: unit => unit) => StaticsMode.t;
};
module Update: {
  type t;
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      ~autoprobe_mode: Haz3lcore.AutoProbe.t=?,
      ~tail_probe: bool=?,
      ~is_edited: bool,
      ~statics_mode: StaticsMode.t=?,
      ~ctx: Language.Ctx.t=?,
      ~stitch: Language.Exp.t => Language.Exp.t,
      ~dynamics: Language.Dynamics.Map.t,
      ~run: Language.Dynamics.run,
      ~is_dynamic_term: bool,
      ~ana: Language.Typ.t=?,
      Model.t
    ) =>
    Model.t;
};
module View: {
  type event;
  let view:
    (
      ~globals: Globals.t,
      ~overlays: list(Util.WebUtil.Node.t)=?,
      ~has_displays: bool=?,
      ~cache_chunks: bool=?,
      ~cull: bool=?,
      Model.t
    ) =>
    Util.WebUtil.Node.t;
};
