module VisibleRows: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    first: int,
    last: int,
  };
  let compute:
    (
      ~scroll_top: float,
      ~client_height: float,
      ~row_height: float,
      ~buffer: int=?,
      unit
    ) =>
    t;
  let of_viewport:
    (~font_metrics: FontMetrics.t, option((float, float))) => option(t);
  let filter: (option(t), list('a), 'a => (int, int)) => list('a);
  let changed: (option(t), option(t)) => bool;
};
module TypeSources: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type held = {
    source: Haz3lcore.Id.t,
    tint: int,
  };
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type menu = {
    x: float,
    y: float,
    sources: list(Haz3lcore.Id.t),
    binders: list((Haz3lcore.Id.t, string)),
    definition: option(Haz3lcore.Id.t),
  };
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    held: list(held),
    menu: option(menu),
  };
  let init: t;
  let tint_name: int => string;
  let is_held: (list(held), Haz3lcore.Id.t) => bool;
  let toggle: (list(Haz3lcore.Id.t), list(held)) => list(held);
  let hold: (list(Haz3lcore.Id.t), list(held)) => list(held);
  let tints_held: list(held) => int;
};
/* What only the open page knows, and the store does not: kept whole when the
   page's state is replaced (Page.Model.keep_environment), so a field added
   here is kept too. */
module Live: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    font_metrics: FontMetrics.t,
    meta_down: bool,
    visible_rows: option(VisibleRows.t),
    settings_filter: string,
    type_sources: TypeSources.t,
    context_unfolded: list(string),
  };
};
module Action: {
  [@deriving (show({ with_path: false }), yojson, sexp)]
  type log =
    | InitImport(Js_of_ocaml.Js.t(Js_of_ocaml.File.file))
    | FinishImport(option(string))
    | NextLog
    | SkipLog
    | ToggleReplay
    | ClearLog;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | SetFontMetrics(FontMetrics.t)
    | Set(Settings.Update.t)
    | SetAgentGlobals(AgentGlobals.Update.action)
    | JumpToTile(Haz3lcore.Id.t)
    | JumpToTileInActiveEditor(Haz3lcore.Id.t)
    | InitImportAll(Js_of_ocaml.Js.t(Js_of_ocaml.File.file))
    | FinishImportAll(option(string))
    | ExportForInit
    | ActiveEditor(Haz3lcore.Action.t)
    | Undo
    | Redo
    | Log(log)
    | SetMetaDown(bool)
    | SetSettingsFilter(string)
    | UpdateVisibleRows(option(VisibleRows.t))
    | ToggleTypeSource(list(Haz3lcore.Id.t))
    | JumpToTypeSource(list(Haz3lcore.Id.t), Haz3lcore.Id.t)
    | OpenTypeSourceMenu(
        float,
        float,
        list(Haz3lcore.Id.t),
        option(Haz3lcore.Id.t),
        option(Haz3lcore.Id.t),
      )
    | CloseTypeSourceMenu
    | ClearTypeSources
    /* Render again, for UI state held outside the model (OpenMenu) */
    | Redraw
    | ToggleContextUnfold(string)
    | RethrowException
    | ClearException
    | RestoreLastKnownGood;
};
module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    settings: Settings.t,
    live: Live.t,
    color_highlights: option(ColorSteps.colorMap),
    inert_type_sources: bool,
    type_sources_of: list(Haz3lcore.Id.t) => list(Haz3lcore.Id.t),
    joint_highlights: list((Util.Id.t, list(string))),
    joint_highlight_class: list(string),
    inject_global: Action.t => Ui_effect.t(unit),
    get_log_count: (int => unit) => unit,
    export_submission: (~filename: string) => unit,
    export_persistent: unit => unit,
  };
  let init: (~settings: Settings.Model.t=?, unit) => t;
  let load: unit => t;
  let save: t => unit;
};
module Update: {
  include (module type of {
    include Action;
  });
  let calculate: (option(ColorSteps.colorMap), Model.t) => Model.t;
};
type t = Model.t;
