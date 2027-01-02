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
    /* Render again, for UI state held outside the model (OpenMenu) */
    | Redraw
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
    /* The shortcuts offered by the current cursor, supplied by Page.View. */
    has_shortcut: string => bool,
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
