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
  let changed: (option(t), t) => bool;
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
    | UpdateVisibleRows(VisibleRows.t)
    | AppViewMsg(Haz3lcore.Id.t, Language.DHExp.t)
    | InitAppView(
        Haz3lcore.Id.t,
        Language.DHExp.t,
        Language.DHExp.t,
        Language.DHExp.t,
        Language.DHExp.t,
        Language.DHExp.t,
      )
    | ToggleContextUnfold(string)
    | SetContextMenu(option((string, int, int)))
    | RethrowException
    | ClearException
    | RestoreLastKnownGood;
};
module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    settings: Settings.t,
    font_metrics: FontMetrics.t,
    meta_down: bool,
    visible_rows: option(VisibleRows.t),
    apps: AppStore.t,
    slide_name: option(string),
    sidebar_state: SidebarModel.Settings.panel_state,
    settings_filter: string,
    context_unfolded: list(string),
    context_menu: option((string, int, int)),
    color_highlights: option(ColorSteps.colorMap),
    inject_global: Action.t => Ui_effect.t(unit),
    get_log_and: (string => unit) => unit,
    get_log_count: (int => unit) => unit,
    export_all:
      (
        ~settings: Language.CoreSettings.t,
        ~instructor_mode: bool,
        ~log: string
      ) =>
      Yojson.Safe.t,
    export_persistent: unit => unit,
  };
  let init:
    (~settings: Settings.Model.t=?, ~font_metrics: FontMetrics.t=?, unit) => t;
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
