open Util;

/* This single data structure collects together all the app-wide values
   that might be of interest to view functions. Most view functions then
   take ~globals as an argument.*/

/* Viewport culling for projectors/refractors: the band of the code container
   on screen, in pixels from its top, with a buffer above and below so that
   scrolling doesn't pop. None = no culling (all visible). */
module VisibleRows = {
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type t = {
    top: float,
    bottom: float,
  };

  let buffer_rows = 5;

  let compute =
      (~scroll_top: float, ~client_height: float, ~row_height: float, ()): t => {
    let buffer = float_of_int(buffer_rows) *. row_height;
    {
      top: scroll_top -. buffer,
      bottom: scroll_top +. client_height +. buffer,
    };
  };

  /* Moved by more than two rows since `old`. */
  let changed = (~row_height: float, old: option(t), now: t): bool =>
    switch (old) {
    | None => true
    | Some(old) =>
      Float.(
        abs(old.top -. now.top) > 2.
        *. row_height
        || abs(old.bottom -. now.bottom) > 2.
        *. row_height
      )
    };

  /* Whether rows `first` through `last` reach into the band. */
  let overlaps =
      (~grid: Grid.t, {top, bottom}: t, (first, last): (int, int)): bool =>
    Float.(Grid.y_top(grid, first) <= bottom)
    && Float.(Grid.y_bottom(grid, last) >= top);
};

module Action = {
  [@deriving (show({with_path: false}), yojson, sexp)]
  type log =
    | InitImport([@opaque] Js_of_ocaml.Js.t(Js_of_ocaml.File.file))
    | FinishImport(option(string))
    | NextLog
    | SkipLog
    | ToggleReplay
    | ClearLog;

  [@deriving (show({with_path: false}), sexp, yojson)]
  type t =
    | SetFontMetrics(FontMetrics.t)
    | Set(Settings.Update.t)
    | SetAgentGlobals(AgentGlobals.Update.action)
    | JumpToTile(Haz3lcore.Id.t) // Perform(Select(Term(Id(id, Left))))
    /* Selects the tile in the editor holding the selection when that editor
       has it, as a binding link in the cursor inspector names a tile beside
       the cursor (in a stepper step, a tile of that step); otherwise as
       JumpToTile. */
    | JumpToTileInActiveEditor(Haz3lcore.Id.t)
    | InitImportAll([@opaque] Js_of_ocaml.Js.t(Js_of_ocaml.File.file))
    | FinishImportAll(option(string))
    | ExportForInit
    | ActiveEditor(Haz3lcore.Action.t)
    | Undo // These two currently happen at the editor level, and are just
    | Redo // global actions so they can be accessed by the command palette
    | Log(log)
    | SetMetaDown(bool)
    | SetSettingsFilter(string)
    | UpdateVisibleRows(VisibleRows.t)
    | RethrowException
    | ClearException
    | RestoreLastKnownGood;
};

module Model = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    // Persistent:
    settings: Settings.t,
    // State:
    font_metrics: FontMetrics.t,
    meta_down: bool,
    visible_rows: option(VisibleRows.t),
    /* the settings panel's filter text; not saved */
    settings_filter: string,
    // Calculated:
    color_highlights: option(ColorSteps.colorMap),
    // Other:
    inject_global: Action.t => Ui_effect.t(unit),
    /* inject_global is not really part of the model, but added here for
       convenience to avoid having to pass it around everywhere. Can only
       be used in view functions. */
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

  let init =
      (~settings=Settings.Model.init, ~font_metrics=FontMetrics.init, ()) => {
    settings,
    font_metrics,
    meta_down: false,
    visible_rows: None,
    settings_filter: "",
    color_highlights: None,
    inject_global: _ =>
      failwith("Cannot use inject_global outside of the main view function!"),
    get_log_and: _ =>
      failwith(
        "Cannot use get_log_and outside of the main view or update functions!",
      ),
    get_log_count: _ =>
      failwith(
        "Cannot use get_log_count outside of the main view or update functions!",
      ),
    export_all: (~settings as _, ~instructor_mode as _, ~log as _) =>
      failwith(
        "Cannot use export_all outside of the main view or update functions!",
      ),
    export_persistent: () =>
      failwith(
        "Cannot use export_persistent outside of the main view function!",
      ),
  };

  let load = () => {
    let settings = Settings.Store.load();
    init(~settings, ());
  };

  let save = model => {
    Settings.Store.save(model.settings);
  };
};

module Update = {
  include Action;

  // Update is handled by the top-level update function

  let calculate = (color_highlights, model: Model.t): Model.t => {
    ...model,
    color_highlights,
  };
};

type t = Model.t;
