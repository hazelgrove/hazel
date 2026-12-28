open Util;

/* This single data structure collects together all the app-wide values
   that might be of interest to view functions. Most view functions then
   take ~globals as an argument.*/

/* Viewport culling for projectors/refractors.
 * None = no culling (all visible), Some(range) = only show in range */
module VisibleRows = {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    first: int,
    last: int,
  };

  /* Compute visible row range from scroll container properties.
   * buffer: extra rows above/below to prevent popping */
  let compute =
      (
        ~scroll_top: float,
        ~client_height: float,
        ~row_height: float,
        ~buffer=5,
        (),
      )
      : t => {
    let first = max(0, int_of_float(scroll_top /. row_height) - buffer);
    let visible_count = int_of_float(client_height /. row_height);
    let last = first + visible_count + 2 * buffer;
    {
      first,
      last,
    };
  };

  /* The rows of the active code editor now on the screen, as
     JsUtil.code_viewport_geometry finds it */
  let measure = (~font_metrics: FontMetrics.t): option(t) =>
    JsUtil.code_viewport_geometry()
    |> Option.map(~f=((scroll_top, client_height)) =>
         compute(
           ~scroll_top,
           ~client_height,
           ~row_height=font_metrics.row_height,
           (),
         )
       );

  /* What touches the visible rows with any of its own, not just its first */
  let filter =
      (visible: option(t), items: list('a), row_range: 'a => (int, int))
      : list('a) =>
    switch (visible) {
    | None => items
    | Some(rows) =>
      List.filter(
        ~f=
          item => {
            let (first, last) = row_range(item);
            first <= rows.last && rows.first <= last;
          },
        items,
      )
    };

  /* Check if visible_rows changed significantly (threshold of 2 rows). At the
     top there are no extra rows above, so there every change counts. */
  let changed = (old: option(t), measured: option(t)): bool =>
    switch (old, measured) {
    | (None, None) => false
    | (None, Some(_))
    | (Some(_), None) => true
    | (Some(old), Some(new_rows)) =>
      abs(old.first - new_rows.first) > 2
      || new_rows.first == 0
      && old.first > 0
      || abs(old.last - new_rows.last) > 2
    };
};

module Live = {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    font_metrics: FontMetrics.t,
    meta_down: bool,
    visible_rows: option(VisibleRows.t),
    /* the settings panel's filter text */
    settings_filter: string,
  };

  let init = {
    font_metrics: FontMetrics.init,
    meta_down: false,
    visible_rows: None,
    settings_filter: "",
  };
};

module Action = {
  [@deriving (show({ with_path: false }), yojson, sexp)]
  type log =
    | InitImport([@opaque] Js_of_ocaml.Js.t(Js_of_ocaml.File.file))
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
    | UpdateVisibleRows(option(VisibleRows.t))
    /* the editor's visible width in columns, which drawers print at */
    | UpdateDrawerWidth(int)
    /* the rows drawers take as rendered: lay the editors out again */
    | SetDrawerRows(Id.Map.t(int))
    /* Render again, for UI state held outside the model (OpenMenu) */
    | Redraw
    | RethrowException
    | ClearException
    | RestoreLastKnownGood;
};

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    // Persistent:
    settings: Settings.t,
    // State:
    live: Live.t,
    drawer_rows: Id.Map.t(int),
    // Calculated:
    color_highlights: option(ColorSteps.colorMap),
    // Other:
    inject_global: Action.t => Ui_effect.t(unit),
    /* inject_global is not really part of the model, but added here for
       convenience to avoid having to pass it around everywhere. Can only
       be used in view functions. */
    get_log_count: (int => unit) => unit,
    export_submission: (~filename: string) => unit,
    export_persistent: unit => unit,
  };

  let init = (~settings=Settings.Model.init, ()) => {
    settings,
    live: Live.init,
    drawer_rows: Id.Map.empty,
    color_highlights: None,
    inject_global: _ =>
      failwith("Cannot use inject_global outside of the main view function!"),
    get_log_count: _ =>
      failwith(
        "Cannot use get_log_count outside of the main view or update functions!",
      ),
    export_submission: (~filename as _) =>
      failwith(
        "Cannot use export_submission outside of the main view or update functions!",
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
