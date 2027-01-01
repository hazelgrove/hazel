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
  let of_viewport = (~font_metrics: FontMetrics.t, viewport): option(t) =>
    viewport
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

module TypeSources = {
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

  let init = {
    held: [],
    menu: None,
  };

  let tints = ["a", "b", "c", "d", "e", "f"];

  let tint_name = (tint: int): string =>
    List.nth_exn(tints, tint mod List.length(tints));

  let is_held = (held: list(held), source: Haz3lcore.Id.t): bool =>
    List.exists(held, ~f=h => Haz3lcore.Id.equal(h.source, source));

  let next_tint = (held: list(held)): int => {
    let rec free = tint =>
      List.exists(held, ~f=h => h.tint == tint) ? free(tint + 1) : tint;
    free(0);
  };

  let toggle =
      (sources: list(Haz3lcore.Id.t), held: list(held)): list(held) =>
    switch (sources) {
    | [] => held
    | _ when List.exists(sources, ~f=is_held(held)) =>
      List.filter(held, ~f=h =>
        !List.mem(sources, h.source, ~equal=Haz3lcore.Id.equal)
      )
    | _ =>
      let tint = next_tint(held);
      held
      @ List.map(sources, ~f=source =>
          {
            source,
            tint,
          }
        );
    };

  let hold = (sources: list(Haz3lcore.Id.t), held: list(held)): list(held) =>
    toggle(List.filter(sources, ~f=source => !is_held(held, source)), held);

  let tints_held = (held: list(held)): int =>
    List.map(held, ~f=h => h.tint)
    |> List.dedup_and_sort(~compare=Int.compare)
    |> List.length;
};

module Live = {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = {
    font_metrics: FontMetrics.t,
    meta_down: bool,
    visible_rows: option(VisibleRows.t),
    /* the settings panel's filter text */
    settings_filter: string,
    type_sources: TypeSources.t,
    context_unfolded: list(string),
  };

  let init = {
    font_metrics: FontMetrics.init,
    meta_down: false,
    visible_rows: None,
    settings_filter: "",
    type_sources: TypeSources.init,
    context_unfolded: [],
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

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    // Persistent:
    settings: Settings.t,
    // State:
    live: Live.t,
    // Calculated:
    color_highlights: option(ColorSteps.colorMap),
    inert_type_sources: bool,
    type_sources_of: list(Haz3lcore.Id.t) => list(Haz3lcore.Id.t),
    joint_highlights: list((Util.Id.t, list(string))),
    joint_highlight_class: list(string),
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
    color_highlights: None,
    inert_type_sources: false,
    type_sources_of: Fn.id,
    joint_highlights: [],
    joint_highlight_class: [],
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
