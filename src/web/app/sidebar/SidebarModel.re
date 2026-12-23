open Util;
open Poly;

module Settings = {
  [@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
  type panel =
    | LanguageDocumentation
    | HelpfulAssistant
    | Probes
    | LogControl
    | Problems
    | TaskReference
    | DebugInfo
    | Settings;

  /* A panel's name in a deep link, `?panel=probes` (see DeepLink). */
  let url_name_of_panel = (p: panel): string =>
    switch (p) {
    | LanguageDocumentation => "docs"
    | HelpfulAssistant => "assistant"
    | Probes => "probes"
    | LogControl => "log"
    | Problems => "problems"
    | TaskReference => "task"
    | DebugInfo => "debug"
    | Settings => "settings"
    };

  let panel_of_url_name = (name: string): option(panel) =>
    List.find(all_of_panel, ~f=p =>
      String.equal(url_name_of_panel(p), name)
    );

  [@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
  type problem_category =
    Haz3lcore.ProblemCollection.problem_category =
      | Syntax | Hole | Static | Warning | Projector;

  /* Base CSS class for a category */
  let category_cls = cat =>
    switch (cat) {
    | Syntax => "syntax"
    | Hole => "hole"
    | Static => "static"
    | Warning => "warning"
    | Projector => "projector-error"
    };

  /* Human-readable label */
  let category_label = cat =>
    switch (cat) {
    | Syntax => "Syntax Errors"
    | Hole => "Holes"
    | Static => "Static Errors"
    | Warning => "Warnings"
    | Projector => "Projector Errors"
    };

  /* Short label for legend */
  let category_short_label = cat =>
    switch (cat) {
    | Syntax => "Syntax"
    | Hole => "Hole"
    | Static => "Static"
    | Warning => "Warning"
    | Projector => "Projector"
    };

  /* Badge severity: categories with higher values take priority in the tab icon.
     Categories that share a badge group should share severity. */
  let category_badge_severity = cat =>
    switch (cat) {
    | Syntax
    | Static => 2
    | Projector
    | Warning => 1
    | Hole => 0
    };

  /* CSS class for the tab badge indicator */
  let category_badge_cls = cat =>
    switch (cat) {
    | Syntax
    | Static => "has-errors"
    | Projector
    | Warning => "has-warnings"
    | Hole => "has-holes"
    };

  /* Singular label for the badge tooltip */
  let category_badge_label = cat =>
    switch (cat) {
    | Syntax
    | Static => "error"
    | Projector
    | Warning => "warning"
    | Hole => "hole"
    };

  /* Derived CSS helpers */
  let category_row_cls = category_cls;
  let category_section_cls = category_cls;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type problems_settings = {
    /* Collapsed category sections keyed by `(editor_label, category)` so
       each editor group has its own per-category collapse state.
       Single-editor modes pass `""` as the label. */
    collapsed: list((string, problem_category)),
    /* Collapsed editor groups keyed by editor label. Only meaningful when
       there is more than one group shown. */
    collapsed_editors: list(string),
    flat: bool,
    expanded: list(Id.t),
  };

  let is_collapsed = (label, cat, settings) =>
    List.mem(settings.collapsed, (label, cat), ~equal=Poly.equal);

  let toggle_collapsed = (label, cat, settings) =>
    if (is_collapsed(label, cat, settings)) {
      {
        ...settings,
        collapsed:
          List.filter(~f=pair => pair != (label, cat), settings.collapsed),
      };
    } else {
      {
        ...settings,
        collapsed: [(label, cat), ...settings.collapsed],
      };
    };

  let is_editor_collapsed = (label, settings) =>
    List.mem(settings.collapsed_editors, label, ~equal=String.equal);

  let toggle_editor_collapsed = (label, settings) =>
    if (is_editor_collapsed(label, settings)) {
      {
        ...settings,
        collapsed_editors:
          List.filter(
            ~f=l => !String.equal(l, label),
            settings.collapsed_editors,
          ),
      };
    } else {
      {
        ...settings,
        collapsed_editors: [label, ...settings.collapsed_editors],
      };
    };

  let is_expanded = (id, settings) =>
    List.mem(settings.expanded, id, ~equal=Poly.equal);

  let toggle_expanded = (id, settings) =>
    if (is_expanded(id, settings)) {
      {
        ...settings,
        expanded: List.filter(~f=i => !Id.equal(i, id), settings.expanded),
      };
    } else {
      {
        ...settings,
        expanded: [id, ...settings.expanded],
      };
    };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type problems_action =
    | ToggleCollapsed(string, problem_category)
    | ToggleEditorCollapsed(string)
    | ToggleFlat
    | ToggleExpanded(Id.t);

  /* Which panel is selected, and whether the sidebar is open, in one editor
     mode. */
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type panel_state = {
    panel,
    show: bool,
  };

  let closed: panel_state = {
    panel: LanguageDocumentation,
    show: false,
  };

  /* TaskReference only exists in Tutorial: anywhere else it becomes a closed
     LanguageDocumentation sidebar, so ToggleShow there opens a real panel. */
  let valid_in = (mode: EditorMode.t, state: panel_state): panel_state =>
    switch (mode) {
    | Tutorial => state
    | Scratch
    | Documentation
    | Exercises
    | Config =>
      switch (state.panel) {
      | TaskReference => closed
      | LanguageDocumentation
      | HelpfulAssistant
      | Probes
      | LogControl
      | Problems
      | DebugInfo
      | Settings => state
      }
    };

  let tutorial_default: panel_state = {
    panel: TaskReference,
    show: true,
  };

  /* Each mode remembers its own sidebar, so switching modes shows the target
     mode's sidebar and leaves the one being left as it was. On first visit
     only Tutorial opens a sidebar (its task reference). Per-field defaults
     let a blob written before a mode existed still load. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  [@sexp.allow_extra_fields]
  type by_mode = {
    [@sexp.default tutorial_default] [@yojson.default tutorial_default]
    tutorial: panel_state,
    [@sexp.default closed] [@yojson.default closed]
    scratch: panel_state,
    [@sexp.default closed] [@yojson.default closed]
    documentation: panel_state,
    [@sexp.default closed] [@yojson.default closed]
    exercises: panel_state,
    [@sexp.default closed] [@yojson.default closed]
    config: panel_state,
  };

  let init_by_mode: by_mode = {
    tutorial: tutorial_default,
    scratch: closed,
    documentation: closed,
    exercises: closed,
    config: closed,
  };

  let get = (mode: EditorMode.t, by_mode: by_mode): panel_state =>
    switch (mode) {
    | Tutorial => by_mode.tutorial
    | Scratch => by_mode.scratch
    | Documentation => by_mode.documentation
    | Exercises => by_mode.exercises
    | Config => by_mode.config
    };

  let set =
      (mode: EditorMode.t, state: panel_state, by_mode: by_mode): by_mode => {
    let state = valid_in(mode, state);
    switch (mode) {
    | Tutorial => {
        ...by_mode,
        tutorial: state,
      }
    | Scratch => {
        ...by_mode,
        scratch: state,
      }
    | Documentation => {
        ...by_mode,
        documentation: state,
      }
    | Exercises => {
        ...by_mode,
        exercises: state,
      }
    | Config => {
        ...by_mode,
        config: state,
      }
    };
  };

  /* Shadows the derived by_mode_of_sexp, which t_of_sexp below then uses, so
     loading also goes through `set`: a persisted TaskReference outside
     Tutorial (hand-edited, or from an older build) is normalized before
     anything can render or re-save it. */
  let by_mode_of_sexp = (sexp: Sexplib.Sexp.t): by_mode => {
    let loaded = by_mode_of_sexp(sexp);
    List.fold(EditorMode.all, ~init=loaded, ~f=(acc, mode) =>
      set(mode, get(mode, loaded), acc)
    );
  };

  /* Extra fields are tolerated so a settings blob written by an older build
     (which stored the inverse, `debug_collapsed`) still loads instead of
     failing t_of_sexp and resetting every other setting. Persistence goes
     through sexp only — see Store.F. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  [@sexp.allow_extra_fields]
  type t = {
    /* Replaced the single global `show` and `panel`; a blob that still has
       them loads with every mode at its default sidebar. */
    [@sexp.default init_by_mode] [@yojson.default init_by_mode]
    by_mode,
    problems: problems_settings,
    debug_show_raw: bool,
    /* Debug sidebar sections/fields the user has expanded, keyed by section
       title or field label. Everything starts collapsed: the panel is deep, and
       the instrumented sections only collect while expanded. Persists across
       cursor moves, so expanding e.g. "ctx" keeps it open regardless of the term
       under the cursor. */
    [@sexp.default []] [@yojson.default []]
    debug_expanded: list(string),
    /* Encodings (WorkerServer.encoding) enabled in the Worker Messaging panel;
       only these are benchmarked. Defaults to just the active encoding
       (Marshal) — Direct and Sexp start off — and is defaulted on load so
       existing persisted settings (which lack this field) still load. */
    [@sexp.default [WorkerServer.Marshal]] [@yojson.default
                                              [WorkerServer.Marshal]
                                            ]
    worker_encodings: list(WorkerServer.encoding),
    /* Settings panel sections folded shut, by name; defaulted on load so
       settings saved before the panel existed still load */
    [@sexp.default ["Stepper", "Developer"]] [@yojson.default
                                                ["Stepper", "Developer"]
                                              ]
    settings_folded: list(string),
  };

  let current = (~mode: EditorMode.t, settings: t): panel_state =>
    get(mode, settings.by_mode);

  let set_current = (~mode: EditorMode.t, state: panel_state, settings: t): t => {
    ...settings,
    by_mode: set(mode, state, settings.by_mode),
  };

  let is_debug_expanded = (key: string, settings: t) =>
    List.mem(settings.debug_expanded, key, ~equal=String.equal);

  let toggle_debug_expanded = (key: string, settings: t): t =>
    if (is_debug_expanded(key, settings)) {
      {
        ...settings,
        debug_expanded:
          List.filter(
            ~f=k => !String.equal(k, key),
            settings.debug_expanded,
          ),
      };
    } else {
      {
        ...settings,
        debug_expanded: [key, ...settings.debug_expanded],
      };
    };

  let is_settings_folded = (name: string, settings: t) =>
    List.mem(settings.settings_folded, name, ~equal=String.equal);

  let toggle_settings_folded = (name: string, settings: t): t => {
    ...settings,
    settings_folded:
      is_settings_folded(name, settings)
        ? List.filter(
            ~f=n => !String.equal(n, name),
            settings.settings_folded,
          )
        : [name, ...settings.settings_folded],
  };

  let is_encoding_enabled = (e: WorkerServer.encoding, settings: t) =>
    List.mem(settings.worker_encodings, e, ~equal=Poly.equal);

  let toggle_encoding = (e: WorkerServer.encoding, settings: t): t =>
    if (is_encoding_enabled(e, settings)) {
      {
        ...settings,
        worker_encodings:
          List.filter(~f=x => x != e, settings.worker_encodings),
      };
    } else {
      {
        ...settings,
        worker_encodings: [e, ...settings.worker_encodings],
      };
    };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action =
    | ToggleShow
    | SwitchPanel(panel)
    | Problems(problems_action)
    | ToggleDebugRaw
    | ToggleDebugExpanded(string)
    | ToggleWorkerEncoding(WorkerServer.encoding)
    | ToggleSettingsFolded(string);
};
