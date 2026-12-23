module Settings: {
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
  let url_name_of_panel: panel => string;
  let panel_of_url_name: string => option(panel);
  [@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
  type problem_category =
    Haz3lcore.ProblemCollection.problem_category =
      | Syntax | Hole | Static | Warning | Projector;
  let category_cls: problem_category => string;
  let category_label: problem_category => string;
  let category_short_label: problem_category => string;
  let category_badge_severity: problem_category => int;
  let category_badge_cls: problem_category => string;
  let category_badge_label: problem_category => string;
  let category_row_cls: problem_category => string;
  let category_section_cls: problem_category => string;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type problems_settings = {
    collapsed: list((string, problem_category)),
    collapsed_editors: list(string),
    flat: bool,
    expanded: list(Util.Id.t),
  };
  let is_collapsed: (string, problem_category, problems_settings) => bool;
  let toggle_collapsed:
    (string, problem_category, problems_settings) => problems_settings;
  let is_editor_collapsed: (string, problems_settings) => bool;
  let toggle_editor_collapsed:
    (string, problems_settings) => problems_settings;
  let is_expanded: (Util.Id.t, problems_settings) => bool;
  let toggle_expanded: (Util.Id.t, problems_settings) => problems_settings;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type problems_action =
    | ToggleCollapsed(string, problem_category)
    | ToggleEditorCollapsed(string)
    | ToggleFlat
    | ToggleExpanded(Util.Id.t);
  /* Which panel is selected, and whether the sidebar is open, in one editor
     mode. */
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type panel_state = {
    panel,
    show: bool,
  };
  type by_mode = {
    tutorial: panel_state,
    scratch: panel_state,
    documentation: panel_state,
    exercises: panel_state,
    config: panel_state,
  };
  let init_by_mode: by_mode;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    by_mode,
    problems: problems_settings,
    debug_show_raw: bool,
    debug_expanded: list(string),
    worker_encodings: list(WorkerServer.encoding),
    settings_folded: list(string),
  };
  let current: (~mode: EditorMode.t, t) => panel_state;
  /* Also drops a TaskReference selection outside Tutorial. */
  let set_current: (~mode: EditorMode.t, panel_state, t) => t;
  let is_debug_expanded: (string, t) => bool;
  let toggle_debug_expanded: (string, t) => t;
  let is_settings_folded: (string, t) => bool;
  let toggle_settings_folded: (string, t) => t;
  let is_encoding_enabled: (WorkerServer.encoding, t) => bool;
  let toggle_encoding: (WorkerServer.encoding, t) => t;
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
