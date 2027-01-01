module CompletionDisplay: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t =
    | Quiver
    | Flag
    | Hidden;
};
module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    captions: bool,
    secondary_icons: bool,
    core: Language.CoreSettings.t,
    async_evaluation: bool,
    context_inspector: bool,
    instructor_mode: bool,
    benchmark: bool,
    show_log_panel: bool,
    show_debug_panel: bool,
    explainThis: ExplainThisModel.Settings.t,
    sidebar: SidebarModel.Settings.t,
    quiver_flagpole: bool,
    quiver: bool,
    autoprobe_mode: Haz3lcore.AutoProbe.t,
    agent_globals: AgentGlobals.Model.t,
    line_numbers: bool,
    relative_line_numbers: bool,
    cap_undo_stack: bool,
    show_row_lines: bool,
    show_incremental_deco: bool,
    shortcut_overrides: list((string, option(string))),
    simple_indication: bool,
    tail_probe: bool,
  };
  let init: t;
  let completion_display: t => CompletionDisplay.t;
  /* `settings` itself if that is its table already. */
  let with_shortcut_overrides: (list((string, option(string))), t) => t;
  /* `settings`, from the undo history, with `from`'s value for each field that
     undo leaves alone; `settings` itself when none differs. An action that
     changes only such fields takes no undo step. */
  let keep_non_undoable: (~from: t, t) => t;
  /* Whether `panel` can be shown at all right now, given the settings and
     whether there is a tutorial reference. */
  let panel_available:
    (~tutorial_reference_available: bool, t, SidebarModel.Settings.panel) =>
    bool;
  /* Whether a sidebar in `state` is actually on screen. */
  let panel_visible:
    (
      ~tutorial_reference_available: bool,
      t,
      SidebarModel.Settings.panel_state
    ) =>
    bool;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = t;
};
module Store: {
  exception Unsupported_format(string);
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
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type evaluation =
    | ShowRecord
    | ForceShowRecord
    | EnableProof
    | ShowCaseClauses
    | ShowFnBodies
    | ShowAscriptionSteps
    | ShowAscriptions
    | ShowCaseSteps
    | ShowFixpoints
    | ShowLookups
    | ShowFilters
    | ShowSettings
    | ShowHiddenSteps
    | ProjectTables;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Captions
    | SecondaryIcons
    | Statics
    | Dynamics
    | ProbeAll
    | IncrementalEval
    | AutoReindent
    | FormatShortcut(Language.CoreSettings.FormatShortcut.t)
    | SelectionChunkiness
    | Assist
    | Elaborate
    | Benchmark
    | ContextInspector
    | InstructorMode
    | ShowLogPanel
    | ShowDebugPanel
    | Evaluation(evaluation)
    | Sidebar(SidebarModel.Settings.action)
    | ExplainThis(ExplainThisModel.Settings.action)
    | DisplayWarnings
    | ShowImplicitQuantifiers
    | FlipAnimations
    | CompletionDisplay(CompletionDisplay.t)
    | AutoprobeMode
    | SetAutoprobe(Haz3lcore.AutoProbe.t)
    | SampleStickyInPlace
    | ToggleLineNumbers
    | ToggleRelativeLineNumbers
    | CapUndoStack
    | ShowRowLines
    | ShowIncrementalDeco
    | SimpleIndication
    | TailProbe;
  /* A settings change, also used for the separate SetAgentGlobals action. */
  let change: (~before: Model.t, Model.t) => Updated.t(Model.t);
  /* `mode` is the current editor mode, whose sidebar ToggleShow and
     SwitchPanel act on. */
  let update:
    (
      ~mode: EditorMode.t,
      ~tutorial_reference_available: bool,
      ~action: t,
      ~settings: Model.t
    ) =>
    Updated.t(Model.t);
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Model.t;
