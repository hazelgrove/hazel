open Util;

module CompletionDisplay = {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t =
    | Quiver
    | Flag
    | Hidden;
};

module Model = {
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
    [@sexp.default false]
    quiver_flagpole: bool,
    quiver: bool, /* Show completion visualization (quiver arrows) */
    autoprobe_mode: Haz3lcore.AutoProbe.t,
    agent_globals: AgentGlobals.Model.t,
    line_numbers: bool,
    relative_line_numbers: bool,
    cap_undo_stack: bool,
    show_row_lines: bool,
    show_incremental_deco: bool,
    /* Shortcut overrides derived from the Shortcuts config slide: a
       ContextualAction label to its resolved hotkey, or None for an action
       the config leaves Unbound. Applied when the command palette is built
       (NinjaKeys.initialize), so it survives palette rebuilds and reloads. */
    shortcut_overrides: list((string, option(string))),
    simple_indication: bool,
  };

  let init = {
    captions: true,
    secondary_icons: false,
    core: {
      statics: true,
      elaborate: false,
      assist: true,
      dynamics: true,
      probe_all: false,
      auto_reindent: true,
      format_shortcut: Language.CoreSettings.FormatShortcut.Spaces,
      indentation_ux: true,
      flip_animations: true,
      display_warnings: true,
      selection_chunkiness: false,
      evaluation: {
        show_case_clauses: true,
        show_fn_bodies: false,
        show_fixpoints: false,
        show_ascription_steps: false,
        show_ascriptions: false,
        show_case_steps: false,
        show_lookup_steps: false,
        show_stepper_filters: false,
        stepper_history: false,
        show_settings: false,
        show_hidden_steps: false,
        enable_proof: false,
        project_tables: false,
      },
    },
    async_evaluation: false,
    context_inspector: false,
    instructor_mode: false,
    benchmark: false,
    show_log_panel: false,
    show_debug_panel: false,
    explainThis: {
      show: true,
      show_feedback: false,
      highlight: NoHighlight,
    },
    sidebar: {
      by_mode: SidebarModel.Settings.init_by_mode,
      problems: {
        collapsed: [],
        collapsed_editors: [],
        flat: false,
        expanded: [],
      },
      debug_show_raw: false,
      /* Nothing is expanded until the user opens it, so the panel starts
         scannable and no benchmarking or per-frame instrumentation runs (each
         collector is gated on its section being expanded). */
      debug_expanded: [],
      /* Only the active encoding (Marshal) is benchmarked by default; Direct
         and Sexp start unchecked. */
      worker_encodings: [WorkerServer.Marshal],
      settings_folded: ["Stepper", "Developer"],
    },
    quiver_flagpole: false,
    quiver: true, /* On by default (andrew 2026-07-09) */
    autoprobe_mode: Off,
    agent_globals: AgentGlobals.init(),
    line_numbers: false,
    relative_line_numbers: false,
    cap_undo_stack: false,
    show_row_lines: false,
    show_incremental_deco: false,
    shortcut_overrides: [],
    simple_indication: false,
  };

  /* Keep the persisted fields compatible with existing preferences, while
     presenting one mutually exclusive display choice to the user. */
  let completion_display = (settings: t): CompletionDisplay.t =>
    !settings.quiver ? Hidden : settings.quiver_flagpole ? Flag : Quiver;

  /* Whether `panel` can be shown at all right now: Debug and Log Control can
     be disabled in settings, and TaskReference needs a tutorial reference.
     A mode may still have an unavailable panel selected. */
  let panel_available =
      (
        ~tutorial_reference_available: bool,
        settings: t,
        panel: SidebarModel.Settings.panel,
      )
      : bool =>
    switch (panel) {
    | TaskReference => tutorial_reference_available
    | LogControl => settings.show_log_panel
    | DebugInfo => settings.show_debug_panel
    | LanguageDocumentation
    | HelpfulAssistant
    | Probes
    | Problems
    | Settings => true
    };

  /* Whether a sidebar in `state` is actually on screen. An unavailable panel
     hides it even though `show` and the selected panel are remembered. */
  let panel_visible =
      (
        ~tutorial_reference_available: bool,
        settings: t,
        state: SidebarModel.Settings.panel_state,
      )
      : bool =>
    state.show
    && panel_available(~tutorial_reference_available, settings, state.panel);

  /* A hovered span belongs to the current rendering. Its id can disappear
     on a history restore, and has no meaning across sessions. */
  let without_hover = (settings: t): t =>
    switch (settings.explainThis.highlight) {
    | One(_) => {
        ...settings,
        explainThis: {
          ...settings.explainThis,
          highlight: NoHighlight,
        },
      }
    | NoHighlight
    | All => settings
    };

  /* Fields written only by non-undoable actions (see Update.kind_of):
     panel, navigation, and view state (including autoprobe_mode), and all
     agent settings (Page's SetAgentGlobals is never historic). Undo and
     redo restore a whole-page snapshot, so without this a panel or view
     setting toggled after an edit would be rolled back when the edit is
     undone. Returns `settings` itself when nothing differs, so History's
     physical-equality checks still hold. shortcut_overrides is not here:
     it is derived from the Shortcuts config slide (which is undoable), so
     undo/redo must restore it with the slide. */
  let keep_non_undoable = (~from: t, settings: t): t => {
    let from = without_hover(from);
    let same = (eq, a, b) => phys_equal(a, b) || eq(a, b);
    let show_settings_same =
      Bool.equal(
        from.core.evaluation.show_settings,
        settings.core.evaluation.show_settings,
      );
    same(SidebarModel.Settings.equal, from.sidebar, settings.sidebar)
    && same(
         ExplainThisModel.Settings.equal,
         from.explainThis,
         settings.explainThis,
       )
    && Bool.equal(from.show_log_panel, settings.show_log_panel)
    && Bool.equal(from.show_debug_panel, settings.show_debug_panel)
    && Bool.equal(from.benchmark, settings.benchmark)
    && Bool.equal(from.cap_undo_stack, settings.cap_undo_stack)
    && Haz3lcore.AutoProbe.equal(
         from.autoprobe_mode,
         settings.autoprobe_mode,
       )
    && phys_equal(from.agent_globals, settings.agent_globals)
    && show_settings_same
      ? settings
      : {
        ...settings,
        core:
          show_settings_same
            ? settings.core
            : {
              ...settings.core,
              evaluation: {
                ...settings.core.evaluation,
                show_settings: from.core.evaluation.show_settings,
              },
            },
        sidebar: from.sidebar,
        explainThis: from.explainThis,
        show_log_panel: from.show_log_panel,
        show_debug_panel: from.show_debug_panel,
        benchmark: from.benchmark,
        cap_undo_stack: from.cap_undo_stack,
        autoprobe_mode: from.autoprobe_mode,
        agent_globals: from.agent_globals,
      };
  };

  [@deriving show({ with_path: false })]
  type persistent = t;

  /* Also discard hover ids in saves from older versions. */
  let sexp_of_persistent = settings => sexp_of_t(without_hover(settings));
  let persistent_of_sexp = sexp => without_hover(t_of_sexp(sexp));
  let yojson_of_persistent = settings =>
    yojson_of_t(without_hover(settings));
  let persistent_of_yojson = json => without_hover(t_of_yojson(json));
};

module Store =
  Store.F({
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type t = Model.persistent;
    let key = Store.Settings;
    let default = () => Model.init;
  });

module Update = {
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
    | FlipAnimations
    | CompletionDisplay(CompletionDisplay.t)
    | AutoprobeMode
    | SetAutoprobe(Haz3lcore.AutoProbe.t)
    /* Same effect as SetAutoprobe, but applied on the user's behalf (lesson
       entry/exit, Clear All) rather than chosen directly, so automatic
       updates stay distinct from user toggles in the action log. */
    | ApplyAutoprobe(Haz3lcore.AutoProbe.t)
    | SampleStickyInPlace
    | ToggleLineNumbers
    | ToggleRelativeLineNumbers
    | CapUndoStack
    | ShowRowLines
    | ShowIncrementalDeco
    | SetShortcutOverrides(list((string, option(string))))
    | SimpleIndication;

  /* How a settings change interacts with undo, autosave and the action log.
     History.re pushes a snapshot of the whole page for every historic
     update and clears the redo stack, so anything that fires without a
     deliberate settings change (hover, lesson entry, re-evaluation) must
     not be historic, or it buries real edits and wipes redo. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type kind =
    /* A deliberate settings toggle: undoable, autosaved, logged. */
    | Undoable
    /* Panel/navigation state or a setting applied on the user's behalf:
       not undoable, but still autosaved (is_edit is what schedules the
       settings save) and logged. */
    | NotUndoable
    /* Transient UI state with no lasting effect: not undoable, not
       autosaved (and so no statics recompute), not logged. */
    | Transient;

  let equal_shortcut_overrides =
    List.equal(((a, x), (b, y)) =>
      String.equal(a, b) && Option.equal(String.equal, x, y)
    );

  /* Exhaustive on purpose: a new action has to choose its kind. Takes the
     current settings only so a no-op re-send can be Transient. */
  let kind_of = (~settings: Model.t, action: t): kind =>
    switch (action) {
    /* Re-sent after every evaluation of the Shortcuts config slide, so a
       re-send of the current overrides is Transient (no recompute, autosave
       or log entry). */
    | SetShortcutOverrides(overrides)
        when equal_shortcut_overrides(overrides, settings.shortcut_overrides) =>
      Transient
    | Captions
    | SecondaryIcons
    | Statics
    | Dynamics
    | ProbeAll
    | AutoReindent
    | FormatShortcut(_)
    | SelectionChunkiness
    | Assist
    | Elaborate
    | ContextInspector
    | InstructorMode
    | DisplayWarnings
    | FlipAnimations
    | CompletionDisplay(_)
    | ToggleLineNumbers
    | ToggleRelativeLineNumbers
    | ShowRowLines
    | ShowIncrementalDeco
    | SimpleIndication
    | Evaluation(ShowRecord)
    | Evaluation(EnableProof)
    | Evaluation(ShowCaseClauses)
    | Evaluation(ShowFnBodies)
    | Evaluation(ShowAscriptionSteps)
    | Evaluation(ShowAscriptions)
    | Evaluation(ShowCaseSteps)
    | Evaluation(ShowFixpoints)
    | Evaluation(ShowLookups)
    | Evaluation(ShowFilters)
    | Evaluation(ShowHiddenSteps)
    | Evaluation(ProjectTables) => Undoable
    /* Toggles the stepper's own settings popover. */
    | Evaluation(ShowSettings)
    /* Dispatched alongside a proof-step button (MissingStep.re), not chosen
       by the user. */
    | Evaluation(ForceShowRecord)
    /* Panel visibility and navigation, not program state. Listed per
       constructor so a new sidebar action has to be classified here. */
    | Sidebar(ToggleShow)
    | Sidebar(SwitchPanel(_))
    | Sidebar(Problems(ToggleCollapsed(_, _)))
    | Sidebar(Problems(ToggleEditorCollapsed(_)))
    | Sidebar(Problems(ToggleFlat))
    | Sidebar(Problems(ToggleExpanded(_)))
    | Sidebar(ToggleDebugRaw)
    | Sidebar(ToggleDebugExpanded(_))
    | Sidebar(ToggleWorkerEncoding(_))
    | Sidebar(ToggleSettingsFolded(_))
    | ShowLogPanel
    | ShowDebugPanel
    | Benchmark
    | ExplainThis(ToggleShowFeedback | SetHighlight(Toggle))
    /* Toggling the undo cap should not itself occupy an undo slot. */
    | CapUndoStack
    /* Auto-probe is a view setting, not a code edit: Cmd+P (AutoprobeMode),
       the probe toolbar Off/All toggle (SetAutoprobe), and automatic updates
       on entering/leaving a Probes lesson (Page.update, via TutorialSlideInit)
       or Clear All (SampleFocusBar) are all non-undoable, and autoprobe_mode
       is preserved across undo/redo in Model.keep_non_undoable. */
    | AutoprobeMode
    | SetAutoprobe(_)
    | ApplyAutoprobe(_)
    /* Re-sent after every evaluation of the Shortcuts config slide. */
    | SetShortcutOverrides(_)
    /* '/' sticky-dropdown mode: a ProbeProj ref, not a Settings field.
       Still an edit so the probe views re-render. */
    | SampleStickyInPlace => NotUndoable
    /* Mouse enter/leave over an ExplainThis span. */
    | ExplainThis(SetHighlight(Hover(_) | UnsetHover)) => Transient
    };

  let return_for =
      (~before: Model.t, action: t, settings: Model.t): Updated.t(Model.t) =>
    switch (kind_of(~settings=before, action)) {
    | Undoable => Updated.return(~scroll=Never, settings)
    | NotUndoable => Updated.return(~scroll=Never, ~historic=false, settings)
    | Transient => Updated.return_quiet(settings)
    };

  /* `mode` is the current editor mode, whose sidebar ToggleShow and
     SwitchPanel act on. */
  let update =
      (
        ~mode: EditorMode.t,
        ~tutorial_reference_available: bool,
        ~action,
        ~settings: Model.t,
      )
      : Updated.t(Model.t) => {
    (
      switch (action) {
      | Statics => {
          ...settings,
          core: {
            ...settings.core,
            statics: !settings.core.statics,
            assist: !settings.core.statics,
            dynamics: !settings.core.statics && settings.core.dynamics,
          },
        }
      | Elaborate => {
          ...settings,
          core: {
            ...settings.core,
            statics: !settings.core.elaborate || settings.core.statics,
            elaborate: !settings.core.elaborate,
          },
        }
      | Dynamics => {
          ...settings,
          core: {
            ...settings.core,
            statics: !settings.core.dynamics || settings.core.statics,
            dynamics: !settings.core.dynamics,
          },
        }
      | ProbeAll => {
          ...settings,
          core: {
            ...settings.core,
            /* Turning on probe_all requires dynamics to be on */
            dynamics: !settings.core.probe_all || settings.core.dynamics,
            statics: !settings.core.probe_all || settings.core.statics,
            probe_all: !settings.core.probe_all,
          },
        }
      | AutoReindent => {
          ...settings,
          core: {
            ...settings.core,
            auto_reindent: !settings.core.auto_reindent,
          },
        }
      | FormatShortcut(fs) => {
          ...settings,
          core: {
            ...settings.core,
            format_shortcut: fs,
          },
        }
      | SelectionChunkiness => {
          ...settings,
          core: {
            ...settings.core,
            selection_chunkiness: !settings.core.selection_chunkiness,
          },
        }
      | Assist => {
          ...settings,
          core: {
            ...settings.core,
            statics: !settings.core.assist || settings.core.statics,
            assist: !settings.core.assist,
          },
        }
      | FlipAnimations => {
          ...settings,
          core: {
            ...settings.core,
            flip_animations: !settings.core.flip_animations,
          },
        }
      | DisplayWarnings => {
          ...settings,
          core: {
            ...settings.core,
            display_warnings: !settings.core.display_warnings,
          },
        }
      | Evaluation(u) =>
        let evaluation = settings.core.evaluation;
        let evaluation: Language.CoreSettings.Evaluation.t =
          switch (u) {
          | ShowRecord => {
              ...evaluation,
              stepper_history: !evaluation.stepper_history,
            }
          | ForceShowRecord => {
              ...evaluation,
              stepper_history: true,
            }
          | EnableProof => {
              ...evaluation,
              enable_proof: !evaluation.enable_proof,
            }
          | ProjectTables => {
              ...evaluation,
              project_tables: !evaluation.project_tables,
            }
          | ShowCaseClauses => {
              ...evaluation,
              show_case_clauses: !evaluation.show_case_clauses,
            }
          | ShowFnBodies => {
              ...evaluation,
              show_fn_bodies: !evaluation.show_fn_bodies,
            }
          | ShowAscriptionSteps => {
              ...evaluation,
              show_ascription_steps: !evaluation.show_ascription_steps,
            }
          | ShowAscriptions => {
              ...evaluation,
              show_ascriptions: !evaluation.show_ascriptions,
            }
          | ShowCaseSteps => {
              ...evaluation,
              show_case_steps: !evaluation.show_case_steps,
            }
          | ShowFixpoints => {
              ...evaluation,
              show_fixpoints: !evaluation.show_fixpoints,
            }
          | ShowLookups => {
              ...evaluation,
              show_lookup_steps: !evaluation.show_lookup_steps,
            }
          | ShowFilters => {
              ...evaluation,
              show_stepper_filters: !evaluation.show_stepper_filters,
            }
          | ShowSettings => {
              ...evaluation,
              show_settings: !evaluation.show_settings,
            }
          | ShowHiddenSteps => {
              ...evaluation,
              show_hidden_steps: !evaluation.show_hidden_steps,
            }
          };
        {
          ...settings,
          core: {
            ...settings.core,
            evaluation,
          },
        };
      | Sidebar(ToggleShow) =>
        let current = SidebarModel.Settings.current(~mode, settings.sidebar);
        /* With an unavailable panel selected the sidebar is visually closed
           regardless of `show`, so toggling opens LanguageDocumentation. */
        let toggled: SidebarModel.Settings.panel_state =
          Model.panel_available(
            ~tutorial_reference_available,
            settings,
            current.panel,
          )
            ? {
              ...current,
              show: !current.show,
            }
            : {
              panel: LanguageDocumentation,
              show: true,
            };
        {
          ...settings,
          sidebar:
            SidebarModel.Settings.set_current(
              ~mode,
              toggled,
              settings.sidebar,
            ),
        };
      | Sidebar(SwitchPanel(panel)) =>
        let current = SidebarModel.Settings.current(~mode, settings.sidebar);
        let is_current =
          SidebarModel.Settings.equal_panel(current.panel, panel);
        let switched: SidebarModel.Settings.panel_state =
          if (Model.panel_available(
                ~tutorial_reference_available,
                settings,
                panel,
              )) {
            {
              panel,
              /* Clicking the open panel's tab closes the sidebar */
              show: !current.show || !is_current,
            };
          } else if (is_current) {
            {
              ...current,
              show: false,
            };
          } else {
            current;
          };
        {
          ...settings,
          sidebar:
            SidebarModel.Settings.set_current(
              ~mode,
              switched,
              settings.sidebar,
            ),
        };
      | Sidebar(Problems(ToggleCollapsed(label, cat))) => {
          ...settings,
          sidebar: {
            ...settings.sidebar,
            problems:
              SidebarModel.Settings.toggle_collapsed(
                label,
                cat,
                settings.sidebar.problems,
              ),
          },
        }
      | Sidebar(Problems(ToggleEditorCollapsed(label))) => {
          ...settings,
          sidebar: {
            ...settings.sidebar,
            problems:
              SidebarModel.Settings.toggle_editor_collapsed(
                label,
                settings.sidebar.problems,
              ),
          },
        }
      | Sidebar(Problems(ToggleFlat)) => {
          ...settings,
          sidebar: {
            ...settings.sidebar,
            problems: {
              ...settings.sidebar.problems,
              flat: !settings.sidebar.problems.flat,
            },
          },
        }
      | Sidebar(Problems(ToggleExpanded(id))) => {
          ...settings,
          sidebar: {
            ...settings.sidebar,
            problems:
              SidebarModel.Settings.toggle_expanded(
                id,
                settings.sidebar.problems,
              ),
          },
        }
      | Sidebar(ToggleDebugRaw) => {
          ...settings,
          sidebar: {
            ...settings.sidebar,
            debug_show_raw: !settings.sidebar.debug_show_raw,
          },
        }
      | Sidebar(ToggleDebugExpanded(key)) => {
          ...settings,
          sidebar:
            SidebarModel.Settings.toggle_debug_expanded(
              key,
              settings.sidebar,
            ),
        }
      | Sidebar(ToggleWorkerEncoding(e)) => {
          ...settings,
          sidebar: SidebarModel.Settings.toggle_encoding(e, settings.sidebar),
        }
      | Sidebar(ToggleSettingsFolded(name)) => {
          ...settings,
          sidebar:
            SidebarModel.Settings.toggle_settings_folded(
              name,
              settings.sidebar,
            ),
        }
      | ExplainThis(ToggleShowFeedback) => {
          ...settings,
          explainThis: {
            ...settings.explainThis,
            show_feedback: !settings.explainThis.show_feedback,
          },
        }
      | ExplainThis(SetHighlight(a)) =>
        let highlight: ExplainThisModel.Settings.highlight =
          switch (a, settings.explainThis.highlight) {
          | (Toggle, All) => NoHighlight
          | (Toggle, _) => All
          | (Hover(_), All) => All
          | (Hover(id), _) => One(id)
          | (UnsetHover, All) => All
          | (UnsetHover, _) => NoHighlight
          };
        let explainThis = {
          ...settings.explainThis,
          highlight,
        };
        {
          ...settings,
          explainThis,
        };
      | ShowLogPanel => {
          ...settings,
          show_log_panel:
            !settings.show_log_panel && ExerciseSettings.show_instructor,
        }
      | ShowDebugPanel => {
          ...settings,
          show_debug_panel: !settings.show_debug_panel,
        }
      | Benchmark => {
          ...settings,
          benchmark: !settings.benchmark,
        }
      | Captions => {
          ...settings,
          captions: !settings.captions,
        }
      | SecondaryIcons => {
          ...settings,
          secondary_icons: !settings.secondary_icons,
        }
      | ContextInspector => {
          ...settings,
          context_inspector: !settings.context_inspector,
        }
      | InstructorMode => {
          ...settings, //TODO[Matt]: Make sure instructor mode actually makes prelude read-only
          instructor_mode: !settings.instructor_mode,
        }
      | CompletionDisplay(mode) => {
          ...settings,
          quiver: !CompletionDisplay.equal(mode, Hidden),
          quiver_flagpole: CompletionDisplay.equal(mode, Flag),
        }
      | AutoprobeMode =>
        /* User-facing controls cycle Off<->All; Caret remains an internal
         * mode and is not exposed by the sidebar. */
        {
          ...settings,
          autoprobe_mode:
            Haz3lcore.AutoProbe.(
              switch (settings.autoprobe_mode) {
              | Off => All
              | Caret
              | All => Off
              }
            ),
        }
      | SetAutoprobe(mode)
      | ApplyAutoprobe(mode) => {
          ...settings,
          autoprobe_mode: mode,
        }
      | SampleStickyInPlace =>
        /* '/' toggles sticky */
        Haz3lcore.ProbeProj.Settings.(
          {
            set_sticky(! sticky^);
            settings;
          }
        )
      | ToggleLineNumbers => {
          ...settings,
          line_numbers: !settings.line_numbers,
        }
      | ToggleRelativeLineNumbers => {
          ...settings,
          relative_line_numbers: !settings.relative_line_numbers,
        }
      | CapUndoStack => {
          ...settings,
          cap_undo_stack: !settings.cap_undo_stack,
        }
      | ShowRowLines => {
          ...settings,
          show_row_lines: !settings.show_row_lines,
        }
      | ShowIncrementalDeco => {
          ...settings,
          show_incremental_deco: !settings.show_incremental_deco,
        }
      | SetShortcutOverrides(overrides) =>
        equal_shortcut_overrides(overrides, settings.shortcut_overrides)
          ? settings
          : {
            ...settings,
            shortcut_overrides: overrides,
          }
      | SimpleIndication => {
          ...settings,
          simple_indication: !settings.simple_indication,
        }
      }
    )
    |> return_for(~before=settings, action);
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Model.t;
