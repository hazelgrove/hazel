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
    sidebar_width: int,
    /* Until the first explicit choice, show it where there is room. */
    outline_visible: option(bool),
    outline_width: int,
    [@sexp.default false]
    quiver_flagpole: bool,
    quiver: bool, /* Show completion visualization (quiver arrows) */
    autoprobe_mode: Haz3lcore.AutoProbe.t,
    agent_globals: AgentGlobals.Model.t,
    line_numbers: bool,
    relative_line_numbers: bool,
    show_row_lines: bool,
    show_incremental_deco: bool,
    /* Shortcut overrides derived from the Shortcuts config slide: a
       ContextualAction label to its resolved hotkey, or None for an action
       the config leaves Unbound. Applied when the command palette is built
       (NinjaKeys.initialize), so it survives palette rebuilds and reloads. */
    shortcut_overrides: list((string, option(string))),
    simple_indication: bool,
    /* the ⇓ toggle: a Scratch or Documentation program's value in a
       drawer after the program */
    tail_probe: bool,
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
      incremental_eval: true,
      auto_reindent: true,
      format_shortcut: Language.CoreSettings.FormatShortcut.Spaces,
      indentation_ux: true,
      flip_animations: true,
      display_warnings: true,
      show_implicit_quantifiers: false,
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
    sidebar_width: 400,
    outline_visible: None,
    outline_width: 224,
    quiver_flagpole: false,
    quiver: true, /* On by default (andrew 2026-07-09) */
    autoprobe_mode: Off,
    agent_globals: AgentGlobals.init(),
    line_numbers: false,
    relative_line_numbers: false,
    show_row_lines: false,
    show_incremental_deco: false,
    shortcut_overrides: [],
    simple_indication: false,
    tail_probe: true,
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

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = t;
};

/* Only the show-all preference outlives the links on the current page. */
let clear_link_targets =
    (highlight: ExplainThisModel.Settings.highlight)
    : ExplainThisModel.Settings.highlight =>
  switch (highlight) {
  | All => All
  | NoHighlight
  | One(_, _, _) => NoHighlight
  };

module Store = {
  exception Unsupported_format(string);

  /* Collapsed Problems sections can now name the Runtime category. */
  let version = "3";
  let reject = () =>
    raise(
      Unsupported_format(
        "Unsupported settings format. Expected format " ++ version ++ ".",
      ),
    );

  include Store.F({
    [@deriving (show({ with_path: false }), yojson)]
    type t = Model.persistent;

    /* The settings record is also the settings section of Export All.
       Check its format before decoding any preferences. */
    let format = Sexplib.Sexp.List([Atom("format"), Atom(version)]);
    let sexp_of_t = (settings: t) => {
      let explainThis = settings.explainThis;
      let highlight = clear_link_targets(explainThis.highlight);
      switch (
        Model.sexp_of_persistent({
          ...settings,
          explainThis: {
            ...explainThis,
            highlight,
          },
        })
      ) {
      | List(fields) => Sexplib.Sexp.List([format, ...fields])
      /* The derived serializer for the settings record emits a field list. */
      | Atom(_) => assert(false)
      };
    };
    let t_of_sexp = (data: Sexplib.Sexp.t) =>
      switch (data) {
      | List([header, ...fields]) when Sexplib.Sexp.equal(header, format) =>
        Model.persistent_of_sexp(List(fields))
      | List(_)
      | Atom(_) => reject()
      };

    let key = Store.Settings;
    let default = () => Model.init;
  });

  /* Validate the settings before Import All saves even the outgoing page. */
  let import = (~before=() => (), data) => {
    let settings = deserialize(data, reject);
    before();
    save(settings);
  };
  let export = () => serialize(load());
};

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
    | SidebarWidth(int)
    | ShowOutline(bool)
    | OutlineWidth(int)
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
    | ShowRowLines
    | ShowIncrementalDeco
    | SetShortcutOverrides(list((string, option(string))))
    | SimpleIndication
    | TailProbe;

  /* Checking a choice enables its prerequisites. Unchecking it leaves
     them alone, even when the choice was waiting for them. */
  let prerequisite_after_toggle = (~chosen, prerequisite) =>
    !chosen || prerequisite;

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
      | SidebarWidth(width) => {
          ...settings,
          sidebar_width: width,
        }
      | ShowOutline(visible) => {
          ...settings,
          outline_visible: Some(visible),
        }
      | OutlineWidth(width) => {
          ...settings,
          outline_width: width,
        }
      | Statics => {
          ...settings,
          core: {
            ...settings.core,
            statics: !settings.core.statics,
          },
        }
      | Elaborate => {
          ...settings,
          core: {
            ...settings.core,
            statics:
              prerequisite_after_toggle(
                ~chosen=settings.core.elaborate,
                settings.core.statics,
              ),
            elaborate: !settings.core.elaborate,
          },
        }
      | Dynamics => {
          ...settings,
          core: {
            ...settings.core,
            statics:
              prerequisite_after_toggle(
                ~chosen=settings.core.dynamics,
                settings.core.statics,
              ),
            dynamics: !settings.core.dynamics,
          },
        }
      | ProbeAll => {
          ...settings,
          core: {
            ...settings.core,
            statics:
              prerequisite_after_toggle(
                ~chosen=settings.core.probe_all,
                settings.core.statics,
              ),
            dynamics:
              prerequisite_after_toggle(
                ~chosen=settings.core.probe_all,
                settings.core.dynamics,
              ),
            probe_all: !settings.core.probe_all,
          },
        }
      | IncrementalEval => {
          ...settings,
          core: {
            ...settings.core,
            statics:
              prerequisite_after_toggle(
                ~chosen=settings.core.incremental_eval,
                settings.core.statics,
              ),
            dynamics:
              prerequisite_after_toggle(
                ~chosen=settings.core.incremental_eval,
                settings.core.dynamics,
              ),
            incremental_eval: !settings.core.incremental_eval,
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
            statics:
              prerequisite_after_toggle(
                ~chosen=settings.core.assist,
                settings.core.statics,
              ),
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
            statics:
              prerequisite_after_toggle(
                ~chosen=settings.core.display_warnings,
                settings.core.statics,
              ),
            display_warnings: !settings.core.display_warnings,
          },
        }
      | ShowImplicitQuantifiers => {
          ...settings,
          core: {
            ...settings.core,
            show_implicit_quantifiers:
              !settings.core.show_implicit_quantifiers,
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
          | (Toggle, NoHighlight | One(_, _, _)) => All
          | (Clear, highlight) => clear_link_targets(highlight)
          | (Enter(_, _) | Leave(_), All) => All
          | (Leave(_), NoHighlight) => NoHighlight
          | (Enter(input, id), NoHighlight) => One(input, id, None)
          | (Enter(input, id), One(active, current, other)) =>
            One(
              input,
              id,
              Poly.equal(input, active) ? other : Some(current),
            )
          | (Leave(input), One(active, current, other)) =>
            if (!Poly.equal(input, active)) {
              One(active, current, None);
            } else {
              switch (other) {
              | None => NoHighlight
              | Some(id) =>
                let remaining: ExplainThisModel.Settings.input =
                  switch (active) {
                  | Pointer => Focus
                  | Focus => Pointer
                  };
                One(remaining, id, None);
              };
            }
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
      | SetAutoprobe(mode) => {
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
      | ShowRowLines => {
          ...settings,
          show_row_lines: !settings.show_row_lines,
        }
      | ShowIncrementalDeco => {
          ...settings,
          show_incremental_deco: !settings.show_incremental_deco,
        }
      | SetShortcutOverrides(overrides) => {
          ...settings,
          shortcut_overrides: overrides,
        }
      | SimpleIndication => {
          ...settings,
          simple_indication: !settings.simple_indication,
        }
      | TailProbe => {
          ...settings,
          tail_probe: !settings.tail_probe,
        }
      }
    )
    |> Updated.return(
         ~scroll=Never,
         /* The sample menu lives entirely in the view. Opening it
            changes neither the program nor the owner of a measurement. */
         ~is_edit=
           switch (action) {
           | SampleStickyInPlace => false
           | _ => true
           },
         ~historic=
           switch (action) {
           | SampleStickyInPlace
           | SidebarWidth(_)
           | OutlineWidth(_)
           | ShowOutline(_)
           | Evaluation(ShowSettings) => false
           | Captions
           | SecondaryIcons
           | Statics
           | Dynamics
           | IncrementalEval
           | ProbeAll
           | AutoReindent
           | FormatShortcut(_)
           | SelectionChunkiness
           | Assist
           | Elaborate
           | Benchmark
           | ContextInspector
           | InstructorMode
           | ShowLogPanel
           | ShowDebugPanel
           | Evaluation(_)
           | Sidebar(_)
           | ExplainThis(_)
           | DisplayWarnings
           | ShowImplicitQuantifiers
           | FlipAnimations
           | CompletionDisplay(_)
           | AutoprobeMode
           | SetAutoprobe(_)
           | TailProbe
           | ToggleLineNumbers
           | ToggleRelativeLineNumbers
           | ShowRowLines
           | ShowIncrementalDeco
           | SetShortcutOverrides(_)
           | SimpleIndication => true
           },
       );
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Model.t;
