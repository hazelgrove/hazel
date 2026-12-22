/* Uses Effect.Prevent_default, deprecated in virtual_dom v0.18 (#3124). */
[@alert "-deprecated"];

open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;
open Js_of_ocaml;
open Util.JsUtil;
open Poly;

let tab = (~tooltip="", icon, action, isActive) => {
  let classes = ["tab"] @ (isActive ? ["active"] : []);
  div(
    ~attrs=[
      clss(classes),
      Attr.on_mousedown_js_of_ocaml(action),
      Attr.title(tooltip),
    ],
    [icon],
  );
};

let switch_to = (~globals: Globals.t, panel: SidebarModel.Settings.panel, _) =>
  Effect.Many([
    globals.inject_global(Set(Sidebar(SwitchPanel(panel)))),
    Effect.Stop_propagation,
    /* Keep editor focus when switching sidebar sections. */
    Effect.Prevent_default,
  ]);

let tab_of =
    (
      ~panel: SidebarModel.Settings.panel,
      ~cls: list(string),
      ~icon: Node.t,
      ~tooltip: string,
      ~globals: Globals.t,
      ~state: SidebarModel.Settings.panel_state,
    )
    : Node.t =>
  div(
    ~attrs=[clss(cls)],
    [
      tab(
        icon,
        ~tooltip,
        switch_to(~globals, panel),
        state.panel == panel && state.show,
      ),
    ],
  );

let explain_this_tab =
    (~globals: Globals.t, ~state: SidebarModel.Settings.panel_state): Node.t =>
  tab_of(
    ~panel=LanguageDocumentation,
    ~cls=["explain-this-button"],
    ~icon=Icons.explain_this,
    ~tooltip="Switch to Language Documentation",
    ~globals,
    ~state,
  );

let assistant_tab =
    (~globals: Globals.t, ~state: SidebarModel.Settings.panel_state): Node.t =>
  tab_of(
    ~panel=HelpfulAssistant,
    ~cls=["assistant-button"],
    ~icon=Icons.hazelnut_agent,
    ~tooltip="Open Hazel Coding Agent",
    ~globals,
    ~state,
  );

let probes_tab =
    (~globals: Globals.t, ~state: SidebarModel.Settings.panel_state): Node.t =>
  tab_of(
    ~panel=Probes,
    ~cls=["probes-button"],
    ~icon=Icons.microscope2,
    ~tooltip="Switch to Probes Panel",
    ~globals,
    ~state,
  );

let log_control_tab =
    (~globals: Globals.t, ~state: SidebarModel.Settings.panel_state): Node.t =>
  tab_of(
    ~panel=LogControl,
    ~cls=["log-control-button"],
    ~icon=Icons.gear,
    ~tooltip="Switch to Log Control Panel",
    ~globals,
    ~state,
  );

let settings_tab =
    (~globals: Globals.t, ~state: SidebarModel.Settings.panel_state): Node.t =>
  tab_of(
    ~panel=Settings,
    ~cls=["settings-button"],
    ~icon=Icons.gear,
    ~tooltip="Switch to Settings",
    ~globals,
    ~state,
  );

let debug_info_tab =
    (~globals: Globals.t, ~state: SidebarModel.Settings.panel_state): Node.t =>
  tab_of(
    ~panel=DebugInfo,
    ~cls=["debug-info-button"],
    ~icon=Icons.info,
    ~tooltip="Switch to Debug Info Panel",
    ~globals,
    ~state,
  );

/* Not a panel: a click saves the session's coverage. Only coverage builds
   have one. */
let coverage_tab: option(Node.t) =
  Option.map(CoverageExport.download, ~f=download =>
    div_c(
      "coverage-button",
      [
        tab(
          Icons.export,
          ~tooltip="Download coverage (.coverage files)",
          _ =>
            Effect.Many([
              Effect.of_sync_fun(download, ()),
              Effect.Stop_propagation,
              Effect.Prevent_default,
            ]),
          false,
        ),
      ],
    )
  );

let problems_tab_icon =
    (counts: list((SidebarModel.Settings.problem_category, int))): Node.t => {
  open SidebarModel.Settings;
  let digit_cls = n =>
    n >= 100 ? "digits-3" : n >= 10 ? "digits-2" : "digits-1";
  /* Aggregate counts by badge group: sum counts sharing the same badge_cls */
  let grouped =
    List.fold_left(
      ~f=
        (acc, (cat, n)) => {
          let cls = category_badge_cls(cat);
          let sev = category_badge_severity(cat);
          let label = category_badge_label(cat);
          switch (List.Assoc.find(acc, cls, ~equal=String.equal)) {
          | Some((total, s, _)) => [
              (cls, (total + n, max(s, sev), label)),
              ...List.Assoc.remove(acc, cls, ~equal=String.equal),
            ]
          | None => [(cls, (n, sev, label)), ...acc]
          };
        },
      ~init=[],
      counts,
    );
  let sorted =
    List.sort(
      ~compare=((_, (_, s1, _)), (_, (_, s2, _))) => compare(s2, s1),
      grouped,
    );
  let (status_class, icon_text, title) =
    switch (List.find(~f=((_, (n, _, _))) => n > 0, sorted)) {
    | Some((cls, (n, _, label))) =>
      let plural = n > 1 ? label ++ "s" : label;
      (
        cls ++ " " ++ digit_cls(n),
        string_of_int(n),
        string_of_int(n) ++ " " ++ plural,
      );
    | None => ("no-errors", {|✓|}, "No errors")
    };
  div(
    ~attrs=[
      clss(["tab-status-indicator", status_class]),
      Attr.title(title),
    ],
    [span(~attrs=[], [text(icon_text)])],
  );
};

let problems_tab =
    (
      ~globals: Globals.t,
      ~state: SidebarModel.Settings.panel_state,
      ~counts: list((SidebarModel.Settings.problem_category, int)),
    )
    : Node.t =>
  tab_of(
    ~panel=Problems,
    ~cls=["problems-button"],
    ~icon=problems_tab_icon(counts),
    ~tooltip="Switch to Problems Panel",
    ~globals,
    ~state,
  );

let task_reference_tab =
    (~globals: Globals.t, ~state: SidebarModel.Settings.panel_state): Node.t =>
  tab_of(
    ~panel=TaskReference,
    ~cls=["task-reference-button"],
    ~icon=Icons.info,
    ~tooltip="Switch to Task Reference",
    ~globals,
    ~state,
  );

let persistent_view =
    (
      ~globals: Globals.t,
      ~state: SidebarModel.Settings.panel_state,
      ~counts: list((SidebarModel.Settings.problem_category, int)),
      ~tutorial_reference: option(TutorialReferencePanel.context),
    ) => {
  /* Unavailable panels get no tab, so `state` alone says which of the
     rendered tabs to highlight. */
  let available =
    Settings.Model.panel_available(
      ~tutorial_reference_available=Option.is_some(tutorial_reference),
      globals.settings,
    );
  div(
    ~attrs=[Attr.id("persistent")],
    [
      /* touch screens only (CSS): there is no Cmd+Z to put a drag back */
      div_c(
        "touch-history",
        [
          tab(
            ~tooltip="Undo",
            Icons.undo,
            _ =>
              Effect.Many([
                globals.inject_global(Undo),
                Effect.Stop_propagation,
                Effect.Prevent_default,
              ]),
            false,
          ),
          div_c(
            "redo",
            [
              tab(
                ~tooltip="Redo",
                Icons.undo,
                _ =>
                  Effect.Many([
                    globals.inject_global(Redo),
                    Effect.Stop_propagation,
                    Effect.Prevent_default,
                  ]),
                false,
              ),
            ],
          ),
        ],
      ),
      div_c(
        "tabs",
        (
          available(TaskReference)
            ? [task_reference_tab(~globals, ~state)] : []
        )
        @ [
          explain_this_tab(~globals, ~state),
          assistant_tab(~globals, ~state),
          probes_tab(~globals, ~state),
          problems_tab(~globals, ~state, ~counts),
          settings_tab(~globals, ~state),
        ]
        @ (
          available(LogControl) ? [log_control_tab(~globals, ~state)] : []
        )
        @ (available(DebugInfo) ? [debug_info_tab(~globals, ~state)] : [])
        @ Option.to_list(coverage_tab),
      ),
    ],
  );
};

let updateElementStyles = (new_width: int) => {
  let elements = [
    ("side-bar", "width"),
    ("prompt-display-container", "right"),
    ("history-menu", "right"),
  ];
  List.iter(
    ~f=
      ((id, style)) => {
        switch (get_elem_by_id_opt(id)) {
        | Some(elem) =>
          let value =
            String.equal(style, "width")
              ? string_of_int(new_width) ++ "px"
              : string_of_int(new_width + 20) ++ "px";
          let elem_style = Js.Unsafe.coerce(elem)##.style;
          switch (style) {
          | "width" => elem_style##.width := Js.string(value)
          | "right" => elem_style##.right := Js.string(value)
          | _ => ()
          };
        | None => ()
        }
      },
    elements,
  );
};

let resetElementStyles = () => {
  let elements = [
    ("side-bar", "width"),
    ("prompt-display-container", "right"),
    ("history-menu", "right"),
  ];
  List.iter(
    ~f=
      ((id, style)) => {
        switch (get_elem_by_id_opt(id)) {
        | Some(elem) =>
          let elem_style = Js.Unsafe.coerce(elem)##.style;
          switch (style) {
          | "width" => elem_style##.width := Js.string("")
          | "right" => elem_style##.right := Js.string("")
          | _ => ()
          };
        | None => ()
        }
      },
    elements,
  );
};

let resize_handle = (): Node.t => {
  let isResizing = ref(false);

  let rec handle_mousemove = event => {
    if (isResizing^) {
      let current_x = Js.Unsafe.coerce(event)##.clientX;
      let window_width = Dom_html.window##.innerWidth;
      let persistent_width = 38.9;
      let new_width =
        max(400, window_width - current_x - int_of_float(persistent_width));
      updateElementStyles(new_width);
    };
    ();
  }
  and handle_mouseup = _ => {
    isResizing := false;
    let doc = Js.Unsafe.coerce(Dom_html.document);
    let _ = doc##removeEventListener("mousemove", handle_mousemove);
    let _ = doc##removeEventListener("mouseup", handle_mouseup);
    ();
  };

  let handle_mousedown = _ => {
    isResizing := true;
    let doc = Js.Unsafe.coerce(Dom_html.document);
    let _ = doc##addEventListener("mousemove", handle_mousemove);
    let _ = doc##addEventListener("mouseup", handle_mouseup);
    Effect.Ignore;
  };

  div(
    ~attrs=[
      clss(["resize-handle"]),
      Attr.on_mousedown_js_of_ocaml(handle_mousedown),
    ],
    [],
  );
};

/* Resolved panel to render, carrying the tutorial reference context when
   TaskReference is active so the view cannot hit an unavailable branch. */
type resolved_panel =
  | LanguageDocumentation
  | HelpfulAssistant
  | Probes
  | LogControl
  | Problems
  | TaskReference(TutorialReferencePanel.context)
  | DebugInfo
  | Settings;

let resolve_panel =
    (
      ~state: SidebarModel.Settings.panel_state,
      ~settings: Settings.Model.t,
      ~tutorial_reference: option(TutorialReferencePanel.context),
    )
    : option(resolved_panel) =>
  if (!
        Settings.Model.panel_visible(
          ~tutorial_reference_available=Option.is_some(tutorial_reference),
          settings,
          state,
        )) {
    None;
  } else {
    switch (state.panel) {
    | TaskReference =>
      Option.map(tutorial_reference, ~f=context => TaskReference(context))
    | LanguageDocumentation => Some(LanguageDocumentation)
    | HelpfulAssistant => Some(HelpfulAssistant)
    | Probes => Some(Probes)
    | LogControl => Some(LogControl)
    | Problems => Some(Problems)
    | DebugInfo => Some(DebugInfo)
    | Settings => Some(Settings)
    };
  };

/* The panel to render, or None when the sidebar is closed or the selected
   panel is unavailable (disabled, or a lesson without a reference panel).
   Never falls back to LanguageDocumentation. */
let active_panel =
    (
      ~mode: EditorMode.t,
      ~settings: Settings.Model.t,
      ~tutorial_reference: option(TutorialReferencePanel.context),
    )
    : option(SidebarModel.Settings.panel) =>
  Option.map(
    resolve_panel(
      ~state=SidebarModel.Settings.current(~mode, settings.sidebar),
      ~settings,
      ~tutorial_reference,
    ),
    ~f=
      fun
      | TaskReference(_) => SidebarModel.Settings.TaskReference
      | LanguageDocumentation => LanguageDocumentation
      | HelpfulAssistant => HelpfulAssistant
      | Probes => Probes
      | LogControl => LogControl
      | Problems => Problems
      | DebugInfo => DebugInfo
      | Settings => Settings,
  );

let view =
    (
      ~globals: Globals.t,
      ~cursor: Cursor.cursor(Editors.Update.t),
      ~explain_this_inject,
      ~explainThisModel: ExplainThisModel.t,
      ~log_model: LogSidebar.Model.t,
      ~log_count: int,
      ~editors_inject,
      ~editors: Editors.Model.t,
      ~selection: Editors.Selection.t,
      ~editor: CodeWithStatics.Model.t,
      ~problem_editors:
         list((option(string), list(CodeWithStatics.Model.t))),
      ~signal,
      ~tutorial_reference: option(TutorialReferencePanel.context),
    ) => {
  let problem_collection =
    Haz3lcore.ProblemCollection.make(
      ~display_warnings=globals.settings.core.display_warnings,
      List.map(
        ~f=
          ((label, editors: list(CodeWithStatics.Model.t))) =>
            Haz3lcore.ProblemCollection.{
              label,
              sources:
                List.map(
                  ~f=
                    (e: CodeWithStatics.Model.t) =>
                      Haz3lcore.ProblemCollection.{
                        statics: e.statics,
                        syntax: e.editor.syntax,
                      },
                  editors,
                ),
            },
        problem_editors,
      ),
    );
  let counts = problem_collection.counts;
  /* See Page.calculate: use the live selection so Prelude/Setup focus
     doesn't show up as "in a derivation" via the stale model.pos. */
  let derivation_info =
    Editors.Selection.get_derivation_info(~selection, editors);
  let state =
    SidebarModel.Settings.current(
      ~mode=Editors.Model.mode_of(editors),
      globals.settings.sidebar,
    );
  let sub =
    switch (
      resolve_panel(~state, ~settings=globals.settings, ~tutorial_reference)
    ) {
    | Some(panel) =>
      div(
        ~attrs=[Attr.id("side-bar"), Attr.tabindex(1)],
        [
          /* phones only (CSS): tap or swipe down to close the panel
             (touch captures the pointer, so a swipe's release lands
             here too) */
          div(
            ~attrs=[
              clss(["sheet-grabber"]),
              Attr.title("Close"),
              Attr.on_pointerup_js_of_ocaml(_ =>
                globals.inject_global(Set(Sidebar(ToggleShow)))
              ),
            ],
            [div_c("sheet-grabber-pill", [])],
          ),
          resize_handle(),
          switch (panel) {
          | LanguageDocumentation =>
            ExplainThis.view(
              ~globals,
              ~inject=explain_this_inject,
              ~explainThisModel,
              {
                cursor: cursor.info,
                deduction: derivation_info,
              },
            )
          | HelpfulAssistant =>
            AgentView.view(~globals, ~editors_inject, ~editors, ~signal)
          | Probes =>
            ProbeSidebar.view(
              ~globals,
              ~explain_this_inject,
              ~cursor,
              ~editor,
            )
          | LogControl =>
            LogSidebar.view(
              ~globals,
              ~model=log_model,
              ~log_entries_count=log_count,
            )
          | Problems =>
            ProblemSidebar.view(
              ~globals,
              ~cursor,
              ~collection=problem_collection,
            )
          | TaskReference(context) =>
            TutorialReferencePanel.view(
              ~globals,
              ~explain_this_inject,
              ~editor,
              context,
            )
          | DebugInfo => DebugSidebar.view(~globals, ~cursor)
          | Settings => SettingsPanel.view(~globals, ~editors_inject)
          },
        ],
      )
    | None =>
      resetElementStyles();
      div([]);
    };
  div(
    ~attrs=[Attr.id("sidebars")],
    [sub, persistent_view(~globals, ~state, ~counts, ~tutorial_reference)],
  );
};
