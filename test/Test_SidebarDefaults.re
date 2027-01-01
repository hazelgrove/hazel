open Alcotest;
open Web;

let panel_testable =
  testable(
    Fmt.of_to_string(SidebarModel.Settings.show_panel),
    SidebarModel.Settings.equal_panel,
  );

let state_testable =
  testable(
    Fmt.of_to_string(SidebarModel.Settings.show_panel_state),
    SidebarModel.Settings.equal_panel_state,
  );

let mode_testable =
  testable(Fmt.of_to_string(EditorMode.show), EditorMode.equal);

let state =
    (panel: SidebarModel.Settings.panel, show: bool)
    : SidebarModel.Settings.panel_state => {
  panel,
  show,
};

let task_reference_open = state(TaskReference, true);
let closed = state(LanguageDocumentation, false);

let default_for = (mode: EditorMode.t) =>
  switch (mode) {
  | Tutorial => task_reference_open
  | Scratch
  | Documentation
  | Exercises
  | Config => closed
  };

let state_in = (mode: EditorMode.t, settings: Settings.Model.t) =>
  SidebarModel.Settings.current(~mode, settings.sidebar);

let with_state =
    (
      mode: EditorMode.t,
      s: SidebarModel.Settings.panel_state,
      settings: Settings.Model.t,
    )
    : Settings.Model.t => {
  ...settings,
  sidebar: SidebarModel.Settings.set_current(~mode, s, settings.sidebar),
};

/* Every mode's state, so a check can show that one action or mode switch
   touched exactly the entries it should. */
let check_all_modes =
    (msg: string, expected: EditorMode.t => SidebarModel.Settings.panel_state)
    : (Settings.Model.t => unit) =>
  settings =>
    List.iter(EditorMode.all, ~f=mode =>
      check(
        state_testable,
        msg ++ " (" ++ EditorMode.show(mode) ++ ")",
        expected(mode),
        state_in(mode, settings),
      )
    );

let mode_of = (page: Page.Model.t) => Editors.Model.mode_of(page.editors);

let current_state = (page: Page.Model.t) =>
  state_in(mode_of(page), page.globals.settings);

let page_update = (action: Page.Update.t, model: Page.Model.t): Page.Model.t =>
  Page.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action=_ => (),
    action,
    model,
  ).
    model;

let switch_mode = (mode: EditorMode.t) =>
  page_update(Editors(SwitchMode(mode)));
let sidebar = (action: SidebarModel.Settings.action) =>
  page_update(Globals(Set(Sidebar(action))));

let check_page =
    (
      msg: string,
      ~mode: EditorMode.t,
      ~expected: SidebarModel.Settings.panel_state,
      page: Page.Model.t,
    ) => {
  check(mode_testable, msg ++ ": mode", mode, mode_of(page));
  check(state_testable, msg ++ ": sidebar", expected, current_state(page));
};

let with_clean_tutorial_state = f => {
  let saved_probe_settings = Haz3lcore.ProbeProj.Settings.s^;
  HazelDB.kv_clear();
  Exn.protect(
    ~f,
    ~finally=() => {
      TutorialSlideInit.maybe_apply_on_change(
        ~autoprobe=Off,
        ~set_autoprobe=_ => (),
        None,
      );
      Haz3lcore.ProbeProj.Settings.s := saved_probe_settings;
      HazelDB.kv_clear();
    },
  );
};

/* Switching to Config opens both editors. For the sidebar checks only
   their mode matters, so give them short saved programs. The full run
   also exercises the built-in slides. */
let small_config = () =>
  if (QuickAndSlow.is_quick_run) {
    let slides =
      List.map(ConfigurationMode.Model.all_of_config_type, ~f=kind =>
        (
          ConfigurationMode.Model.persistence_key(kind),
          Some(
            CellEditor.Model.from_persistent_zipper(
              ~root=Exp,
              Haz3lcore.PersistentZipper.of_slide_text("1"),
            ),
          ),
        )
      );
    ConfigurationMode.StoreConfig.save((0, slides));
  };

/* Defaults */

let init_per_mode_defaults = () =>
  check_all_modes(
    "Settings.Model.init: only Tutorial opens a sidebar (TaskReference)",
    default_for,
    Settings.Model.init,
  );

/* Slow because a separate Page.Store.load for each starting mode
   exercises the persisted choice of slide. The quick check above
   covers the defaults in the settings alone. */
let fresh_visit_by_mode = () =>
  with_clean_tutorial_state(() => {
    let fresh = Page.Store.load();
    check_page(
      "fresh Page.Store.load",
      ~mode=Tutorial,
      ~expected=task_reference_open,
      fresh,
    );
    check_all_modes(
      "fresh Page.Store.load",
      default_for,
      fresh.globals.settings,
    );
    /* Starting in each other mode (as a share link or a saved MODE would)
       shows that mode's own default. */
    List.iter(
      List.filter(EditorMode.all, ~f=mode =>
        !EditorMode.equal(mode, Tutorial)
      ),
      ~f=mode => {
        HazelDB.kv_clear();
        if (EditorMode.equal(mode, Config)) {
          small_config();
        };
        Editors.StoreMode.save(mode);
        check_page(
          "fresh visit starting in " ++ EditorMode.show(mode),
          ~mode,
          ~expected=default_for(mode),
          Page.Store.load(),
        );
      },
    );
  });

/* A reset builds every lesson twice, which takes seconds. */
let reset_by_mode = () =>
  with_clean_tutorial_state(() =>
    check_all_modes(
      "Page.Model.reset",
      default_for,
      Page.Model.reset().globals.settings,
    )
  );

/* Mode switches */

let scratch_panel_survives_tutorial = () =>
  with_clean_tutorial_state(() => {
    let scratch = OneLessonPage.first() |> switch_mode(Scratch);
    check_page(
      "Scratch starts closed",
      ~mode=Scratch,
      ~expected=closed,
      scratch,
    );
    let probes = scratch |> sidebar(SwitchPanel(Probes));
    check_page(
      "Scratch opens Probes",
      ~mode=Scratch,
      ~expected=state(Probes, true),
      probes,
    );
    let tutorial = probes |> switch_mode(Tutorial);
    check_page(
      "Tutorial still shows its TaskReference",
      ~mode=Tutorial,
      ~expected=task_reference_open,
      tutorial,
    );
    check_page(
      "back in Scratch, Probes is still open",
      ~mode=Scratch,
      ~expected=state(Probes, true),
      tutorial |> switch_mode(Scratch),
    );
  });

let tutorial_closed_survives_scratch = () =>
  with_clean_tutorial_state(() => {
    let fresh = OneLessonPage.first();
    /* Clicking the open TaskReference tab closes the sidebar whether or not
       this slide has a reference panel. */
    let tutorial_closed = fresh |> sidebar(SwitchPanel(TaskReference));
    check_page(
      "Tutorial closed",
      ~mode=Tutorial,
      ~expected=state(TaskReference, false),
      tutorial_closed,
    );
    let scratch_probes =
      tutorial_closed
      |> switch_mode(Scratch)
      |> sidebar(SwitchPanel(Probes));
    check_page(
      "Scratch opens Probes",
      ~mode=Scratch,
      ~expected=state(Probes, true),
      scratch_probes,
    );
    check_page(
      "back in Tutorial, the sidebar stays closed",
      ~mode=Tutorial,
      ~expected=state(TaskReference, false),
      scratch_probes |> switch_mode(Tutorial),
    );
  });

let config_round_trip_keeps_both_sidebars = () =>
  with_clean_tutorial_state(() => {
    small_config();
    let tutorial_settings =
      OneLessonPage.first() |> sidebar(SwitchPanel(Settings));
    check_page(
      "Tutorial opens Settings",
      ~mode=Tutorial,
      ~expected=state(Settings, true),
      tutorial_settings,
    );
    let config =
      tutorial_settings |> page_update(Editors(ShowConfig(Shortcuts)));
    check_page(
      "Edit Shortcuts shows Config's own (default) sidebar",
      ~mode=Config,
      ~expected=closed,
      config,
    );
    let config_problems = config |> sidebar(SwitchPanel(Problems));
    let back = config_problems |> switch_mode(Tutorial);
    check_page(
      "back in Tutorial, Settings is still open",
      ~mode=Tutorial,
      ~expected=state(Settings, true),
      back,
    );
    check_page(
      "Config remembers its own Problems sidebar",
      ~mode=Config,
      ~expected=state(Problems, true),
      back |> page_update(Editors(ShowConfig(Shortcuts))),
    );
  });

let scratch_documentation_round_trip = () =>
  with_clean_tutorial_state(() => {
    let scratch_probes =
      OneLessonPage.first()
      |> switch_mode(Scratch)
      |> sidebar(SwitchPanel(Probes));
    let documentation = scratch_probes |> switch_mode(Documentation);
    check_page(
      "Documentation shows its own (closed) sidebar",
      ~mode=Documentation,
      ~expected=closed,
      documentation,
    );
    let documentation_open = documentation |> sidebar(ToggleShow);
    check_page(
      "ToggleShow in Documentation opens LanguageDocumentation",
      ~mode=Documentation,
      ~expected=state(LanguageDocumentation, true),
      documentation_open,
    );
    let scratch = documentation_open |> switch_mode(Scratch);
    check_page(
      "back in Scratch, Probes is still open",
      ~mode=Scratch,
      ~expected=state(Probes, true),
      scratch,
    );
    check_page(
      "Documentation kept its open LanguageDocumentation",
      ~mode=Documentation,
      ~expected=state(LanguageDocumentation, true),
      scratch |> switch_mode(Documentation),
    );
    let exercises = scratch |> switch_mode(Exercises);
    check_page(
      "Exercises shows its own (closed) sidebar",
      ~mode=Exercises,
      ~expected=closed,
      exercises,
    );
  });

/* Sidebar actions */

let actions_update_only_current_mode = () => {
  let step = (~mode, ~tutorial_reference_available=false, action, settings) =>
    Settings.Update.update(
      ~mode,
      ~tutorial_reference_available,
      ~action=Sidebar(action),
      ~settings,
    ).
      model;
  let only = (mode, s, m) => EditorMode.equal(m, mode) ? s : default_for(m);
  let s0 = Settings.Model.init;

  let s1 = s0 |> step(~mode=Scratch, ToggleShow);
  check_all_modes(
    "ToggleShow in Scratch opens only Scratch",
    only(Scratch, state(LanguageDocumentation, true)),
    s1,
  );
  check_all_modes(
    "second ToggleShow closes it again",
    default_for,
    s1 |> step(~mode=Scratch, ToggleShow),
  );

  let s3 = s0 |> step(~mode=Exercises, SwitchPanel(Probes));
  check_all_modes(
    "SwitchPanel opens a closed sidebar",
    only(Exercises, state(Probes, true)),
    s3,
  );
  let s4 = s3 |> step(~mode=Exercises, SwitchPanel(Problems));
  check_all_modes(
    "SwitchPanel to another panel keeps it open",
    only(Exercises, state(Problems, true)),
    s4,
  );
  check_all_modes(
    "SwitchPanel to the open panel closes it",
    only(Exercises, state(Problems, false)),
    s4 |> step(~mode=Exercises, SwitchPanel(Problems)),
  );

  check_all_modes(
    "ToggleShow on an available TaskReference closes Tutorial",
    only(Tutorial, state(TaskReference, false)),
    s0 |> step(~mode=Tutorial, ~tutorial_reference_available=true, ToggleShow),
  );
  check_all_modes(
    "ToggleShow on an unavailable TaskReference opens LanguageDocumentation",
    only(Tutorial, state(LanguageDocumentation, true)),
    s0 |> step(~mode=Tutorial, ToggleShow),
  );

  /* TaskReference cannot be selected outside Tutorial */
  List.iter([EditorMode.Scratch, Documentation, Exercises, Config], ~f=mode =>
    check_all_modes(
      "SwitchPanel(TaskReference) in "
      ++ EditorMode.show(mode)
      ++ " leaves it closed",
      default_for,
      s0 |> step(~mode, SwitchPanel(TaskReference)),
    )
  );

  /* Shared sub-panel settings are not per mode */
  let flat = s0 |> step(~mode=Scratch, Problems(ToggleFlat));
  check(
    bool,
    "Problems settings are shared",
    true,
    flat.sidebar.problems.flat,
  );
  check_all_modes("ToggleFlat leaves every sidebar alone", default_for, flat);
};

let active_panel_no_fallback = () => {
  let sample_ctx =
    Some(
      TutorialReferencePanel.{
        reference: Some("ref"),
        probe_config: None,
      },
    );
  let active = (~mode, ~tutorial_reference, settings: Settings.Model.t) =>
    Sidebar.active_panel(~mode, ~settings, ~tutorial_reference);
  let init = Settings.Model.init;
  check(
    option(panel_testable),
    "TaskReference with no tutorial reference renders closed (no ExplainThis fallback)",
    None,
    active(~mode=Tutorial, ~tutorial_reference=None, init),
  );
  check(
    option(panel_testable),
    "TaskReference with tutorial reference renders TaskReference",
    Some(TaskReference),
    active(~mode=Tutorial, ~tutorial_reference=sample_ctx, init),
  );
  check(
    option(panel_testable),
    "closed sidebar renders None",
    None,
    active(~mode=Scratch, ~tutorial_reference=None, init),
  );
  check(
    option(panel_testable),
    "explicit LanguageDocumentation renders outside Tutorial",
    Some(LanguageDocumentation),
    active(
      ~mode=Scratch,
      ~tutorial_reference=None,
      init |> with_state(Scratch, state(LanguageDocumentation, true)),
    ),
  );
};

let active_panel_of = (page: Page.Model.t) =>
  Sidebar.active_panel(
    ~mode=mode_of(page),
    ~settings=page.globals.settings,
    ~tutorial_reference=Page.Model.tutorial_reference_of(page.editors),
  );

let find_lesson = title => OneLessonPage.lesson(title);

/* A Tutorial page on one lesson, with TaskReference selected. */
let make_tutorial_page = (spec: Tutorial.spec, ~show: bool): Page.Model.t =>
  OneLessonPage.of_lesson(
    ~settings=
      Settings.Model.init |> with_state(Tutorial, state(TaskReference, show)),
    spec,
  );

let toggle_show_on_referenceless_tutorial_slide = () =>
  with_clean_tutorial_state(() => {
    /* Slide without a reference panel: ToggleShow opens LanguageDocumentation
       instead of silently toggling an invisible TaskReference. */
    let no_ref_spec = find_lesson("Probes / Tasks Ahead");
    check(
      bool,
      "Probes / Tasks Ahead has no tutorial reference panel",
      true,
      Option.is_none(TutorialReferencePanel.of_lesson(no_ref_spec)),
    );
    List.iter(
      [true, false],
      ~f=initial_show => {
        let page = make_tutorial_page(no_ref_spec, ~show=initial_show);
        check(
          option(panel_testable),
          "TaskReference on referenceless slide renders nothing",
          None,
          active_panel_of(page),
        );
        let after_open = page |> sidebar(ToggleShow);
        check_page(
          "ToggleShow on referenceless slide",
          ~mode=Tutorial,
          ~expected=state(LanguageDocumentation, true),
          after_open,
        );
        check(
          option(panel_testable),
          "ToggleShow on referenceless slide yields visible active_panel",
          Some(LanguageDocumentation),
          active_panel_of(after_open),
        );
        check_page(
          "second ToggleShow closes sidebar again",
          ~mode=Tutorial,
          ~expected=state(LanguageDocumentation, false),
          after_open |> sidebar(ToggleShow),
        );
        check_all_modes(
          "referenceless ToggleShow leaves other modes alone",
          m =>
            EditorMode.equal(m, Tutorial)
              ? state(LanguageDocumentation, true) : default_for(m),
          after_open.globals.settings,
        );
      },
    );

    /* Slide with a reference panel: ToggleShow toggles TaskReference normally. */
    let with_ref_spec = find_lesson("Probes / Arithmetic and Holes");
    check(
      bool,
      "Probes / Arithmetic and Holes has a tutorial reference panel",
      true,
      Option.is_some(TutorialReferencePanel.of_lesson(with_ref_spec)),
    );
    let ref_page = make_tutorial_page(with_ref_spec, ~show=true);
    check(
      option(panel_testable),
      "reference slide renders TaskReference",
      Some(TaskReference),
      active_panel_of(ref_page),
    );
    let closed_ref = ref_page |> sidebar(ToggleShow);
    check_page(
      "ToggleShow on reference slide closes TaskReference",
      ~mode=Tutorial,
      ~expected=state(TaskReference, false),
      closed_ref,
    );
    check_page(
      "second ToggleShow on reference slide reopens TaskReference",
      ~mode=Tutorial,
      ~expected=task_reference_open,
      closed_ref |> sidebar(ToggleShow),
    );
  });

/* Exercise the key handlers on the actual separators. Moving the left
   and right edges in opposite directions must save the same width. */
let resize_keys = () => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let resize = (side, width, key) => {
    let saved = ref(None);
    let save = w => {
      saved := Some(w);
      Ui_effect.Ignore;
    };
    let handle =
      PanelResize.view(~side, ~minimum=300, ~maximum=500, ~save, width)
      |> H.unsafe_convert_exn;
    FakePage.keydown(handle, key);
    saved^;
  };
  List.iter(
    [(301, 300, 317), (400, 384, 416), (499, 483, 500)],
    ~f=((start, smaller, larger)) => {
      check(
        option(int),
        "shrink outline",
        Some(smaller),
        resize(Left, start, "ArrowLeft"),
      );
      check(
        option(int),
        "shrink sidebar",
        Some(smaller),
        resize(Right, start, "ArrowRight"),
      );
      check(
        option(int),
        "grow outline",
        Some(larger),
        resize(Left, start, "ArrowRight"),
      );
      check(
        option(int),
        "grow sidebar",
        Some(larger),
        resize(Right, start, "ArrowLeft"),
      );
    },
  );
};

/* The browser owns pointer capture and supplies the panel's actual
   width, which a narrow grid can constrain below its saved width. */
let with_handle = (side: PanelResize.side, save, run) =>
  Test_HazelDOM.with_page(() => {
    open Js_of_ocaml;
    let handle =
      PanelResize.view(~side, ~minimum=300, ~maximum=500, ~save, 400)
      |> Virtual_dom.Vdom.Node.to_dom_js_of_ocaml;
    let capture =
      Js.Unsafe.pure_js_expr(
        {|(function (el) {
      let captured;
      el.getAttribute = k => el[k] ?? null;
      el.setPointerCapture = id => { captured = id; };
      el.hasPointerCapture = id => captured === id;
      el.releasePointerCapture = id => { if (id === captured) captured = undefined; };
    })|},
      );
    let _: unit = Js.Unsafe.fun_call(capture, [|Js.Unsafe.inject(handle)|]);
    let style = Js.Unsafe.obj([||]);
    let panel =
      Js.Unsafe.obj([|
        ("style", style),
        ("offsetWidth", Js.Unsafe.inject(380)),
      |]);
    let id =
      switch (side) {
      | Left => "outline-sidebar"
      | Right => "side-bar"
      };
    let get = name =>
      String.equal(Js.to_string(name), id)
        ? panel : Js.Unsafe.inject(Js.null);
    FakePage.with_props(
      FakePage.document(),
      [("getElementById", Js.Unsafe.inject(Js.wrap_callback(get)))],
      () =>
      run(handle, () => Js.to_string(Js.Unsafe.get(style, "width")))
    );
  });

let pointer = (handle, ~id=7, phase, x) => {
  open Js_of_ocaml;
  let js = Js.Unsafe.inject;
  FakePage.dispatch(
    handle,
    "pointer" ++ phase,
    [
      ("pointerId", js(id)),
      ("button", js(0)),
      ("buttons", js(1)),
      ("clientX", js(x)),
      ("clientY", js(10)),
    ],
  );
};

/* Cancel restores the saved width. Release saves the final position
   once, measured from the width on screen at pointer down. */
let resize_drag = (side, sign, ()) => {
  let saved = ref([]);
  let save = w => Ui_effect.of_thunk(() => saved := [w, ...saved^]);
  with_handle(
    side,
    save,
    (handle, width) => {
      let send = pointer(handle);
      send("down", 700);
      send("move", 700 + sign * 45);
      check(string, "live width", "425px", width());
      send(~id=8, "up", 700);
      check(list(int), "no save during drag", [], saved^);
      send("cancel", 700 + sign * 45);
      check(string, "restored width", "400px", width());
      send("up", 700);
      check(list(int), "cancel releases without saving", [], saved^);
      send("down", 700);
      send("move", 700 - sign * 30);
      send("up", 700 + sign * 66);
      send("move", 700);
      check(string, "final width", "446px", width());
      check(list(int), "only release saves", [446], List.rev(saved^));
    },
  );
};

/* Persistence */

let settings_key = Store.key_to_string(Store.Settings);

/* Every mode set to something other than its default */
let customized =
  {
    ...Settings.Model.init,
    outline_visible: Some(false),
    outline_width: 357,
    sidebar_width: 482,
  }
  |> with_state(Tutorial, state(Settings, true))
  |> with_state(Scratch, state(Probes, true))
  |> with_state(Documentation, state(LogControl, false))
  |> with_state(Exercises, state(Problems, true))
  |> with_state(Config, state(HelpfulAssistant, true));

let store_round_trip = () => {
  HazelDB.kv_clear();
  Exn.protect(
    ~f=
      () => {
        check_all_modes(
          "empty store loads per-mode defaults",
          default_for,
          Settings.Store.load(),
        );
        Settings.Store.save(customized);
        let restored = Settings.Store.load();
        check(
          option(bool),
          "hidden outline",
          Some(false),
          restored.outline_visible,
        );
        check(int, "outline width", 357, restored.outline_width);
        check(int, "sidebar width", 482, restored.sidebar_width);
        check_all_modes(
          "saved per-mode sidebars round-trip",
          mode => state_in(mode, customized),
          Settings.Store.load(),
        );
        /* Corrupt data falls back to the defaults rather than throwing */
        HazelDB.kv_save(settings_key, "((not valid sexp");
        check_all_modes(
          "unparseable sexp loads defaults",
          default_for,
          Settings.Store.load(),
        );
      },
    ~finally=() => HazelDB.kv_clear(),
  );
};

/* The persisted SETTINGS sexp, with its sidebar's fields rewritten by `f` */
let with_sidebar_fields =
    (f: list(Sexplib.Sexp.t) => list(Sexplib.Sexp.t), settings) => {
  open Sexplib.Sexp;
  let rewrite = (field: t) =>
    switch (field) {
    | List([Atom("sidebar"), List(fields)]) =>
      List([Atom("sidebar"), List(f(fields))])
    | Atom(_)
    | List(_) => field
    };
  switch (Settings.Store.sexp_of_t(settings)) {
  | List(fields) => List(List.map(fields, ~f=rewrite)) |> to_string
  | Atom(_) => fail("settings should serialize to a record")
  };
};

let is_by_mode_field = (field: Sexplib.Sexp.t) =>
  switch (field) {
  | List([Atom("by_mode"), _]) => true
  | Atom(_)
  | List(_) => false
  };

let legacy_settings_load = () => {
  HazelDB.kv_clear();
  Exn.protect(
    ~f=
      () => {
        /* A blob from before per-mode sidebars: one global `show`/`panel`,
           no `by_mode`. It still loads, keeping its other settings, with
           every mode at its default sidebar. */
        let other = {
          ...Settings.Model.init,
          captions: false,
        };
        HazelDB.kv_save(
          settings_key,
          other
          |> with_sidebar_fields(fields =>
               Sexplib.Sexp.[
                 List([Atom("show"), Atom("true")]),
                 List([Atom("panel"), Atom("Probes")]),
                 ...List.filter(fields, ~f=f => !is_by_mode_field(f)),
               ]
             ),
        );
        let loaded = Settings.Store.load();
        check(
          bool,
          "legacy blob keeps other settings",
          false,
          loaded.captions,
        );
        check_all_modes(
          "legacy blob loads per-mode defaults",
          default_for,
          loaded,
        );

        /* A blob whose by_mode lacks some modes defaults just those */
        HazelDB.kv_save(
          settings_key,
          customized
          |> with_sidebar_fields(
               List.map(~f=(field: Sexplib.Sexp.t) =>
                 is_by_mode_field(field)
                   ? Sexplib.Sexp.(
                       List([
                         Atom("by_mode"),
                         List([
                           List([
                             Atom("scratch"),
                             SidebarModel.Settings.sexp_of_panel_state(
                               state(Probes, true),
                             ),
                           ]),
                         ]),
                       ])
                     )
                   : field
               ),
             ),
        );
        check_all_modes(
          "partial by_mode defaults missing modes",
          m =>
            EditorMode.equal(m, Scratch)
              ? state(Probes, true) : default_for(m),
          Settings.Store.load(),
        );
      },
    ~finally=() => HazelDB.kv_clear(),
  );
};

let leaked_task_reference_normalized_on_load = () =>
  with_clean_tutorial_state(() => {
    /* TaskReference persisted outside Tutorial (hand-edited, or written by
       an older build) loads as a closed LanguageDocumentation */
    let leaked = {
      ...customized,
      sidebar: {
        ...customized.sidebar,
        by_mode: {
          tutorial: task_reference_open,
          scratch: task_reference_open,
          documentation: state(TaskReference, false),
          exercises: task_reference_open,
          config: task_reference_open,
        },
      },
    };
    Settings.Store.save(leaked);
    check_all_modes(
      "leaked TaskReference is normalized on load",
      default_for,
      Settings.Store.load(),
    );
    Editors.StoreMode.save(Scratch);
    let scratch = Page.Store.load();
    check_page(
      "Page.Store.load in Scratch",
      ~mode=Scratch,
      ~expected=closed,
      scratch,
    );
    check_page(
      "ToggleShow then opens LanguageDocumentation",
      ~mode=Scratch,
      ~expected=state(LanguageDocumentation, true),
      scratch |> sidebar(ToggleShow),
    );
  });

/* Unavailable panels */

let with_settings =
    (f: Settings.Model.t => Settings.Model.t, page: Page.Model.t)
    : Page.Model.t => {
  ...page,
  globals: {
    ...page.globals,
    settings: f(page.globals.settings),
  },
};

let disabled_panel_stays_hidden_across_modes = () =>
  List.iter(
    [
      (
        SidebarModel.Settings.DebugInfo,
        (enabled, s: Settings.Model.t) => {
          ...s,
          show_debug_panel: enabled,
        },
      ),
      (
        LogControl,
        (enabled, s: Settings.Model.t) => {
          ...s,
          show_log_panel: enabled,
        },
      ),
    ],
    ~f=((panel, set_enabled)) =>
    with_clean_tutorial_state(() => {
      let name = SidebarModel.Settings.show_panel(panel);
      let check_active = (msg, expected, page) =>
        check(
          option(panel_testable),
          name ++ ": " ++ msg,
          expected,
          active_panel_of(page),
        );
      let opened =
        OneLessonPage.first()
        |> with_settings(set_enabled(true))
        |> switch_mode(Scratch)
        |> sidebar(SwitchPanel(panel));
      check_active("open in Scratch", Some(panel), opened);
      let back =
        opened
        |> switch_mode(Documentation)
        |> with_settings(set_enabled(false))
        |> switch_mode(Scratch);
      check_active("disabled, so not rendered back in Scratch", None, back);
      let toggled = back |> sidebar(ToggleShow);
      check_active(
        "ToggleShow opens an available panel",
        Some(LanguageDocumentation),
        toggled,
      );
      check_page(
        name ++ ": SwitchPanel to the disabled selected panel closes it",
        ~mode=Scratch,
        ~expected=state(panel, false),
        back |> sidebar(SwitchPanel(panel)),
      );
      check_page(
        name ++ ": SwitchPanel to a disabled panel does not select it",
        ~mode=Scratch,
        ~expected=state(LanguageDocumentation, true),
        toggled |> sidebar(SwitchPanel(panel)),
      );
      check_active(
        "re-enabling restores the selected panel",
        Some(panel),
        back |> with_settings(set_enabled(true)),
      );
    })
  );

/* Log import */

/* Import a log while `source` is the current mode, with Tutorial's saved
   sidebar set to `tutorial_saved`. Import resets to Tutorial, and keeps what
   only the open page knows (see Test_LivePage). */
let import_log_from =
    (
      ~source: EditorMode.t,
      ~tutorial_saved: SidebarModel.Settings.panel_state,
      ~source_sidebar: Page.Model.t => Page.Model.t,
    )
    : Page.Model.t => {
  let live: Globals.Live.t = {
    font_metrics: {
      row_height: 24.5,
      col_width: 9.6,
    },
    meta_down: true,
    visible_rows:
      Some({
        first: 10,
        last: 50,
      }),
    settings_filter: "probe",
  };
  let page =
    OneLessonPage.first()
    |> with_settings(s =>
         {
           ...s,
           show_log_panel: true,
         }
       )
    |> with_settings(with_state(Tutorial, tutorial_saved))
    |> switch_mode(source)
    |> source_sidebar
    |> Page.Model.with_live(live);
  let data =
    Export.yojson_of_all({
      settings: "",
      explainThisModel: "",
      scratch: "",
      tutorial: "",
      exercise: "",
      documentation: "",
      configuration: "",
      log: "()",
    })
    |> Yojson.Safe.to_string;
  let imported =
    Logged.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action=_ => (),
      Globals(Log(FinishImport(Some(data)))),
      {
        current: {
          current: page,
          undo_stack: [],
          redo_stack: [],
        },
        future_log: [],
        past_log: [],
        replay_messages: [],
        replay_toggle: false,
      },
    ).
      model.
      current.
      current;
  check(
    mode_testable,
    "import resets to Tutorial",
    Tutorial,
    mode_of(imported),
  );
  /* The rows were those of another editor. */
  check(
    testable(Globals.Live.pp, Globals.Live.equal),
    "import keeps the live page's state",
    {
      ...live,
      visible_rows: None,
    },
    imported.globals.live,
  );
  imported;
};

let log_import_keeps_log_control_open = () =>
  with_clean_tutorial_state(() => {
    let imported =
      import_log_from(
        ~source=Scratch,
        ~tutorial_saved=task_reference_open,
        ~source_sidebar=sidebar(SwitchPanel(LogControl)),
      );
    check(
      option(panel_testable),
      "Log Control stays open after import",
      Some(LogControl),
      active_panel_of(imported),
    );
  });

/* Importing from Exercises with Log Control open carries it to Tutorial;
   with another panel open or Log Control closed, Tutorial keeps its own
   saved sidebar. */
let log_import_from_exercises = () =>
  with_clean_tutorial_state(() => {
    let tutorial_saved = state(Problems, true);
    let log_control =
      import_log_from(
        ~source=Exercises,
        ~tutorial_saved,
        ~source_sidebar=sidebar(SwitchPanel(LogControl)),
      );
    check(
      state_testable,
      "Exercises: open Log Control moves to Tutorial",
      state(LogControl, true),
      current_state(log_control),
    );
    let other_panel =
      import_log_from(
        ~source=Exercises,
        ~tutorial_saved,
        ~source_sidebar=sidebar(SwitchPanel(Probes)),
      );
    check(
      state_testable,
      "Exercises: another open panel leaves Tutorial's saved sidebar",
      tutorial_saved,
      current_state(other_panel),
    );
    let closed_log_control =
      import_log_from(~source=Exercises, ~tutorial_saved, ~source_sidebar=page =>
        page
        |> sidebar(SwitchPanel(LogControl))
        |> sidebar(SwitchPanel(LogControl))
      );
    check(
      state_testable,
      "Exercises: closed Log Control leaves Tutorial's saved sidebar",
      tutorial_saved,
      current_state(closed_log_control),
    );
  });

/* Highlighting */

/* Recompute the color highlights the way a frame does. */
let calculate = (page: Page.Model.t): Page.Model.t =>
  Page.Update.calculate(
    ~schedule_action=_ => (),
    ~is_edited=false,
    ~dynamics=false,
    page,
  );

let highlighted = (page: Page.Model.t) =>
  Option.is_some(calculate(page).globals.color_highlights);

/* Add a derivation slide to the current Scratch or Documentation mode and
   focus the conclusion of its tree. */
let focus_derivation = (page: Page.Model.t): Page.Model.t => {
  let add = m =>
    ScratchMode.Update.add_new_slide(
      ~kind=NewDrv,
      ~settings=page.globals.settings.core,
      m,
      false,
    );
  let editors: Editors.Model.t =
    switch (page.editors) {
    | Scratch(m) => Scratch(add(m))
    | Documentation(m) => Documentation(add(m))
    | Tutorial(_)
    | Exercises(_)
    | Config(_) => fail("derivation slides live in Scratch and Documentation")
    };
  let selection: Editors.Selection.t =
    Scratch(Drv(InCell(Trees(0, Value), MainEditor)));
  check(
    bool,
    "a derivation cell is focused",
    true,
    Option.is_some(
      Editors.Selection.get_derivation_info(~selection, editors),
    ),
  );
  {
    ...page,
    editors,
    selection,
  };
};

let highlighting_follows_each_modes_sidebar = () =>
  List.iter(
    [("ordinary", Fun.id), ("derivation", focus_derivation)],
    ~f=((kind, focus)) =>
    with_clean_tutorial_state(() => {
      let check_highlighted = (msg, expected, page) =>
        check(
          bool,
          kind ++ " selection: " ++ msg,
          expected,
          highlighted(page),
        );
      let scratch =
        OneLessonPage.first()
        |> with_settings(s =>
             {
               ...s,
               explainThis: {
                 ...s.explainThis,
                 highlight: All,
               },
             }
           )
        |> switch_mode(Scratch)
        |> sidebar(ToggleShow);
      check_highlighted("Scratch sidebar open", true, focus(scratch));
      let documentation = scratch |> switch_mode(Documentation);
      check_highlighted(
        "suppressed in Documentation (closed)",
        false,
        focus(documentation),
      );
      check_highlighted(
        "restored back in Scratch",
        true,
        focus(documentation |> switch_mode(Scratch)),
      );
    })
  );

let unavailable_panel_suppresses_highlighting = () =>
  List.iter(
    [
      (
        SidebarModel.Settings.DebugInfo,
        (enabled, s: Settings.Model.t) => {
          ...s,
          show_debug_panel: enabled,
        },
      ),
      (
        LogControl,
        (enabled, s: Settings.Model.t) => {
          ...s,
          show_log_panel: enabled,
        },
      ),
    ],
    ~f=((panel, set_enabled)) =>
    List.iter(
      [("ordinary", Fun.id), ("derivation", focus_derivation)],
      ~f=((kind, focus)) =>
      with_clean_tutorial_state(() => {
        let name =
          SidebarModel.Settings.show_panel(panel) ++ ", " ++ kind ++ ": ";
        let check_highlighted = (msg, expected, page) =>
          check(bool, name ++ msg, expected, highlighted(focus(page)));
        let opened =
          OneLessonPage.first()
          |> with_settings(s =>
               set_enabled(
                 true,
                 {
                   ...s,
                   explainThis: {
                     ...s.explainThis,
                     highlight: All,
                   },
                 },
               )
             )
          |> switch_mode(Scratch)
          |> sidebar(SwitchPanel(panel));
        check_highlighted("enabled panel open", true, opened);

        let disabled = opened |> with_settings(set_enabled(false));
        check_highlighted("disabled panel", false, disabled);
        check_page(
          name ++ "disabling keeps the remembered state",
          ~mode=Scratch,
          ~expected=state(panel, true),
          disabled,
        );

        let enabled = disabled |> with_settings(set_enabled(true));
        check_highlighted("re-enabled panel", true, enabled);
        check(
          option(panel_testable),
          name ++ "re-enabling shows the remembered panel",
          Some(panel),
          active_panel_of(enabled),
        );
      })
    )
  );

let tutorial_highlighting_follows_the_lessons_reference = () =>
  List.iter(
    [
      ("Probes / Tasks Ahead", false),
      ("Probes / Arithmetic and Holes", true),
    ],
    ~f=((title, has_reference)) =>
    with_clean_tutorial_state(() => {
      let page =
        make_tutorial_page(find_lesson(title), ~show=true)
        |> with_settings(s =>
             {
               ...s,
               explainThis: {
                 ...s.explainThis,
                 highlight: All,
               },
             }
           );
      check(
        bool,
        title ++ ": has a task reference",
        has_reference,
        Option.is_some(Page.Model.tutorial_reference_of(page.editors)),
      );
      check(
        bool,
        title ++ ": TaskReference selected",
        has_reference,
        highlighted(page),
      );
      /* A panel every lesson has highlights on both. */
      check(
        bool,
        title ++ ": LanguageDocumentation selected",
        true,
        highlighted(page |> sidebar(SwitchPanel(LanguageDocumentation))),
      );
    })
  );

/* Only a caret in an editor can be on whitespace, in both views. */
let whitespace_at_caret = () => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let cell =
    CellEditor.Model.from_persistent_zipper(
      ~root=Exp,
      Haz3lcore.PersistentZipper.of_slide_text("# comment #"),
    )
    |> CellEditor.Model.unpersist;
  let settings =
    with_state(
      Config,
      state(LanguageDocumentation, true),
      Settings.Model.init,
    );
  let page: Page.Model.t = {
    globals: Globals.Model.init(~settings, ()),
    editors:
      Config({
        current: 0,
        configs: [(ColorScheme, cell)],
      }),
    explain_this: ExplainThisModel.init,
    selection: Configuration(TextBox),
  };
  /* Exercise the no-info fallback before the first calculation. Calculating
     now supplies an expression hole even for an unedited, comment-only cell. */
  let inject = _ => Ui_effect.Ignore;
  let labels = (~read_only=false, ~statics=true, selection) => {
    let settings = {
      ...settings,
      core: {
        ...settings.core,
        statics,
      },
    };
    let page = {
      ...page,
      globals: {
        ...page.globals,
        settings,
      },
      selection,
    };
    let cursor = Page.Selection.get_cursor_info(~inject, ~selection, page);
    let cursor =
      read_only
        ? {
          ...cursor,
          editor_read_only: true,
        }
        : cursor;
    let texts =
      Page.View.main_view(
        ~log_model=Test_EditSequence.empty_log_model,
        ~get_log_and=_ => (),
        ~inject,
        ~cursor,
        /* The result view still needs a calculated cell. */
        calculate(page),
      )
      /* Count the two panels independently inside the fixed layout. */
      |> List.concat_map(~f=node =>
           H.select(H.unsafe_convert_exn(node), ~selector="#page-layout > *")
         )
      |> List.map(~f=H.inner_text);
    let count = substring =>
      List.count(texts, ~f=String.is_substring(~substring));
    check(int, "highlighting control", 1, count("🔆"));
    count("Whitespace or Comment");
  };
  let comment = Editors.Selection.Configuration(Cell(MainEditor));
  check(int, "Configuration prompt", 0, labels(page.selection));
  check(int, "caret at a comment", 2, labels(comment));
  check(int, "read-only caret", 2, labels(~read_only=true, comment));
  check(int, "statics off", 1, labels(~statics=false, comment));
  check(int, "back to the prompt", 0, labels(page.selection));
};

let tests = (
  "SidebarDefaults",
  [
    test_case("Whitespace at the caret", `Quick, whitespace_at_caret),
    test_case(
      "panel edges mirror one another and respect both limits",
      `Quick,
      resize_keys,
    ),
    test_case(
      "cancel or release the outline edge",
      `Quick,
      resize_drag(Left, 1),
    ),
    test_case(
      "cancel or release the sidebar edge",
      `Quick,
      resize_drag(Right, -1),
    ),
    test_case(
      "Settings.Model.init has per-mode defaults",
      `Quick,
      init_per_mode_defaults,
    ),
    test_case(
      "a fresh visit shows each mode's default",
      `Slow,
      fresh_visit_by_mode,
    ),
    test_case("a reset leaves each mode's default", `Slow, reset_by_mode),
    test_case(
      "Scratch's panel survives a trip to Tutorial",
      `Quick,
      scratch_panel_survives_tutorial,
    ),
    test_case(
      "Tutorial's closed sidebar survives a trip to Scratch",
      `Quick,
      tutorial_closed_survives_scratch,
    ),
    test_case(
      "Tutorial -> Edit Shortcuts -> Tutorial keeps both sidebars",
      `Quick,
      config_round_trip_keeps_both_sidebars,
    ),
    test_case(
      "Scratch -> Documentation -> Scratch keeps both sidebars",
      `Quick,
      scratch_documentation_round_trip,
    ),
    test_case(
      "sidebar actions update only the current mode",
      `Quick,
      actions_update_only_current_mode,
    ),
    test_case(
      "Sidebar.active_panel does not fall back to ExplainThis",
      `Quick,
      active_panel_no_fallback,
    ),
    test_case(
      "ToggleShow on referenceless Tutorial slide opens LanguageDocumentation",
      `Quick,
      toggle_show_on_referenceless_tutorial_slide,
    ),
    test_case(
      "Settings.Store round-trips per-mode sidebars",
      `Quick,
      store_round_trip,
    ),
    test_case(
      "legacy and partial settings blobs load",
      `Quick,
      legacy_settings_load,
    ),
    test_case(
      "TaskReference outside Tutorial is normalized on load",
      `Quick,
      leaked_task_reference_normalized_on_load,
    ),
    test_case(
      "a disabled panel stays hidden across mode switches",
      `Quick,
      disabled_panel_stays_hidden_across_modes,
    ),
    /* Slow: each import resets the page, which builds every lesson twice. So no
       quick test imports a log. These two are the only check that it resets to
       Tutorial with the right sidebar, and the only examples of what it keeps
       of the open page (its live state: #3400, whose law in Test_LivePage
       draws log imports in the full run alone). */
    test_case(
      "importing a log keeps Log Control open",
      `Slow,
      log_import_keeps_log_control_open,
    ),
    test_case(
      "importing a log from Exercises keeps the destination sidebar",
      `Slow,
      log_import_from_exercises,
    ),
    test_case(
      "highlighting follows each mode's sidebar",
      `Quick,
      highlighting_follows_each_modes_sidebar,
    ),
    test_case(
      "an unavailable panel suppresses highlighting",
      `Quick,
      unavailable_panel_suppresses_highlighting,
    ),
    test_case(
      "Tutorial highlighting follows the lesson's task reference",
      `Quick,
      tutorial_highlighting_follows_the_lessons_reference,
    ),
  ],
);
