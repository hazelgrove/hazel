open Alcotest;
open Web;

let panel_testable =
  testable(
    Fmt.of_to_string(SidebarModel.Settings.show_panel),
    SidebarModel.Settings.equal_panel,
  );

let default_settings_closed = () => {
  check(
    bool,
    "Settings.Model.init starts with sidebar closed",
    false,
    Settings.Model.init.sidebar.show,
  );
  check(
    panel_testable,
    "Settings.Model.init defaults panel to LanguageDocumentation",
    LanguageDocumentation,
    Settings.Model.init.sidebar.panel,
  );
};

let first_visit_by_mode = () => {
  let tutorial = Page.Model.default_settings_for_mode(Tutorial);
  check(bool, "Tutorial opens sidebar", true, tutorial.sidebar.show);
  check(
    panel_testable,
    "Tutorial opens TaskReference",
    TaskReference,
    tutorial.sidebar.panel,
  );
  let non_tutorial_modes: list((string, Editors.Model.mode)) = [
    ("Scratch", Scratch),
    ("Documentation", Documentation),
    ("Exercises", Exercises),
    ("Config", Config),
  ];
  List.iter(
    non_tutorial_modes,
    ~f=((name, mode)) => {
      let settings = Page.Model.default_settings_for_mode(mode);
      check(
        bool,
        name ++ " starts with no sidebar open",
        false,
        settings.sidebar.show,
      );
    },
  );
};

let saved_settings_respected = () => {
  let tutorial_closed = {
    ...Settings.Model.init,
    sidebar: {
      ...Settings.Model.init.sidebar,
      panel: TaskReference,
      show: false,
    },
  };
  let resolved_tutorial =
    Page.Model.resolve_initial_settings(
      ~saved=Some(tutorial_closed),
      ~mode=Tutorial,
    );
  check(
    bool,
    "saved closed sidebar stays closed in Tutorial",
    false,
    resolved_tutorial.sidebar.show,
  );

  let scratch_probes = {
    ...Settings.Model.init,
    sidebar: {
      ...Settings.Model.init.sidebar,
      panel: Probes,
      show: true,
    },
  };
  let resolved_scratch =
    Page.Model.resolve_initial_settings(
      ~saved=Some(scratch_probes),
      ~mode=Scratch,
    );
  check(
    bool,
    "saved open sidebar stays open in Scratch",
    true,
    resolved_scratch.sidebar.show,
  );
  check(
    panel_testable,
    "saved panel stays Probes in Scratch",
    Probes,
    resolved_scratch.sidebar.panel,
  );

  let fresh_tutorial =
    Page.Model.resolve_initial_settings(~saved=None, ~mode=Tutorial);
  check(
    bool,
    "fresh visit to Tutorial opens sidebar",
    true,
    fresh_tutorial.sidebar.show,
  );
  check(
    panel_testable,
    "fresh visit to Tutorial opens TaskReference",
    TaskReference,
    fresh_tutorial.sidebar.panel,
  );

  let fresh_scratch =
    Page.Model.resolve_initial_settings(~saved=None, ~mode=Scratch);
  check(
    bool,
    "fresh visit to Scratch starts with no sidebar",
    false,
    fresh_scratch.sidebar.show,
  );

  /* Saved TaskReference from Tutorial must be normalized outside Tutorial
     (e.g. share links forcing Scratch, or importing a Tutorial export). */
  let tutorial_open = {
    ...Settings.Model.init,
    sidebar: {
      ...Settings.Model.init.sidebar,
      panel: TaskReference,
      show: true,
    },
  };
  let non_tutorial_modes: list((string, Editors.Model.mode)) = [
    ("Scratch", Scratch),
    ("Documentation", Documentation),
    ("Exercises", Exercises),
    ("Config", Config),
  ];
  List.iter(
    non_tutorial_modes,
    ~f=((name, mode)) => {
      let resolved_open =
        Page.Model.resolve_initial_settings(
          ~saved=Some(tutorial_open),
          ~mode,
        );
      check(
        bool,
        "saved open TaskReference closes in " ++ name,
        false,
        resolved_open.sidebar.show,
      );
      check(
        panel_testable,
        "saved open TaskReference resets panel in " ++ name,
        LanguageDocumentation,
        resolved_open.sidebar.panel,
      );
      let resolved_closed =
        Page.Model.resolve_initial_settings(
          ~saved=Some(tutorial_closed),
          ~mode,
        );
      check(
        bool,
        "saved closed TaskReference stays closed in " ++ name,
        false,
        resolved_closed.sidebar.show,
      );
      check(
        panel_testable,
        "saved closed TaskReference resets panel in " ++ name,
        LanguageDocumentation,
        resolved_closed.sidebar.panel,
      );
    },
  );
};

let store_load_opt_roundtrip = () => {
  HazelDB.kv_clear();
  Exn.protect(
    ~f=
      () => {
        check(
          bool,
          "empty store has no saved settings",
          true,
          Option.is_none(Settings.Store.load_opt()),
        );
        let custom = {
          ...Settings.Model.init,
          sidebar: {
            ...Settings.Model.init.sidebar,
            panel: Problems,
            show: true,
          },
        };
        Settings.Store.save(custom);
        switch (Settings.Store.load_opt()) {
        | None => fail("expected saved settings to load")
        | Some(loaded) =>
          check(bool, "loaded show", true, loaded.sidebar.show);
          check(
            panel_testable,
            "loaded panel",
            Problems,
            loaded.sidebar.panel,
          );
        };
        /* Corrupt or unparseable sexp data returns None rather than throwing */
        HazelDB.kv_save(
          Store.key_to_string(Store.Settings),
          "((not valid sexp",
        );
        check(
          bool,
          "unparseable sexp returns None",
          true,
          Option.is_none(Settings.Store.load_opt()),
        );
        HazelDB.kv_save(
          Store.key_to_string(Store.Settings),
          "(unknown_field 123)",
        );
        check(
          bool,
          "invalid settings sexp returns None",
          true,
          Option.is_none(Settings.Store.load_opt()),
        );
      },
    ~finally=() => HazelDB.kv_clear(),
  );
};

let mode_transitions = () => {
  let task_ref_open = {
    ...Settings.Model.init.sidebar,
    panel: TaskReference,
    show: true,
  };
  let non_tutorial_modes: list((string, Editors.Model.mode)) = [
    ("Scratch", Scratch),
    ("Documentation", Documentation),
    ("Exercises", Exercises),
    ("Config", Config),
  ];
  List.iter(
    non_tutorial_modes,
    ~f=((name, to_mode)) => {
      let after =
        Page.Update.sidebar_on_mode_change(
          ~from_mode=Tutorial,
          ~to_mode,
          task_ref_open,
        );
      check(
        bool,
        "leaving Tutorial to " ++ name ++ " closes TaskReference",
        false,
        after.show,
      );
      check(
        panel_testable,
        "leaving Tutorial to " ++ name ++ " resets panel off TaskReference",
        LanguageDocumentation,
        after.panel,
      );
      let task_ref_closed = {
        ...task_ref_open,
        show: false,
      };
      let after_closed =
        Page.Update.sidebar_on_mode_change(
          ~from_mode=Tutorial,
          ~to_mode,
          task_ref_closed,
        );
      check(
        bool,
        "leaving Tutorial to "
        ++ name
        ++ " with closed TaskReference stays closed",
        false,
        after_closed.show,
      );
      check(
        panel_testable,
        "leaving Tutorial to "
        ++ name
        ++ " with closed TaskReference still resets panel",
        LanguageDocumentation,
        after_closed.panel,
      );
    },
  );

  let probes_open = {
    ...Settings.Model.init.sidebar,
    panel: Probes,
    show: true,
  };
  let after_probes =
    Page.Update.sidebar_on_mode_change(
      ~from_mode=Tutorial,
      ~to_mode=Scratch,
      probes_open,
    );
  check(
    bool,
    "leaving Tutorial with Probes open keeps sidebar open",
    true,
    after_probes.show,
  );
  check(
    panel_testable,
    "leaving Tutorial with Probes open keeps Probes",
    Probes,
    after_probes.panel,
  );

  /* Entering Tutorial opens TaskReference only when no panel is showing */
  let probes_closed = {
    ...probes_open,
    show: false,
  };
  List.iter(
    [Settings.Model.init.sidebar, probes_closed, task_ref_open],
    ~f=before => {
      let after =
        Page.Update.sidebar_on_mode_change(
          ~from_mode=Scratch,
          ~to_mode=Tutorial,
          before,
        );
      check(bool, "entering Tutorial opens sidebar", true, after.show);
      check(
        panel_testable,
        "entering Tutorial selects TaskReference",
        TaskReference,
        after.panel,
      );
    },
  );

  /* Entering Tutorial never replaces a panel the user has open */
  let settings_open = {
    ...Settings.Model.init.sidebar,
    panel: Settings,
    show: true,
  };
  List.iter(
    [probes_open, settings_open],
    ~f=before => {
      let after =
        Page.Update.sidebar_on_mode_change(
          ~from_mode=Scratch,
          ~to_mode=Tutorial,
          before,
        );
      check(
        bool,
        "entering Tutorial keeps open sidebar open",
        true,
        after.show,
      );
      check(
        panel_testable,
        "entering Tutorial keeps the open panel",
        before.panel,
        after.panel,
      );
    },
  );

  /* Staying in Tutorial preserves user's closed state */
  let task_ref_closed = {
    ...task_ref_open,
    show: false,
  };
  let stayed =
    Page.Update.sidebar_on_mode_change(
      ~from_mode=Tutorial,
      ~to_mode=Tutorial,
      task_ref_closed,
    );
  check(bool, "same-mode Tutorial update keeps closed", false, stayed.show);

  /* Switching between non-Tutorial modes keeps sidebar state */
  let switched_closed =
    Page.Update.sidebar_on_mode_change(
      ~from_mode=Scratch,
      ~to_mode=Documentation,
      Settings.Model.init.sidebar,
    );
  check(
    bool,
    "Scratch -> Documentation keeps closed",
    false,
    switched_closed.show,
  );
  let switched_open =
    Page.Update.sidebar_on_mode_change(
      ~from_mode=Scratch,
      ~to_mode=Exercises,
      probes_open,
    );
  check(
    bool,
    "Scratch -> Exercises keeps Probes open",
    true,
    switched_open.show,
  );
  check(
    panel_testable,
    "Scratch -> Exercises keeps Probes panel",
    Probes,
    switched_open.panel,
  );
};

let active_panel_no_fallback = () => {
  let sample_ctx =
    Some(
      TutorialReferencePanel.{
        reference: Some("ref"),
        probe_config: None,
      },
    );
  let task_ref_open = {
    ...Settings.Model.init.sidebar,
    panel: TaskReference,
    show: true,
  };
  check(
    option(panel_testable),
    "TaskReference with no tutorial reference renders closed (no ExplainThis fallback)",
    None,
    Sidebar.active_panel(~sidebar=task_ref_open, ~tutorial_reference=None),
  );
  check(
    option(panel_testable),
    "TaskReference with tutorial reference renders TaskReference",
    Some(TaskReference),
    Sidebar.active_panel(
      ~sidebar=task_ref_open,
      ~tutorial_reference=sample_ctx,
    ),
  );
  check(
    option(panel_testable),
    "closed sidebar renders None",
    None,
    Sidebar.active_panel(
      ~sidebar=Settings.Model.init.sidebar,
      ~tutorial_reference=sample_ctx,
    ),
  );
  let explain_open = {
    ...Settings.Model.init.sidebar,
    panel: LanguageDocumentation,
    show: true,
  };
  check(
    option(panel_testable),
    "explicit LanguageDocumentation renders outside Tutorial",
    Some(LanguageDocumentation),
    Sidebar.active_panel(~sidebar=explain_open, ~tutorial_reference=None),
  );
};

let toggling_works = () => {
  let step = (~tutorial_reference_available=false, settings, action) =>
    Settings.Update.update(~tutorial_reference_available, ~action, ~settings).
      model;
  let s0 = Settings.Model.init;
  let s1 = step(s0, Sidebar(ToggleShow));
  check(bool, "ToggleShow opens default sidebar", true, s1.sidebar.show);
  let s2 = step(s1, Sidebar(ToggleShow));
  check(bool, "ToggleShow closes sidebar again", false, s2.sidebar.show);

  let task_ref_open = {
    ...s0,
    sidebar: {
      ...s0.sidebar,
      panel: TaskReference,
      show: true,
    },
  };
  let fallback =
    step(
      ~tutorial_reference_available=false,
      task_ref_open,
      Sidebar(ToggleShow),
    );
  check(
    bool,
    "ToggleShow on unavailable TaskReference opens sidebar",
    true,
    fallback.sidebar.show,
  );
  check(
    panel_testable,
    "ToggleShow on unavailable TaskReference switches to LanguageDocumentation",
    LanguageDocumentation,
    fallback.sidebar.panel,
  );
  let closed_ref =
    step(
      ~tutorial_reference_available=true,
      task_ref_open,
      Sidebar(ToggleShow),
    );
  check(
    bool,
    "ToggleShow on available TaskReference closes sidebar",
    false,
    closed_ref.sidebar.show,
  );
  check(
    panel_testable,
    "ToggleShow on available TaskReference keeps TaskReference",
    TaskReference,
    closed_ref.sidebar.panel,
  );

  let s3 = step(s0, Sidebar(SwitchPanel(Probes)));
  check(bool, "SwitchPanel opens from closed", true, s3.sidebar.show);
  check(
    panel_testable,
    "SwitchPanel selects Probes",
    Probes,
    s3.sidebar.panel,
  );
  let s4 = step(s3, Sidebar(SwitchPanel(Problems)));
  check(
    bool,
    "SwitchPanel to different panel keeps open",
    true,
    s4.sidebar.show,
  );
  check(
    panel_testable,
    "SwitchPanel switches to Problems",
    Problems,
    s4.sidebar.panel,
  );
  let s5 = step(s4, Sidebar(SwitchPanel(Problems)));
  check(
    bool,
    "SwitchPanel on active panel closes sidebar",
    false,
    s5.sidebar.show,
  );
};

let page_update = (action: Page.Update.t, model: Page.Model.t): Page.Model.t =>
  Page.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action=_ => (),
    action,
    model,
  ).
    model;

let mode_testable =
  testable(
    Fmt.of_to_string(Editors.Model.show_mode),
    Editors.Model.equal_mode,
  );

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

let page_store_load_and_mode_switches = () => {
  with_clean_tutorial_state(() => {
    /* 1. Fresh store defaults to Tutorial with TaskReference open */
    let fresh_page = Page.Store.load();
    check(
      mode_testable,
      "fresh Page.Store.load starts in Tutorial",
      Tutorial,
      Editors.Model.mode_of(fresh_page.editors),
    );
    check(
      bool,
      "fresh Tutorial page opens sidebar",
      true,
      fresh_page.globals.settings.sidebar.show,
    );
    check(
      panel_testable,
      "fresh Tutorial page selects TaskReference",
      TaskReference,
      fresh_page.globals.settings.sidebar.panel,
    );

    /* 2. SwitchMode out of Tutorial closes TaskReference and resets panel */
    let scratch_page =
      page_update(Editors(SwitchMode(Scratch)), fresh_page);
    check(
      mode_testable,
      "SwitchMode(Scratch) switches editors to Scratch",
      Scratch,
      Editors.Model.mode_of(scratch_page.editors),
    );
    check(
      bool,
      "SwitchMode(Scratch) closes TaskReference sidebar",
      false,
      scratch_page.globals.settings.sidebar.show,
    );
    check(
      panel_testable,
      "SwitchMode(Scratch) resets panel to LanguageDocumentation",
      LanguageDocumentation,
      scratch_page.globals.settings.sidebar.panel,
    );

    /* 3. SwitchMode back into Tutorial opens TaskReference */
    let back_to_tutorial =
      page_update(Editors(SwitchMode(Tutorial)), scratch_page);
    check(
      mode_testable,
      "SwitchMode(Tutorial) switches editors to Tutorial",
      Tutorial,
      Editors.Model.mode_of(back_to_tutorial.editors),
    );
    check(
      bool,
      "SwitchMode(Tutorial) opens sidebar",
      true,
      back_to_tutorial.globals.settings.sidebar.show,
    );
    check(
      panel_testable,
      "SwitchMode(Tutorial) selects TaskReference",
      TaskReference,
      back_to_tutorial.globals.settings.sidebar.panel,
    );

    /* 4. ShowConfig leaving Tutorial closes TaskReference */
    let config_page =
      page_update(Editors(ShowConfig(Shortcuts)), back_to_tutorial);
    check(
      mode_testable,
      "ShowConfig switches editors to Config",
      Config,
      Editors.Model.mode_of(config_page.editors),
    );
    check(
      bool,
      "ShowConfig from Tutorial TaskReference closes sidebar",
      false,
      config_page.globals.settings.sidebar.show,
    );
    check(
      panel_testable,
      "ShowConfig from Tutorial TaskReference resets panel",
      LanguageDocumentation,
      config_page.globals.settings.sidebar.panel,
    );

    /* 5. ShowConfig preserves an explicitly chosen non-TaskReference panel */
    let tutorial_with_settings =
      page_update(
        Globals(Set(Sidebar(SwitchPanel(Settings)))),
        back_to_tutorial,
      );
    let config_with_settings =
      page_update(Editors(ShowConfig(Shortcuts)), tutorial_with_settings);
    check(
      bool,
      "ShowConfig keeps explicitly open Settings sidebar",
      true,
      config_with_settings.globals.settings.sidebar.show,
    );
    check(
      panel_testable,
      "ShowConfig keeps Settings panel",
      Settings,
      config_with_settings.globals.settings.sidebar.panel,
    );
    let tutorial_from_config =
      page_update(Editors(SwitchMode(Tutorial)), config_with_settings);
    check(
      bool,
      "Config -> Tutorial keeps explicitly open Settings sidebar",
      true,
      tutorial_from_config.globals.settings.sidebar.show,
    );
    check(
      panel_testable,
      "Config -> Tutorial keeps Settings panel",
      Settings,
      tutorial_from_config.globals.settings.sidebar.panel,
    );

    /* 6. Page.Store.load normalizes saved Tutorial TaskReference when loading Scratch */
    HazelDB.kv_clear();
    Editors.StoreMode.save(Scratch);
    Settings.Store.save({
      ...Settings.Model.init,
      sidebar: {
        ...Settings.Model.init.sidebar,
        panel: TaskReference,
        show: true,
      },
    });
    let loaded_scratch = Page.Store.load();
    check(
      mode_testable,
      "Page.Store.load loads saved Scratch mode",
      Scratch,
      Editors.Model.mode_of(loaded_scratch.editors),
    );
    check(
      bool,
      "Page.Store.load closes leaked TaskReference in Scratch",
      false,
      loaded_scratch.globals.settings.sidebar.show,
    );
    check(
      panel_testable,
      "Page.Store.load resets leaked TaskReference panel in Scratch",
      LanguageDocumentation,
      loaded_scratch.globals.settings.sidebar.panel,
    );
    let toggled_scratch =
      page_update(Globals(Set(Sidebar(ToggleShow))), loaded_scratch);
    check(
      bool,
      "ToggleShow after loading Scratch opens sidebar",
      true,
      toggled_scratch.globals.settings.sidebar.show,
    );
    check(
      option(panel_testable),
      "ToggleShow after loading Scratch renders LanguageDocumentation",
      Some(LanguageDocumentation),
      Sidebar.active_panel(
        ~sidebar=toggled_scratch.globals.settings.sidebar,
        ~tutorial_reference=None,
      ),
    );
  });
};

let toggle_show_on_referenceless_tutorial_slide = () => {
  with_clean_tutorial_state(() => {
    let find_lesson = title =>
      List.find_exn(TutorialSettings.lessons, ~f=(s: Tutorial.spec) =>
        String.equal(s.title, title)
      );
    let make_tutorial_page = (spec: Tutorial.spec, ~show: bool): Page.Model.t => {
      let settings = {
        ...Settings.Model.init,
        sidebar: {
          ...Settings.Model.init.sidebar,
          panel: TaskReference,
          show,
        },
      };
      let globals = Globals.Model.init(~settings, ());
      let editors: Editors.Model.t =
        Tutorial({
          current: 0,
          exercises: [
            TutorialMode.Model.of_spec(
              ~settings=settings.core,
              ~instructor_mode=false,
              spec,
            ),
          ],
        });
      {
        globals,
        editors,
        explain_this: ExplainThisModel.init,
        selection: Editors.Selection.default_selection(editors),
      };
    };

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
        let after_open =
          page_update(Globals(Set(Sidebar(ToggleShow))), page);
        check(
          bool,
          "ToggleShow on referenceless slide opens sidebar",
          true,
          after_open.globals.settings.sidebar.show,
        );
        check(
          panel_testable,
          "ToggleShow on referenceless slide switches to LanguageDocumentation",
          LanguageDocumentation,
          after_open.globals.settings.sidebar.panel,
        );
        check(
          option(panel_testable),
          "ToggleShow on referenceless slide yields visible active_panel",
          Some(LanguageDocumentation),
          Sidebar.active_panel(
            ~sidebar=after_open.globals.settings.sidebar,
            ~tutorial_reference=None,
          ),
        );
        let after_close =
          page_update(Globals(Set(Sidebar(ToggleShow))), after_open);
        check(
          bool,
          "second ToggleShow closes sidebar again",
          false,
          after_close.globals.settings.sidebar.show,
        );
      },
    );

    /* Slide with a reference panel: ToggleShow toggles TaskReference normally. */
    let with_ref_spec = find_lesson("Probes / Arithmetic and Holes");
    let with_ref_ctx = TutorialReferencePanel.of_lesson(with_ref_spec);
    check(
      bool,
      "Probes / Arithmetic and Holes has a tutorial reference panel",
      true,
      Option.is_some(with_ref_ctx),
    );
    let ref_page = make_tutorial_page(with_ref_spec, ~show=true);
    let closed = page_update(Globals(Set(Sidebar(ToggleShow))), ref_page);
    check(
      bool,
      "ToggleShow on reference slide closes TaskReference",
      false,
      closed.globals.settings.sidebar.show,
    );
    check(
      panel_testable,
      "ToggleShow on reference slide keeps panel as TaskReference",
      TaskReference,
      closed.globals.settings.sidebar.panel,
    );
    let reopened = page_update(Globals(Set(Sidebar(ToggleShow))), closed);
    check(
      bool,
      "second ToggleShow on reference slide reopens TaskReference",
      true,
      reopened.globals.settings.sidebar.show,
    );
    check(
      panel_testable,
      "second ToggleShow keeps TaskReference",
      TaskReference,
      reopened.globals.settings.sidebar.panel,
    );
  });
};

let tests = (
  "SidebarDefaults",
  [
    test_case(
      "Settings.Model.init sidebar is closed",
      `Quick,
      default_settings_closed,
    ),
    test_case(
      "only Tutorial opens a sidebar on first visit",
      `Quick,
      first_visit_by_mode,
    ),
    test_case(
      "saved settings are respected",
      `Quick,
      saved_settings_respected,
    ),
    test_case(
      "Settings.Store.load_opt distinguishes empty vs saved",
      `Quick,
      store_load_opt_roundtrip,
    ),
    test_case(
      "mode transitions open/close TaskReference appropriately",
      `Quick,
      mode_transitions,
    ),
    test_case(
      "Sidebar.active_panel does not fall back to ExplainThis",
      `Quick,
      active_panel_no_fallback,
    ),
    test_case(
      "sidebar toggling works from default closed state",
      `Quick,
      toggling_works,
    ),
    test_case(
      "Page.Store.load and mode switches update sidebar end-to-end",
      `Quick,
      page_store_load_and_mode_switches,
    ),
    test_case(
      "ToggleShow on referenceless Tutorial slide opens LanguageDocumentation",
      `Quick,
      toggle_show_on_referenceless_tutorial_slide,
    ),
  ],
);
