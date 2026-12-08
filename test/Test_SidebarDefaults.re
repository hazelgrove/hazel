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

  /* Entering Tutorial opens TaskReference even from closed or already-TaskReference state */
  List.iter(
    [Settings.Model.init.sidebar, probes_open, task_ref_open],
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
  let step = (settings, action) =>
    Settings.Update.update(~action, ~settings).model;
  let s0 = Settings.Model.init;
  let s1 = step(s0, Sidebar(ToggleShow));
  check(bool, "ToggleShow opens default sidebar", true, s1.sidebar.show);
  let s2 = step(s1, Sidebar(ToggleShow));
  check(bool, "ToggleShow closes sidebar again", false, s2.sidebar.show);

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
  ],
);
