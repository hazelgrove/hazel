open Alcotest;
open Web;

/* Export All / Import All must carry every slide the app shows: the
   Configuration slides, and the Documentation derivation slides even when
   Documentation mode has never been opened (no slide meta stored yet). */

let settings = Language.CoreSettings.on;

let export = () =>
  Export.mk_all(~core_settings=settings, ~instructor_mode=false, ~log="");

let import = (all: Export.all) =>
  Export.import_all(
    ~import_log=_ => (),
    all |> Export.yojson_of_all |> Yojson.Safe.to_string,
    ~exercise_specs=ExerciseSettings.exercises,
    ~tutorial_specs=TutorialSettings.lessons,
  );

let doc_names = (documentation: string): list(string) => {
  let (_, slides) =
    documentation
    |> Sexplib.Sexp.of_string
    |> ScratchMode.Model.persistent_of_sexp;
  List.map(~f=(sp: ScratchMode.Scratchpad.persistent) => sp.name, slides);
};

let derivation_doc_slides_exported = () => {
  HazelDB.kv_clear();
  let names = doc_names(export().documentation);
  List.iter(
    ~f=
      drv =>
        check(
          bool,
          drv ++ " is exported",
          true,
          List.mem(names, drv, ~equal=String.equal),
        ),
    Init.documentation_drv_slide_names(),
  );
};

let derivation_doc_slides_round_trip = () => {
  HazelDB.kv_clear();
  let all = export();
  HazelDB.kv_clear();
  import(all);
  let m = Editors.Store.load_documentation(~settings);
  let kinds =
    List.map(
      ~f=
        (sp: ScratchMode.Scratchpad.t) =>
          ScratchMode.Persist.load_scratchpad(~settings, "doc", sp.name),
      m.scratchpads,
    );
  List.iter(
    ~f=
      drv =>
        check(
          bool,
          drv ++ " is a derivation slide after import",
          true,
          List.exists(
            ~f=
              (sp: ScratchMode.Scratchpad.t) =>
                String.equal(sp.name, drv)
                && (
                  switch (sp.kind) {
                  | Drv(_) => true
                  | Code(_) => false
                  }
                ),
            kinds,
          ),
        ),
    Init.documentation_drv_slide_names(),
  );
};

module CM = ConfigurationMode;

/* The keys of the slides stored as edited (Some(..)); an untouched slide is
   stored as None, the "follow the built-in default" sentinel. */
let edited_slides = ((_, slides): CM.Model.persistent): list(string) =>
  List.filter_map(
    ~f=((key, slide)) => Option.is_some(slide) ? Some(key) : None,
    slides,
  );

/* A real edit to the Shortcuts slide, made current, normalized through
   persist the way the store holds it: Shortcuts Some(..), Colors None. */
let edited_config = (): CM.Model.persistent => {
  let text = ShortcutConfiguration.source.backup_text;
  let edited =
    Str.global_replace(Str.regexp_string("shortcuts"), "my_shortcuts", text);
  check(
    bool,
    "the edit actually changed the source",
    true,
    !String.equal(edited, text),
  );
  CM.Model.persist(
    CM.Model.unpersist(
      ~settings,
      (
        1,
        [
          (CM.Model.persistence_key(ColorScheme), None),
          (
            CM.Model.persistence_key(Shortcuts),
            Some(
              CellEditor.Model.from_persistent_zipper(
                ~root=Exp,
                Haz3lcore.PersistentZipper.of_slide_text(edited),
              ),
            ),
          ),
        ],
      ),
    ),
  );
};

let configuration_round_trips = () => {
  HazelDB.kv_clear();
  let edited = edited_config();
  check(
    list(string),
    "only the edited slide is stored",
    [CM.Model.persistence_key(Shortcuts)],
    edited_slides(edited),
  );
  CM.StoreConfig.save(edited);
  let all = export();
  HazelDB.kv_clear();
  import(all);
  check(
    string,
    "configuration survives export + import",
    CM.StoreConfig.serialize(edited),
    CM.StoreConfig.export(),
  );
};

/* A never-visited Configuration must not come back from a round trip as
   edited slides: that would pin the built-in Colors and Shortcuts as of the
   export, so later default changes would never reach this user. */
let untouched_configuration_stays_untouched = () => {
  HazelDB.kv_clear();
  let all = export();
  HazelDB.kv_clear();
  import(all);
  check(
    list(string),
    "no slide is stored as edited",
    [],
    edited_slides(CM.StoreConfig.load()),
  );
};

let drop_configuration = (json: Yojson.Safe.t): Yojson.Safe.t =>
  switch (json) {
  | `Assoc(fields) =>
    `Assoc(
      List.filter(
        ~f=((k, _)) => !String.equal(k, "configuration"),
        fields,
      ),
    )
  | _ => fail("export is not a JSON object")
  };

/* exports made before the configuration field existed still import */
let pre_configuration_export_imports = () => {
  HazelDB.kv_clear();
  let all =
    export()
    |> Export.yojson_of_all
    |> drop_configuration
    |> Export.all_of_yojson;
  check(string, "configuration defaults to empty", "", all.configuration);
};

/* ...and leave the Configuration already stored alone */
let pre_configuration_import_keeps_configuration = () => {
  HazelDB.kv_clear();
  let old_export =
    export()
    |> Export.yojson_of_all
    |> drop_configuration
    |> Yojson.Safe.to_string;
  let edited = edited_config();
  CM.StoreConfig.save(edited);
  Export.import_all(
    ~import_log=_ => (),
    old_export,
    ~exercise_specs=ExerciseSettings.exercises,
    ~tutorial_specs=TutorialSettings.lessons,
  );
  check(
    string,
    "stored configuration is unchanged",
    CM.StoreConfig.serialize(edited),
    CM.StoreConfig.export(),
  );
};

/* Share produces a link only for slides with shareable text. A derivation
   slide has none, so share_link returns None. */
let share_link_needs_text = () => {
  HazelDB.kv_clear();
  let slides =
    List.map(
      ~f=
        (sp: ScratchMode.Scratchpad.t) =>
          ScratchMode.Persist.load_scratchpad(~settings, "doc", sp.name),
      Editors.Store.load_documentation(~settings).scratchpads,
    );
  let is_drv = (sp: ScratchMode.Scratchpad.t) =>
    switch (sp.kind) {
    | Drv(_) => true
    | Code(_) => false
    };
  let drv = List.find_exn(slides, ~f=is_drv) |> ScratchMode.Update.share_link;
  check(
    bool,
    "derivation slide has no share link",
    true,
    Option.is_none(drv),
  );
  let code =
    List.find_exn(slides, ~f=sp => !is_drv(sp))
    |> ScratchMode.Update.share_link;
  check(
    list(string),
    "code slide sets both name and share",
    ["name", "share"],
    Option.value_map(code, ~default=[], ~f=link =>
      ShareLink.to_params(link) |> List.map(~f=fst)
    ),
  );
};

let page_update = (action: Page.Update.t, page: Page.Model.t): Page.Model.t =>
  Page.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action=_ => (),
    action,
    page,
  ).
    model;

let measured_metrics: FontMetrics.t = {
  row_height: 24.5,
  col_width: 9.6,
};
let scrolled_rows: Globals.VisibleRows.t = {
  first: 10,
  last: 50,
};

let with_live_environment = (page: Page.Model.t): Page.Model.t =>
  page
  |> page_update(Globals(SetFontMetrics(measured_metrics)))
  |> page_update(Globals(SetMetaDown(true)))
  |> page_update(Globals(SetSettingsFilter("probe")))
  |> page_update(Globals(Set(SetAutoprobe(All))))
  |> page_update(Globals(UpdateVisibleRows(scrolled_rows)));

let check_live_environment =
    (
      ~expect_meta_down=true,
      ~label: string,
      ~expect_rows: option(Globals.VisibleRows.t),
      g: Globals.t,
    ) => {
  check(
    bool,
    label ++ ": font metrics survive",
    true,
    FontMetrics.equal(g.font_metrics, measured_metrics),
  );
  check(bool, label ++ ": held modifier", expect_meta_down, g.meta_down);
  check(
    string,
    label ++ ": settings filter survives",
    "probe",
    g.settings_filter,
  );
  check(
    bool,
    label ++ ": visible rows",
    true,
    Option.equal(Globals.VisibleRows.equal, g.visible_rows, expect_rows),
  );
};

let import_all_keeps_environment = () => {
  HazelDB.kv_clear();
  let export_data = () =>
    export() |> Export.yojson_of_all |> Yojson.Safe.to_string;
  let data_probes_off = export_data();
  Page.Store.load()
  |> page_update(Globals(Set(SetAutoprobe(All))))
  |> Page.Store.save;
  let data = export_data();

  /* Same editor key (default Tutorial slide 0), but the imported program may
     be shorter than the scroll position: the rows go back to unset. */
  let same_editor = Page.Store.load() |> with_live_environment;
  let after_same =
    same_editor |> page_update(Globals(FinishImportAll(Some(data))));
  check_live_environment(
    ~label="FinishImportAll (same editor)",
    ~expect_rows=None,
    after_same.globals,
  );

  /* Same editor, but the imported settings have auto-probe off: scrolling
     is not tracked there, so the range would go stale. */
  let after_off =
    same_editor
    |> page_update(Globals(FinishImportAll(Some(data_probes_off))));
  check_live_environment(
    ~label="FinishImportAll (auto-probe off)",
    ~expect_rows=None,
    after_off.globals,
  );

  /* Different editor key (Scratch -> imported Tutorial): visible rows reset
     so Main.seed_visible_rows re-measures for the incoming editor. */
  let other_editor =
    Page.Store.load()
    |> page_update(Editors(SwitchMode(Scratch)))
    |> with_live_environment;
  check(
    bool,
    "switched to a different editor before import",
    true,
    !
      String.equal(
        Editors.Model.editor_key(other_editor.editors),
        Editors.Model.editor_key(same_editor.editors),
      ),
  );
  let after_other =
    other_editor |> page_update(Globals(FinishImportAll(Some(data))));
  check_live_environment(
    ~label="FinishImportAll (different editor)",
    ~expect_rows=None,
    after_other.globals,
  );
};

let log_import_keeps_environment = () => {
  HazelDB.kv_clear();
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
  let run_log_import = (page: Page.Model.t): Page.Model.t =>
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
          tail: None,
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

  /* Already on the reset target editor, but the reset settings have
     auto-probe off. */
  let same_editor = Page.Model.reset() |> with_live_environment;
  let after_same = run_log_import(same_editor);
  check(
    string,
    "log import stayed on the same editor",
    Editors.Model.editor_key(same_editor.editors),
    Editors.Model.editor_key(after_same.editors),
  );
  check_live_environment(
    ~label="Log FinishImport (same editor)",
    ~expect_rows=None,
    after_same.globals,
  );

  /* On a different mode (Scratch): reset moves to Tutorial, so visible rows
     reset to None. */
  let other_editor =
    Page.Store.load()
    |> page_update(Editors(SwitchMode(Scratch)))
    |> with_live_environment;
  let after_other = run_log_import(other_editor);
  check_live_environment(
    ~label="Log FinishImport (different editor)",
    ~expect_rows=None,
    after_other.globals,
  );
};

let restore_last_known_good_keeps_environment = () => {
  HazelDB.kv_clear();
  let wrap = (page: Page.Model.t): Logged.Model.t => {
    current: {
      current: page,
      undo_stack: [],
      redo_stack: [],
      tail: None,
    },
    future_log: [],
    past_log: [],
    replay_messages: [],
    replay_toggle: false,
  };
  let restore = (~good: Page.Model.t, ~current: Page.Model.t): Page.Model.t => {
    CrashHandling.last_known_good := Some(wrap(good));
    CrashHandling.current_exception := Some(CrashHandling.View("boom"));
    let result =
      CrashHandling.Update.update(
        ~import_log=_ => (),
        ~get_log_and=_ => (),
        ~schedule_action=_ => (),
        Globals(RestoreLastKnownGood),
        { model: wrap(current) },
      ).
        model.
        model.
        current.
        current;
    CrashHandling.last_known_good := None;
    result;
  };

  /* Snapshot captured before font measurement (default 10x10 metrics) on the
     same editor: recovery keeps the live metrics and filter, but the
     snapshot's own rows, since the live ones may be what crashed, and no held
     modifier, since its release may have gone unheard. */
  let drawn_rows: Globals.VisibleRows.t = {
    first: 0,
    last: 40,
  };
  let good_same =
    Page.Store.load()
    |> page_update(Globals(Set(SetAutoprobe(All))))
    |> page_update(Globals(UpdateVisibleRows(drawn_rows)));
  let current = Page.Store.load() |> with_live_environment;
  let restored_same = restore(~good=good_same, ~current);
  check_live_environment(
    ~expect_meta_down=false,
    ~label="RestoreLastKnownGood (same editor)",
    ~expect_rows=Some(drawn_rows),
    restored_same.globals,
  );

  /* Snapshot on a different editor: visible rows reset to None. */
  let good_other =
    Page.Store.load() |> page_update(Editors(SwitchMode(Scratch)));
  let restored_other = restore(~good=good_other, ~current);
  check_live_environment(
    ~expect_meta_down=false,
    ~label="RestoreLastKnownGood (different editor)",
    ~expect_rows=None,
    restored_other.globals,
  );
};

/* A crash in calculate goes back to the model from before the action, keeping
   what the action changed of the live environment. */
let calculate_crash_keeps_environment = () => {
  HazelDB.kv_clear();
  let wrap = (page: Page.Model.t): CrashHandling.Model.t => {
    model: {
      current: {
        current: page,
        undo_stack: [],
        redo_stack: [],
        tail: None,
      },
      future_log: [],
      past_log: [],
      replay_messages: [],
      replay_toggle: false,
    },
  };
  let previous = Page.Store.load();
  let live = previous |> with_live_environment;
  /* No tutorial has this index, so calculating it raises. */
  let crashing = {
    ...live,
    editors:
      switch (live.editors) {
      | Tutorial(m) =>
        Editors.Model.Tutorial({
          ...m,
          current: List.length(m.exercises),
        })
      | Scratch(_)
      | Documentation(_)
      | Exercises(_)
      | Config(_) => fail("expected the default mode to be Tutorial")
      },
  };
  let recovered =
    CrashHandling.Update.calculate(
      ~schedule_action=_ => (),
      ~is_edited=true,
      ~dynamics=false,
      wrap(previous),
      wrap(crashing),
    ).
      model.
      current.
      current;
  let crashed =
    switch (CrashHandling.current_exception^) {
    | Some(Calculate(_)) => true
    | Some(Update(_) | View(_))
    | None => false
    };
  CrashHandling.current_exception := None;
  check(bool, "calculate crashed", true, crashed);
  check(
    string,
    "went back to the previous editor",
    Editors.Model.editor_key(previous.editors),
    Editors.Model.editor_key(recovered.editors),
  );
  check_live_environment(
    ~label="crash in calculate",
    ~expect_rows=None,
    recovered.globals,
  );
};

/* The crash screen hears no key releases, and drops the SetMetaDown that a
   window blur sends. */
let dismissing_crash_screen_releases_modifier = () => {
  HazelDB.kv_clear();
  let update = (action, model) =>
    CrashHandling.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action=_ => (),
      action,
      model,
    ).
      model;
  let held: CrashHandling.Model.t = {
    model: {
      current: {
        current: Page.Store.load() |> with_live_environment,
        undo_stack: [],
        redo_stack: [],
        tail: None,
      },
      future_log: [],
      past_log: [],
      replay_messages: [],
      replay_toggle: false,
    },
  };
  CrashHandling.current_exception := Some(CrashHandling.Update("boom"));
  let dismissed =
    held
    |> update(Globals(SetMetaDown(false)))
    |> update(Globals(ClearException));
  check(
    bool,
    "exception cleared",
    true,
    Option.is_none(CrashHandling.current_exception^),
  );
  check(
    bool,
    "no modifier held",
    false,
    dismissed.model.current.current.globals.meta_down,
  );
};

let tests = (
  "ExportAll",
  [
    test_case(
      "derivation doc slides are exported before Documentation is opened",
      `Quick,
      derivation_doc_slides_exported,
    ),
    test_case(
      "derivation doc slides survive export + import",
      `Quick,
      derivation_doc_slides_round_trip,
    ),
    test_case(
      "configuration survives export + import",
      `Quick,
      configuration_round_trips,
    ),
    test_case(
      "an untouched configuration stays untouched after export + import",
      `Quick,
      untouched_configuration_stays_untouched,
    ),
    test_case(
      "exports without a configuration field still parse",
      `Quick,
      pre_configuration_export_imports,
    ),
    test_case(
      "importing an export without configuration keeps the stored one",
      `Quick,
      pre_configuration_import_keeps_configuration,
    ),
    test_case(
      "Share on a derivation slide produces no share link",
      `Quick,
      share_link_needs_text,
    ),
    test_case(
      "FinishImportAll keeps live page environment",
      `Quick,
      import_all_keeps_environment,
    ),
    test_case(
      "Log FinishImport keeps live page environment",
      `Quick,
      log_import_keeps_environment,
    ),
    test_case(
      "RestoreLastKnownGood keeps live page environment",
      `Quick,
      restore_last_known_good_keeps_environment,
    ),
    test_case(
      "a crash in calculate keeps the live page environment",
      `Quick,
      calculate_crash_keeps_environment,
    ),
    test_case(
      "dismissing the crash screen releases a held modifier",
      `Quick,
      dismissing_crash_screen_releases_modifier,
    ),
  ],
);
