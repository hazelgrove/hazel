open Alcotest;
open Web;
module P = ScratchMode.Persist;
module Seen = Test_SaveLeft.Law;
let settings = Language.CoreSettings.on;

let save = (prefix, current, slides) => {
  P.save_meta(
    prefix,
    {
      current,
      names: List.map(slides, ~f=fst),
    },
  );
  List.iter(slides, ~f=((name, text)) =>
    TestStore.save_code_slide(prefix, name, text)
  );
};

let import = (~import_log=_ => (), file) =>
  Export.import_all(
    ~import_log,
    file |> Export.yojson_of_all |> Yojson.Safe.to_string,
    ~exercise_specs=ExerciseSettings.exercises,
    ~tutorial_lessons=TutorialSettings.lessons,
  );

let with_alerts = f => {
  open Js_of_ocaml;
  let messages = ref([]);
  let alert = msg => messages := [Js.to_string(msg), ...messages^];
  let value =
    FakePage.with_props(
      FakePage.window,
      [("alert", Js.Unsafe.inject(Js.wrap_callback(alert)))],
      f,
    );
  (value, messages^);
};
let reported = (substring, f) => {
  let (value, messages) = with_alerts(f);
  check(
    bool,
    "named " ++ substring,
    true,
    List.exists(messages, ~f=String.is_substring(~substring)),
  );
  value;
};

let damaged_import = () =>
  Test_HazelDB.with_transactions((~flush, ~get as _) => {
    let file = Test_LivePage.small_export(Off);
    save("scratch", 0, [("A", "1")]);
    flush();
    let before = HazelDB.cache^;
    reported("tutorial", () =>
      import(
        ~import_log=_ => fail("imported log"),
        {
          ...file,
          tutorial: "(",
        },
      )
    );
    flush();
    check(bool, "no cache writes", true, phys_equal(before, HazelDB.cache^));
    Test_HazelDB.reload(flush);
    check(
      bool,
      "no database writes",
      true,
      Util.Maps.StringMap.equal(String.equal, before, HazelDB.cache^),
    );
  });

let truncated = () => {
  save("scratch", 0, [("A", "2"), ("B", "1")]);
  HazelDB.kv_save(P.slide_key("scratch", "A"), "(");
};

let read = (prefix, name) =>
  P.load_scratchpad(~settings, prefix, name) |> Seen.slide_text;

let open_b = () => {
  let deck = Editors.Store.load_scratch(~settings);
  let current =
    List.findi(deck.scratchpads, ~f=(_, s: ScratchMode.Scratchpad.t) =>
      String.equal(s.name, "B")
    )
    |> Option.value_exn
    |> fst;
  let opened =
    P.hydrate_current(
      ~settings,
      "scratch",
      {
        ...deck,
        current,
      },
    );
  check(
    string,
    "open B",
    "1",
    Seen.slide_text(List.nth_exn(opened.scratchpads, current)),
  );
};

let export = prefix =>
  P.export_all(prefix, ~default_names=[], ~default_current=0);

let reimport = () => {
  let data = export("scratch");
  HazelDB.kv_clear();
  Test_HazelDB.commit(() => P.import_all("scratch", data));
  open_b();
};

let bad_index = () => {
  save("scratch", 1, [("A", "1")]);
  let (page, messages) = with_alerts(() => Test_SaveLeft.open_in(Scratch));
  check(int, "one dialog on load", 1, List.length(messages));
  check(
    bool,
    "names the bad position",
    true,
    String.is_substring(List.hd_exn(messages), ~substring="position 1"),
  );
  let ((deck, exported), more) =
    with_alerts(() => {
      let deck =
        Test_SaveLeft.scratchpads(page)
        |> P.hydrate_current(~settings, "scratch");
      Page.Store.save(page.current);
      let (current, _) =
        export("scratch")
        |> Sexplib.Sexp.of_string
        |> ScratchMode.Model.persistent_of_sexp;
      (deck, current);
    });
  check(list(string), "no repeat on hydration, save or export", [], more);
  check(int, "exported position", 0, exported);
  check(int, "current", 0, deck.current);
  check(string, "A", "1", Seen.slide_text(List.hd_exn(deck.scratchpads)));
};

let empty_config = () => {
  HazelDB.kv_save(ConfigurationMode.StoreConfig.key_string, "(0 ())");
  let deck = Editors.Store.load_config(~settings);
  check(int, "first", 0, deck.current);
  check(
    int,
    "built-ins",
    List.length(ConfigurationMode.Model.all_of_config_type),
    List.length(deck.configs),
  );
  ignore(ConfigurationMode.Model.get_current_config(deck));
  module CM = ConfigurationMode;
  HazelDB.kv_save(
    CM.StoreConfig.key_string,
    "(9 ((Shortcuts ()) (Colors ())))",
  );
  let direct = Editors.Store.load_config(~settings);
  let exported =
    CM.StoreConfig.export()
    |> Sexplib.Sexp.of_string
    |> CM.Model.persistent_of_sexp;
  let imported = CM.Model.unpersist(~settings, exported);
  check(
    int,
    "same slide before and after export",
    direct.current,
    imported.current,
  );
  check(
    bool,
    "first saved slide",
    true,
    Poly.equal(CM.Model.Shortcuts, CM.Model.get_current_config_type(direct)),
  );
};

let retired_lesson = () => {
  let id = Util.Id.mk_str("retired lesson");
  let data =
    TutorialsMode.Model.{
      cur_exercise: id,
      exercise_data: [(id, [])],
    }
    |> TutorialsMode.Store.sexp_of_exercise_export
    |> Sexplib.Sexp.to_string;
  reported(Util.Id.to_string(id), () =>
    TutorialsMode.Store.prepare_import(
      data,
      ~tutorial_lessons=TutorialSettings.lessons,
    )
    |> Store.commit
  );
  check(
    bool,
    "no retired id saved",
    true,
    Option.is_none(HazelDB.kv_get(Store.key_to_string(CurrentTutorial))),
  );
  check(
    bool,
    "known lesson",
    true,
    List.exists(TutorialSettings.lessons, ~f=l =>
      Util.Id.equal(l.id, TutorialsMode.StoreTutorialKey.load())
    ),
  );
};

let invalid_file = () => {
  save("scratch", 0, [("A", "1")]);
  let page = Test_SaveLeft.open_in(Scratch);
  let edited = Test_SaveLeft.run(page, Test_SaveLeft.paste);
  check(int, "setup", 1, Test_Undo.undo_len(edited));
  let before = HazelDB.cache^;
  let after =
    reported("export file", () =>
      Test_SaveLeft.run(edited, Globals(FinishImportAll(Some("{"))))
    );
  check(bool, "same history and page", true, phys_equal(edited, after));
  check(bool, "same store", true, phys_equal(before, HazelDB.cache^));
};

/* Neither text of another kind nor a value of another type is a slide. */
let import_of_another_file_changes_nothing = () => {
  open Test_SaveLeft;
  save("scratch", 0, [("A", "1")]);
  let m = run_all(open_in(Scratch), [paste, undo]);
  check(int, "redo before import", 1, Test_Undo.redo_len(m));
  let import = file =>
    with_alerts(() =>
      run(m, Editors(Scratch(FinishImportScratchpad(Some(file)))))
    );
  List.iter(
    ["", "(", "let x = (1 in x", "((editor 1))"],
    ~f=file => {
      let (after, said) = import(file);
      check(
        bool,
        "same slide",
        true,
        phys_equal(scratchpads(after), scratchpads(m)),
      );
      check(int, "undo", 0, Test_Undo.undo_len(after));
      check(int, "redo", 1, Test_Undo.redo_len(after));
      check(int, "told once", 1, List.length(said));
      check(
        bool,
        "names a slide",
        true,
        String.is_substring(List.hd_exn(said), ~substring="slide"),
      );
    },
  );
  let slide_file =
    CellEditor.Model.from_persistent_zipper(
      ~root=Exp,
      Haz3lcore.PersistentZipper.of_slide_text("2"),
    )
    |> CellEditor.Model.sexp_of_persistent
    |> Sexplib.Sexp.to_string;
  let (after, said) = import(slide_file);
  check(int, "a slide is imported", 1, Test_Undo.undo_len(after));
  check(
    string,
    "imported text",
    "2",
    Seen.slide_text(List.hd_exn(scratchpads(after).scratchpads)),
  );
  check(list(string), "without a word", [], said);
};

/* Say yes to deletion but give no name for the new slide. */
let last_slide_stays_without_a_new_name = () => {
  open Js_of_ocaml;
  let name = List.hd_exn(snd(Editors.Store.doc_defaults()));
  save("doc", 0, [(name, "1")]);
  let m = Test_SaveLeft.open_in(Documentation);
  let asked = ref(false);
  let prompt = (_, _) => {
    asked := true;
    Js.null;
  };
  let after =
    FakePage.with_props(
      FakePage.window,
      [
        ("confirm", Js.Unsafe.inject(Js.wrap_callback(_ => Js._true))),
        ("prompt", Js.Unsafe.inject(Js.wrap_callback(prompt))),
      ],
      () =>
      Test_SaveLeft.run(m, Editors(Scratch(DeleteSlide)))
    );
  check(bool, "asked for a name", true, asked^);
  switch (after.current.editors) {
  | Documentation(deck) =>
    check(
      list(string),
      "the slide stays",
      [name],
      ScratchMode.Model.scratchpad_names(deck),
    );
    check(
      string,
      "still selected",
      "1",
      Seen.slide_text(List.nth_exn(deck.scratchpads, deck.current)),
    );
  | Scratch(_)
  | Exercises(_)
  | Config(_)
  | Tutorial(_) => fail("left Documentation")
  };
  check(int, "nothing to undo", 0, Test_Undo.undo_len(after));
};

let log_file = (file, log) =>
  Export.yojson_of_all({
    ...file,
    log,
  })
  |> Yojson.Safe.to_string;

let replay = (file, log, page) => {
  let data = log_file(file, log);
  Logged.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action=_ => (),
    Globals(Log(FinishImport(Some(data)))),
    page,
  ).
    model;
};

let check_actions = (expected, entries) =>
  check(
    string,
    "actions in order",
    Log.Entry.show_s(expected),
    Log.Entry.show_s(entries),
  );

let exported_log = (~flush: Test_HazelDB.flush) => {
  let data = ref(None);
  Log.get_and(log => data := Some(log));
  flush();
  Option.value_exn(data^);
};

let occurrences = (log, text) =>
  List.length(
    String.substr_index_all(log, ~may_overlap=false, ~pattern=text),
  );

let check_slide_headers = log =>
  switch (Sexplib.Sexp.of_string(log)) {
  | List([first, a, b, second, c, d]) =>
    let check_header = (name, header) => {
      let text = Sexplib.Sexp.to_string(header);
      check(int, "build", 1, occurrences(text, BuildMeta.label));
      check(int, "slide", 1, occurrences(text, name));
    };
    check_header("FirstSlide", first);
    check_header("SecondSlide", second);
    List.iter([a, b, c, d], ~f=item => ignore(Log.Entry.t_of_sexp(item)));
  | _ => fail("expected a header before each pair of actions")
  };

/* Each run identifies its build and slide once, including after reimport. */
let log_sections = () =>
  Test_HazelDB.with_transactions((~flush, ~get as _) => {
    save("scratch", 0, [("FirstSlide", "1"), ("SecondSlide", "2")]);
    let first = Test_SaveLeft.open_in(Scratch);
    let second = Test_SaveLeft.run(first, Test_SaveLeft.slide(1));
    let record = state => Log.update(Globals(Undo), Updated.return(state));
    record(first);
    record(first);
    record(second);
    record(second);
    let log = exported_log(~flush);
    check(int, "build once per run", 2, occurrences(log, BuildMeta.label));
    check_slide_headers(log);
    check(int, "first slide", 1, occurrences(log, "FirstSlide"));
    check(int, "second slide", 1, occurrences(log, "SecondSlide"));
    Log.import(log);
    check(string, "export after import", log, exported_log(~flush));
    record(second);
    check(
      int,
      "continuing the run",
      2,
      occurrences(exported_log(~flush), BuildMeta.label),
    );
    Log.sync_count();
    flush();
    check(int, "only actions count", 5, LogCount.get());
  });

/* A build change on one slide starts a section. A failed first write
   must roll back the boundary with its action. */
let log_build_change = () =>
  Test_HazelDB.with_transactions((~flush, ~get as _) => {
    save("scratch", 0, [("SameSlide", "1")]);
    let editors = Test_SaveLeft.open_in(Scratch).current.editors;
    let a: Log.Entry.t = (1., Globals(Undo));
    let b: Log.Entry.t = (2., Globals(Redo));
    Log.Entry.save(~editors, a);
    let old =
      String.substr_replace_all(
        exported_log(~flush),
        ~pattern=BuildMeta.label,
        ~with_="older-build",
      );
    Log.import(old);
    flush();
    Log.Entry.save(~editors, b);
    reported("latest action", () => flush(~fail_at=2, ()));
    check(string, "aborted append", old, exported_log(~flush));
    Log.Entry.save(~editors, b);
    let log = exported_log(~flush);
    check(int, "previous build", 1, occurrences(log, "older-build"));
    check(int, "new build", 1, occurrences(log, BuildMeta.label));
    check(int, "same slide in each run", 2, occurrences(log, "SameSlide"));
    let file = log_file(Test_LivePage.small_export(Off), log);
    check_actions(
      [a, b],
      Log.read(~from_export=Export.import_just_log, file)
      |> Result.ok_or_failwith,
    );
  });

/* Clearing a log starts a new run even on the same exercise. */
let log_clear = () =>
  Test_HazelDB.with_transactions((~flush, ~get as _) => {
    let first = List.hd_exn(ExerciseSettings.exercises);
    let id = Exercise.id_of(first);
    ExercisesMode.StoreExerciseKey.save(id);
    let editors = Test_SaveLeft.open_in(Exercises).current.editors;
    let record = () => Log.Entry.save(~editors, (1., Globals(Undo)));
    record();
    Log.DB.clear_and(() => ());
    record();
    let log = exported_log(~flush);
    check(
      int,
      "first header after clear",
      1,
      occurrences(log, BuildMeta.label),
    );
    check(int, "exercise id", 1, occurrences(log, Util.Id.to_string(id)));
    check(int, "action count after clear", 1, LogCount.get());
  });

let log_feedback = () =>
  Test_HazelDB.with_transactions((~flush, ~get as _) => {
    let scheduled = ref([]);
    let send = (action, page) =>
      Logged.Update.update(
        ~import_log=Log.import,
        ~get_log_and=Log.get_and,
        ~schedule_action=a => scheduled := [a, ...scheduled^],
        action,
        page,
      ).
        model;
    Settings.Store.save({
      ...Settings.Model.init,
      show_log_panel: true,
    });
    flush();
    let start = Logged.Model.load();
    let open_panel: Page.Update.t =
      Globals(Set(Sidebar(SwitchPanel(LogControl))));
    let opened = send(open_panel, start);
    check(int, "no redraw before commit", 0, List.length(scheduled^));
    flush();
    check(
      list(string),
      "redraw the visible count after append",
      [Page.Update.show(Globals(Redraw))],
      List.map(scheduled^, ~f=Page.Update.show),
    );
    scheduled := [];
    ignore(send(open_panel, start));
    reported("latest action", () => flush(~fail_open=true, ()));
    check(int, "no redraw on failure", 0, List.length(scheduled^));
    ignore(send(Globals(Set(ShowLogPanel)), opened));
    flush();
    check(int, "no redraw for a hidden panel", 0, List.length(scheduled^));
    let pending = send(Globals(Log(ClearLog)), opened);
    check(list(string), "no premature success", [], pending.replay_messages);
    reported("Could not clear", () => flush(~fail_open=true, ()));
    check(int, "no confirmation on failure", 0, List.length(scheduled^));
    let pending = send(Globals(Log(ClearLog)), pending);
    flush();
    let confirmed = send(List.hd_exn(scheduled^), pending);
    check(
      list(string),
      "confirmed on commit",
      ["Cleared all log entries"],
      confirmed.replay_messages,
    );
  });

let stored_actions = (~flush: Test_HazelDB.flush, expected) => {
  check_actions(
    expected,
    exported_log(~flush) |> Log.read |> Result.ok_or_failwith,
  );
  check(int, "committed count", List.length(expected), LogCount.get());
};

/* Pre-section rows left in IndexedDB must not poison newly exported logs. */
let log_ignores_legacy_rows = () =>
  Test_HazelDB.with_transactions((~flush, ~get as _) => {
    open Js_of_ocaml;
    let db = Js.Unsafe.get(FakePage.window, "indexedDB");
    let seed = (k, v) =>
      ignore(
        Js.Unsafe.meth_call(
          db,
          "seedLog",
          [|
            Js.Unsafe.inject(Js.string(k)),
            Js.Unsafe.inject(Js.string(v)),
          |],
        ),
      );
    seed("1735000000001", "(1735000000001. (Globals Undo))");
    seed("!0000000000", "(1735000000002. (Globals Redo))");
    save("scratch", 0, [("A", "1")]);
    let editors = Test_SaveLeft.open_in(Scratch).current.editors;
    let action: Log.Entry.t = (3., Globals(Undo));
    Log.Entry.save(~editors, action);
    let log = exported_log(~flush);
    check_actions([action], Log.read(log) |> Result.ok_or_failwith);
    Log.sync_count();
    flush();
    check(int, "legacy rows excluded from count", 1, LogCount.get());
    Log.import(log);
    stored_actions(~flush, [action]);
  });

let section =
  Sexplib.Sexp.of_string(
    "(Section (build demo) (mode Scratch) (assignment (A)))",
  );
let section_b =
  Sexplib.Sexp.of_string(
    "(Section (build demo) (mode Scratch) (assignment (B)))",
  );
let tagged = items => Sexplib.Sexp.(to_string(List([section, ...items])));
let serialize_log = entries =>
  tagged(List.map(entries, ~f=Log.Entry.sexp_of_t));

let rejected_log = () =>
  Test_HazelDB.with_transactions((~flush, ~get) => {
    let file = Test_LivePage.small_export(Off);
    save("scratch", 0, [("A", "1")]);
    Editors.StoreMode.save(Scratch);
    let page = Logged.Model.load();
    let before = HazelDB.cache^;
    let old: Log.Entry.s = [(5., Globals(Undo))];
    Log.import(serialize_log(old));
    flush();
    let key = P.slide_key("scratch", "A");
    let saved = Option.value_exn(get(key));
    List.iter(
      [
        tagged([Atom("x")]),
        tagged([]),
        "((1 (Globals Undo)))",
        "(",
        "atom",
        "((Section broken))",
      ],
      ~f=log => {
        reported("action log", () => Log.import(log));
        stored_actions(~flush, old);
        let after = reported("action log", () => replay(file, log, page));
        flush();
        check(option(string), "saved A", Some(saved), get(key));
        check(bool, "page intact", true, phys_equal(page, after));
        check(bool, "no reset", true, phys_equal(before, HazelDB.cache^));
      },
    );
  });

let mixed_log = () => {
  let first: Log.Entry.t = (1., Globals(Undo));
  let last: Log.Entry.t = (2., Globals(Redo));
  let log =
    tagged([
      Log.Entry.sexp_of_t(first),
      section_b,
      Atom("unreadable"),
      Log.Entry.sexp_of_t(last),
    ]);
  (log, [first, last]);
};

let one_omission = [
  "Left out 1 entry of the action log that could not be read.",
];
let import_mixed_log = () =>
  Test_HazelDB.with_transactions((~flush, ~get as _) => {
    let (log, actions) = mixed_log();
    let ((), said) = with_alerts(() => Log.import(log));
    check(list(string), "one omission on import", one_omission, said);
    stored_actions(~flush, actions);
    let clean =
      String.substr_replace_all(log, ~pattern="unreadable", ~with_="");
    check(
      string,
      "the next readable action belongs to B",
      Sexplib.Sexp.(of_string(clean) |> to_string),
      Sexplib.Sexp.(of_string(exported_log(~flush)) |> to_string),
    );
  });

/* Empty or all-unreadable sections are dropped and adjacent identical
   sections merge; Configuration mode records its slide persistence keys. */
let log_merge_and_config_sections = () =>
  Test_HazelDB.with_transactions((~flush, ~get as _) => {
    let first: Log.Entry.t = (1., Globals(Undo));
    let last: Log.Entry.t = (2., Globals(Redo));
    let merged_input =
      Sexplib.Sexp.(
        to_string(
          List([
            section_b,
            section,
            Log.Entry.sexp_of_t(first),
            section_b,
            Atom("unreadable"),
            section,
            Log.Entry.sexp_of_t(last),
          ]),
        )
      );
    let ((), said) = with_alerts(() => Log.import(merged_input));
    check(list(string), "one omission when merging", one_omission, said);
    stored_actions(~flush, [first, last]);
    let exported = exported_log(~flush);
    check(int, "merged to one section", 1, occurrences(exported, "Section"));
    check(int, "dropped section B", 0, occurrences(exported, "(B)"));
    let tiny =
      CellEditor.Model.from_persistent_zipper(
        ~root=Exp,
        {
          zipper: "",
          backup_text: "1",
        },
      );
    ConfigurationMode.StoreConfig.save((
      0,
      [
        (ConfigurationMode.Model.persistence_key(ColorScheme), Some(tiny)),
        (ConfigurationMode.Model.persistence_key(Shortcuts), Some(tiny)),
      ],
    ));
    let colors = Test_SaveLeft.open_in(Config);
    let shortcuts =
      Test_SaveLeft.run(colors, Editors(ShowConfig(Shortcuts)));
    Log.DB.clear_and(() => ());
    Log.update(Globals(Undo), Updated.return(colors));
    Log.update(Globals(Redo), Updated.return(shortcuts));
    let config_log = exported_log(~flush);
    check(
      int,
      "configuration mode twice",
      2,
      occurrences(config_log, "Configuration"),
    );
    check(int, "Colors key", 1, occurrences(config_log, "(Colors)"));
    check(int, "Shortcuts key", 1, occurrences(config_log, "(Shortcuts)"));
  });

let replay_mixed_log = () => {
  let file = Test_LivePage.small_export(Off);
  let (log, actions) = mixed_log();
  let recovery = "recovery:1:scratch:A";
  HazelDB.kv_save(recovery, "(");
  let playing = {
    ...Logged.Model.load(),
    past_log: [(0., Globals(Undo))],
    replay_toggle: true,
  };
  let delivered = ref(false);
  let reply = Page.Update.schedule_reply(_ => delivered := true);
  let (page, said) = with_alerts(() => replay(file, log, playing));
  reply(Globals(SetAgentGlobals(SetAvailableLLMs([]))));
  check(bool, "retired the previous page's replies", false, delivered^);
  check_actions([], page.past_log);
  check(bool, "new replay starts paused", false, page.replay_toggle);
  check(
    option(string),
    "replay keeps recovery copies",
    Some("("),
    HazelDB.kv_get(recovery),
  );
  check(list(string), "one omission on replay", one_omission, said);
  check_actions(actions, page.future_log);
};

let stored_value = f =>
  List.exists(HazelDB.kv_keys(), ~f=key =>
    Option.exists(HazelDB.kv_get(key), ~f)
  );

/* A settings record cut off just after the API key. Keep this fixture
   independent of whether a newer writer still serializes that field. */
let private_settings = () => {
  let marker = "test-key-for-damaged-settings";
  let damaged = "((agent_globals((api_key(" ++ marker ++ "))";
  HazelDB.kv_save(Settings.Store.key_string, damaged);
  let (loaded, messages) = with_alerts(Settings.Store.load);
  check(bool, "defaults", true, Poly.equal(Settings.Model.init, loaded));
  Settings.Store.save(loaded);
  check(
    bool,
    "no copy of the key anywhere",
    false,
    stored_value(String.is_substring(~substring=marker)),
  );
  check(list(string), "quiet settings recovery", [], messages);
};

let quiet_defaults = () => {
  let check_store = (key, load, default) => {
    HazelDB.kv_save(key, "(");
    let before = HazelDB.cache^;
    let (value, messages) = with_alerts(load);
    check(bool, key ++ " default", true, Poly.equal(default(), value));
    check(list(string), key ++ " quiet", [], messages);
    check(bool, key ++ " no copy", true, phys_equal(before, HazelDB.cache^));
  };
  ExplainThisModel.Store.(check_store(key_string, load, default));
  Editors.StoreMode.(check_store(key_string, load, default));
  TutorialsMode.StoreTutorialKey.(check_store(key_string, load, default));
  ExercisesMode.StoreExerciseKey.(check_store(key_string, load, default));
};

let kept_originals = () => {
  let key = P.slide_key("scratch", "A");
  truncated();
  let edit = () => {
    let page = reported(key, () => Test_SaveLeft.open_in(Scratch));
    let edited = Test_SaveLeft.run(page, Test_SaveLeft.paste);
    Page.Store.save(~autosave=true, edited.current);
    check(
      bool,
      "editable replacement",
      true,
      Test_SaveLeft.marked(read("scratch", "A")),
    );
  };
  edit();
  HazelDB.kv_save(key, "((cut");
  edit();
  List.iter(["(", "((cut"], ~f=text =>
    check(bool, "original " ++ text, true, stored_value(String.equal(text)))
  );
};

let chat_selection = () => {
  let p = Agent.Persistent.persist(Agent.Utils.init());
  let current = Util.Id.mk_str("absent");
  let restored =
    reported("chat", () =>
      Agent.Persistent.unpersist({
        ...p,
        chat_system: {
          ...p.chat_system,
          current,
        },
      })
    );
  check(
    bool,
    "existing chat",
    true,
    Util.Id.equal(p.chat_system.current, restored.chat_system.current),
  );
};

module Law = {
  let slides = [
    ("scratch", "A", "1"),
    ("scratch", "B", "2"),
    ("doc", "C", "3"),
  ];
  let chat = P.agent_key("scratch", "A");
  let chat_only = "Conversation";
  let only_key = P.agent_key("scratch", chat_only);
  let config = ConfigurationMode.StoreConfig.key_string;
  let theorem = lazy(Test_SaveLeft.index_of_kind(`Theorem));
  let lesson = 1;
  let keys = () =>
    List.map(slides, ~f=((p, n, _)) => P.slide_key(p, n))
    @ [
      P.meta_key("scratch"),
      P.meta_key("doc"),
      chat,
      only_key,
      Settings.Store.key_string,
      ExplainThisModel.Store.key_string,
      config,
      Seen.key(Lesson(lesson)),
      Seen.key(Exercise(Lazy.force(theorem))),
      Store.key_to_string(CurrentTutorial),
      Store.key_to_string(CurrentExercise),
      Editors.StoreMode.key_string,
    ];

  /* Avoid rebuilding the large built-in lessons for each draw. */
  let edited_config = lazy(Test_ExportAll.edited_config());
  let save_theorem = () => {
    let spec = List.nth_exn(ExerciseSettings.exercises, Lazy.force(theorem));
    let model =
      ExercisesMode.Model.exercise_of_spec(
        ~settings,
        ~instructor_mode=false,
        spec,
      );
    switch (model) {
    | Theorem(m) =>
      let lemmas =
        CellEditor.Model.from_persistent_zipper(
          ~root=Exp,
          Haz3lcore.PersistentZipper.of_slide_text(Test_SaveLeft.mark),
        )
        |> CellEditor.Model.unpersist(~settings);
      ExercisesMode.Store.save_exercise(
        Theorem({
          ...m,
          cells: {
            ...m.cells,
            lemmas,
          },
        }),
      );
      ExercisesMode.StoreExerciseKey.save(m.id);
    | Code(_)
    | Derivation(_) => fail("expected a theorem")
    };
  };

  let save_chat = (name, dev_notes) => {
    let agent = Agent.Persistent.persist(Agent.Utils.init());
    P.save_agent(
      "scratch",
      name,
      {
        ...agent,
        prompting: {
          ...agent.prompting,
          dev_notes,
        },
      },
    );
  };

  let seed = () => {
    HazelDB.kv_clear();
    Test_ExportAll.leave_out_lessons();
    save("scratch", 1, [("A", "1"), ("B", "2")]);
    /* An untouched editor can have only the conversation key. */
    P.save_meta(
      "scratch",
      {
        current: 1,
        names: ["A", "B", chat_only],
      },
    );
    save("doc", 0, [("C", "3")]);
    save_chat(chat_only, "notes");
    save_chat("A", "4");
    Settings.Store.save({
      ...Settings.Model.init,
      autoprobe_mode: All,
    });
    ExplainThisModel.Store.save({
      ...ExplainThisModel.init,
      specificity_open: true,
    });
    ConfigurationMode.StoreConfig.save(Lazy.force(edited_config));
    let id = List.nth_exn(TutorialSettings.lessons, lesson).id;
    TutorialsMode.StoreTutorialKey.save(id);
    HazelDB.kv_save(
      Seen.key(Lesson(lesson)),
      TutorialMode.Model.sexp_of_persistent([
        (YourImpl, Haz3lcore.PersistentZipper.of_text("5")),
      ])
      |> Sexplib.Sexp.to_string,
    );
    save_theorem();
    Editors.StoreMode.save(Documentation);
  };

  [@deriving show({ with_path: false })]
  type fault =
    | Keep
    | Cut
    | Empty
    | Wrong(int);
  /* Without doc metadata the export includes every built-in slide.
     Leave that larger recovery to the full run. */
  let cases = (~whole) => {
    open QCheck.Gen;
    let gen = oneof_list([Keep, Keep, Cut, Empty, Wrong(-1), Wrong(99)]);
    let draw = key =>
      if (!whole && String.equal(key, P.meta_key("doc"))) {
        return((key, Keep));
      } else {
        map(f => (key, f), gen);
      };
    QCheck.make(
      ~print=
        QCheck.Print.list(
          QCheck.Print.pair(QCheck.Print.string, show_fault),
        ),
      bind(return(), () => List.map(keys(), ~f=draw) |> flatten_list),
    );
  };
  let damage = ((key, fault)) =>
    switch (fault) {
    | Empty => HazelDB.kv_save(key, "")
    | Cut =>
      HazelDB.kv_save(
        key,
        HazelDB.kv_get(key) |> Option.value_exn |> String.drop_suffix(_, 1),
      )
    | Wrong(current) when String.is_suffix(key, ~suffix=":_meta") =>
      let prefix = String.drop_suffix(key, 6);
      P.save_meta(
        prefix,
        {
          ...P.load_meta(prefix) |> Option.value_exn,
          current,
        },
      );
    | Wrong(current) when String.equal(key, config) =>
      HazelDB.kv_save(
        config,
        ConfigurationMode.Model.sexp_of_persistent((
          current,
          snd(Lazy.force(edited_config)),
        ))
        |> Sexplib.Sexp.to_string,
      )
    /* Other keys have no integer selection. */
    | Wrong(_)
    | Keep => ()
    };
  let fault = (faults, key) =>
    List.Assoc.find_exn(faults, key, ~equal=String.equal);
  let intact = (faults, key) =>
    switch (fault(faults, key)) {
    | Empty
    | Cut => false
    | Wrong(_)
    | Keep => true
    };

  /* Every listed slide can be opened, with its own text if that survived. */
  let readable = faults =>
    List.iter(
      slides,
      ~f=((prefix, name, text)) => {
        let deck =
          String.equal(prefix, "doc")
            ? Editors.Store.load_documentation(~settings)
            : Editors.Store.load_scratch(~settings);
        let names = ScratchMode.Model.scratchpad_names(deck);
        check(bool, name, true, List.mem(names, name, ~equal=String.equal));
        ignore(List.nth_exn(names, deck.current));
        if (String.equal(prefix, "scratch")) {
          switch (fault(faults, P.meta_key(prefix))) {
          | Keep => check(int, "kept current", 1, deck.current)
          | Wrong(_) => check(int, "first slide", 0, deck.current)
          /* With no roster there is no saved order. */
          | Empty
          | Cut => ()
          };
        };
        if (intact(faults, P.slide_key(prefix, name))) {
          check(string, name, text, read(prefix, name));
        };
      },
    );

  /* Settings survive damage to keys outside their own store. */
  let preferences = faults => {
    let good = intact(faults);
    if (good(Settings.Store.key_string)) {
      check(
        bool,
        "setting",
        true,
        Poly.equal(
          Settings.Store.load().autoprobe_mode,
          Haz3lcore.AutoProbe.All,
        ),
      );
    };
    if (good(ExplainThisModel.Store.key_string)) {
      check(
        bool,
        "feedback",
        true,
        ExplainThisModel.Store.load().specificity_open,
      );
    };
    if (good(config)) {
      let (_, slides) = ConfigurationMode.StoreConfig.load();
      let serialize = slides =>
        ConfigurationMode.StoreConfig.serialize((0, slides));
      check(
        string,
        "configuration",
        serialize(snd(Lazy.force(edited_config))),
        serialize(slides),
      );
    };
  };

  let chat_recovered = () => {
    let deck = Editors.Store.load_scratch(~settings);
    check(
      bool,
      "chat alone identifies the slide",
      true,
      List.mem(
        ScratchMode.Model.scratchpad_names(deck),
        chat_only,
        ~equal=String.equal,
      ),
    );
    let saved = P.load_agent("scratch", chat_only) |> Option.value_exn;
    check(string, "chat without editor", "notes", saved.prompting.dev_notes);
  };

  /* Edits in a lesson, a theorem and a chat survive independently. */
  let edits = faults => {
    let good = intact(faults);
    if (good(only_key)) {
      chat_recovered();
    };
    if (good(chat)) {
      check(
        string,
        "chat",
        "4",
        (P.load_agent("scratch", "A") |> Option.value_exn).prompting.
          dev_notes,
      );
    };
    if (good(Seen.key(Lesson(lesson)))) {
      check(string, "lesson", "5", Seen.load(Lesson(lesson)));
    };
    let exercise = Seen.Exercise(Lazy.force(theorem));
    if (good(Seen.key(exercise))) {
      check(
        bool,
        "theorem",
        true,
        Test_SaveLeft.marked(Seen.load(exercise)),
      );
    };
  };

  /* A damaged selection falls back to a real item. Other selections stay put. */
  let selections = faults => {
    let known = (key, ids, expected, current) => {
      check(
        bool,
        Store.key_to_string(key),
        true,
        List.mem(ids, current, ~equal=Util.Id.equal),
      );
      if (intact(faults, Store.key_to_string(key))) {
        check(
          bool,
          "kept selection",
          true,
          Util.Id.equal(expected, current),
        );
      };
    };
    let lessons = List.map(TutorialSettings.lessons, ~f=l => l.id);
    let exercises = List.map(ExerciseSettings.exercises, ~f=Exercise.id_of);
    known(
      Store.CurrentTutorial,
      lessons,
      List.nth_exn(lessons, lesson),
      TutorialsMode.StoreTutorialKey.load(),
    );
    known(
      Store.CurrentExercise,
      exercises,
      List.nth_exn(exercises, Lazy.force(theorem)),
      ExercisesMode.StoreExerciseKey.load(),
    );
  };

  let survives = faults => {
    readable(faults);
    preferences(faults);
    edits(faults);
    selections(faults);
  };

  /* A fresh browser importing the export sees the same surviving work. */
  let round_trip = faults => {
    let file = Test_ExportAll.export();
    let (index, configs) =
      file.configuration
      |> Sexplib.Sexp.of_string
      |> ConfigurationMode.Model.persistent_of_sexp;
    ignore(List.nth_exn(configs, index));
    HazelDB.kv_clear();
    Test_HazelDB.commit(() => import(file));
    check(
      bool,
      "import completed",
      true,
      Option.is_some(P.load_meta("scratch")),
    );
    survives(faults);
  };

  let holds = faults => {
    seed();
    List.iter(faults, ~f=damage);
    let page = Page.Store.load();
    if (intact(faults, Editors.StoreMode.key_string)) {
      check(
        bool,
        "mode",
        true,
        Poly.equal(
          Editors.Model.mode_of(page.editors),
          Editors.Model.Documentation,
        ),
      );
    };
    survives(faults);
    round_trip(faults);
    HazelDB.kv_clear();
    true;
  };

  let chat_without_roster = () => {
    save_chat(chat_only, "notes");
    HazelDB.kv_save(P.meta_key("scratch"), "(");
    let data = export("scratch");
    HazelDB.kv_clear();
    Test_HazelDB.commit(() => P.import_all("scratch", data));
    chat_recovered();
  };

  let tests =
    QuickAndSlow.law(
      ~quick=1,
      ~count=32,
      ~slow_cases=cases(~whole=true),
      "damaging any subset preserves readable work through export and import",
      cases(~whole=false),
      holds,
    );
};

let damaged_chat_name = () => {
  Law.save_chat(Law.chat_only, "notes");
  P.save_meta(
    "scratch",
    {
      current: 0,
      names: [Law.chat_only ++ ":agent"],
    },
  );
  reported(P.meta_key("scratch"), () => Law.chat_recovered());
  let data = export("scratch");
  HazelDB.kv_clear();
  Test_HazelDB.commit(() => P.import_all("scratch", data));
  Law.chat_recovered();
};

let conflicting_names = () =>
  Test_HazelDB.with_transactions((~flush, ~get as _) => {
    let file = Test_LivePage.small_export(Off);
    let (_, slides) =
      file.scratch
      |> Sexplib.Sexp.of_string
      |> ScratchMode.Model.persistent_of_sexp;
    let slide = List.hd_exn(slides);
    save("scratch", 0, [("keep", "1")]);
    flush();
    let before = HazelDB.cache^;
    List.iter(
      [["A", "A"], ["_meta"], ["A", "A:agent"], ["keep:agent"]],
      ~f=names => {
        let slides =
          List.map(names, ~f=name =>
            {
              ...slide,
              name,
            }
          );
        let scratch =
          ScratchMode.Model.sexp_of_persistent((0, slides))
          |> Sexplib.Sexp.to_string;
        reported("scratch", () =>
          import({
            ...file,
            scratch,
          })
        );
        reported("doc", () =>
          import({
            ...file,
            documentation: scratch,
          })
        );
        reported("scratch", () => P.import_all("scratch", scratch));
        flush();
        check(
          bool,
          "no partial cache writes",
          true,
          phys_equal(before, HazelDB.cache^),
        );
      },
    );
    Test_HazelDB.reload(flush);
    check(
      bool,
      "no partial database writes",
      true,
      Util.Maps.StringMap.equal(String.equal, before, HazelDB.cache^),
    );
  });

let log_transactions = () =>
  Test_HazelDB.with_transactions((~flush, ~get as _) => {
    let store = entries => Log.import(serialize_log(entries));
    let old: Log.Entry.s = [(5., Globals(Undo))];
    let actions: Log.Entry.s = [
      (2., Globals(Undo)),
      (10., Globals(Redo)),
      (10., Globals(Undo)),
    ];
    store(old);
    flush();
    store(actions);
    let ((), said) = with_alerts(() => flush(~fail_at=2, ()));
    stored_actions(~flush, old);
    check(int, "failed replacement reported once", 1, List.length(said));
    store(old);
    store(actions);
    let next: Log.Entry.t = (1., Globals(Redo));
    let editors = Test_SaveLeft.open_in(Scratch).current.editors;
    Log.Entry.save(~editors, next);
    Log.Entry.save(~editors, next);
    stored_actions(~flush, actions @ [next, next]);
  });

let failed_slide = (~fail_open, ()) =>
  Test_HazelDB.with_transactions((~flush, ~get) => {
    open Test_SaveLeft;
    save("scratch", 0, [("A", "1"), ("B", "2")]);
    let page = open_in(Scratch);
    flush();
    let key = P.slide_key("scratch", "A");
    let old = get(key);
    let left = run_all(page, [paste, slide(1)]);
    check(int, "now on B", 1, scratchpads(left).current);
    let edited = HazelDB.kv_get(key);
    check(bool, "edited A", true, marked(read("scratch", "A")));
    flush(~fail_open, ~fail_at=fail_open ? 0 : 1, ());
    check(option(string), "disk still has old A", old, get(key));
    check(
      bool,
      "no save pending",
      true,
      Util.Maps.StringMap.is_empty(HazelDB.pending^),
    );
    HazelDB.kv_journal(() => Page.Store.save(left.current));
    Test_HazelDB.reload(flush);
    check(option(string), "replayed A committed", edited, get(key));
    check(bool, "can reopen edited A", true, marked(read("scratch", "A")));
  });

/* Exercise the page, including the gap between commit and delivery of
   the completion action. Leave in both intervals, then cold-start. */
let page_import = (during, expected, ()) =>
  Test_HazelDB.with_transactions((~flush, ~get) => {
    open Test_SaveLeft;
    let file = Test_LivePage.small_export(Off);
    save("scratch", 0, [("A", "1")]);
    Editors.StoreMode.save(Scratch);
    let page = ref(Logged.Model.load());
    let scheduled = ref([]);
    let send = action =>
      page :=
        Logged.Update.update(
          ~import_log=Log.import,
          ~get_log_and=Log.get_and,
          ~schedule_action=a => scheduled := [a, ...scheduled^],
          action,
          page^,
        ).
          model;
    let leave = () =>
      HazelDB.kv_journal(() => Page.Store.save(page^.current.current));
    let names = page =>
      ScratchMode.Model.scratchpad_names(scratchpads(page));
    let key = P.slide_key("scratch", "empty");
    send(paste);
    flush();
    let (log, actions) = mixed_log();
    let start: Page.Update.t =
      Globals(FinishImportAll(Some(log_file(file, log))));
    let ((), said) = with_alerts(() => send(start));
    check(list(string), "no notices before commit", [], said);
    check(list(string), "still on A", ["A"], names(page^.current));
    check(option(string), "no preview", None, HazelDB.kv_get(key));
    leave();
    switch (during) {
    | `Commit =>
      reported("Left out 1 entry", () => stored_actions(~flush, actions))
    | `Reset =>
      HazelDB.clear_all();
      flush();
    | `Again
    | `Edit =>
      if (Poly.equal(during, `Again)) {
        reported("still being saved", () => send(start));
      } else {
        send(paste);
      };
      send(Save);
      check(int, "input paused", 1, Test_Undo.undo_len(page^.current));
      reported("Could not save", () => flush(~fail_open=true, ()));
    };
    leave();
    check(int, "one reply", 1, List.length(scheduled^));
    List.iter(scheduled^, ~f=send);
    check(list(string), "open", expected, names(page^.current));
    switch (during) {
    | `Reset =>
      check(list(string), "empty cache", [], HazelDB.kv_keys());
      check(
        option(string),
        "empty database",
        None,
        get(P.meta_key("scratch")),
      );
    | `Edit
    | `Again
    | `Commit =>
      if (!Poly.equal(during, `Commit)) {
        send(Save);
        flush();
      };
      Test_HazelDB.reload(flush);
      check(
        list(string),
        "reloaded",
        expected,
        names(History.Model.load()),
      );
      if (!Poly.equal(during, `Commit)) {
        check(bool, "previous edit", true, marked(read("scratch", "A")));
        check(option(string), "no refused editor", None, get(key));
      };
    };
  });

/* Let the assistant's second send phase fire while a file is being
   imported. Only the original page should ever receive that callback. */
let pending_reply = () =>
  Test_HazelDB.with_transactions((~flush, ~get as _) => {
    let file = Test_LivePage.export(Off);
    save("scratch", 0, [("A", "1")]);
    Editors.StoreMode.save(Scratch);
    let page = ref(Logged.Model.load());
    let scheduled = ref([]);
    let send = action =>
      page :=
        Logged.Update.update(
          ~import_log=Log.import,
          ~get_log_and=Log.get_and,
          ~schedule_action=a => scheduled := [a, ...scheduled^],
          action,
          page^,
        ).
          model;
    let chat = Test_SaveLeft.conversation(page^.current).chat_system.current;
    let fire = ref(() => fail("no send scheduled"));
    let previous = Agent.Update.defer_dispatch_send^;
    Fun.protect(
      () => {
        Agent.Update.defer_dispatch_send := (callback => fire := callback);
        send(
          Editors(
            Scratch(
              AgentAction(
                SendMessage(Message.Utils.mk_user_message("hello"), chat),
              ),
            ),
          ),
        );
      },
      ~finally=() => Agent.Update.defer_dispatch_send := previous,
    );
    flush();
    let dispatch: Page.Update.t =
      Editors(Scratch(AgentAction(DispatchSend(chat))));
    let check_queue = expected => {
      check(
        list(string),
        "scheduled replies",
        List.map(expected, ~f=Page.Update.show),
        List.map(scheduled^, ~f=Page.Update.show),
      );
      scheduled := [];
    };
    /* The reader can schedule FinishImport just before the assistant
       answers, with neither action applied yet. A reply already sent to
       the event loop would run on the reset page. */
    send(Globals(Log(InitImport(Js_of_ocaml.Js.Unsafe.obj([||])))));
    fire^();
    check_queue([]);
    reported("action log", () =>
      send(Globals(Log(FinishImport(Some("{")))))
    );
    check_queue([dispatch]);
    send(Globals(SetMetaDown(true)));
    send(Globals(InitImportAll(Js_of_ocaml.Js.Unsafe.obj([||]))));
    let held = page^.current.current.globals.live.meta_down;
    fire^();
    check_queue([]);
    reported("export file", () =>
      send(Globals(FinishImportAll(Some("{"))))
    );
    check_queue([dispatch]);
    check(bool, "released Meta on entering the inert page", false, held);
    check(
      bool,
      "still released after rejection without a keyup",
      false,
      page^.current.current.globals.live.meta_down,
    );
    let start = Globals.Update.FinishImportAll(Some(file));
    let finish = ok => {
      check_queue([ImportFinished(ok)]);
      send(ImportFinished(ok));
    };
    send(Globals(SetMetaDown(true)));
    send(Globals(start));
    send(Globals(SetMetaDown(false)));
    let metrics =
      FontMetrics.{
        row_height: 23.,
        col_width: 13.,
      };
    send(Globals(SetFontMetrics(metrics)));
    send(dispatch);
    let worker_result: CellEditor.Update.t =
      ResultAction(Answer(1, UpdateResult(ResultFail(Timeout))));
    let mode_replies: list(Page.Update.t) = [
      Globals(SetAgentGlobals(SetAvailableLLMs([]))),
      Editors(Scratch(CellAction(worker_result))),
      Editors(Tutorial(Tutorial(Editor(YourImpl, worker_result)))),
      Editors(Exercises(Exercise(Editor(YourImpl, worker_result)))),
      Editors(Exercises(Derivation(Editor(Setup, worker_result)))),
      Editors(Exercises(TheoremExercise(Theorem(worker_result)))),
      Editors(Configuration(CellAction(worker_result))),
      Editors(Scratch(DrvAction(Editor(Setup, worker_result)))),
      Editors(Tutorial(Tutorial(RefreshStatics))),
    ];
    List.iter(mode_replies, ~f=send);
    check_queue([]);
    reported("Could not save", () => flush(~fail_open=true, ()));
    finish(false);
    check(
      bool,
      "font measurements survive import failure",
      true,
      FontMetrics.equal(
        metrics,
        page^.current.current.globals.live.font_metrics,
      ),
    );
    let expected_replies = List.rev([dispatch, ...mode_replies]);
    check(
      pair(bool, int),
      "released modifier and delivered replies",
      (false, List.length(expected_replies)),
      (
        page^.current.current.globals.live.meta_down,
        List.length(scheduled^),
      ),
    );
    check_queue(expected_replies);
    send(Globals(start));
    fire^();
    flush();
    finish(true);
    fire^();
    check_queue([]);
    /* An accepted replay log resets the page too: hold replies while
       reading it, discard them on commit, and retire late callbacks. */
    let chat_replay =
      Test_SaveLeft.conversation(page^.current).chat_system.current;
    let fire_replay = ref(() => fail("no replay send scheduled"));
    Fun.protect(
      () => {
        Agent.Update.defer_dispatch_send :=
          (callback => fire_replay := callback);
        send(
          Editors(
            Scratch(
              AgentAction(
                SendMessage(
                  Message.Utils.mk_user_message("hello"),
                  chat_replay,
                ),
              ),
            ),
          ),
        );
      },
      ~finally=() => Agent.Update.defer_dispatch_send := previous,
    );
    send(Globals(Log(InitImport(Js_of_ocaml.Js.Unsafe.obj([||])))));
    fire_replay^();
    send(Globals(SetAgentGlobals(SetAvailableLLMs([]))));
    check_queue([]);
    send(
      Globals(
        Log(
          FinishImport(
            Some(log_file(Test_LivePage.small_export(Off), "()")),
          ),
        ),
      ),
    );
    fire_replay^();
    check_queue([]);
  });

let blocked_open = () =>
  Test_HazelDB.with_transactions((~flush, ~get) => {
    open Js_of_ocaml;
    let file = Test_LivePage.export(Off);
    save("scratch", 0, [("A", "1")]);
    Editors.StoreMode.save(Scratch);
    let page = Logged.Model.load();
    flush();
    let scheduled = ref([]);
    let send = action =>
      Logged.Update.update(
        ~import_log=Log.import,
        ~get_log_and=Log.get_and,
        ~schedule_action=a => scheduled := [a, ...scheduled^],
        action,
        page,
      ).
        model;
    let expire = ref(() => fail("no open deadline"));
    let arm = (callback, _) => {
      expire := (() => Js.Unsafe.fun_call(callback, [||]));
      1;
    };
    FakePage.with_props(
      FakePage.window,
      [
        ("setTimeout", Js.Unsafe.inject(Js.wrap_callback(arm))),
        ("clearTimeout", Js.Unsafe.inject(Js.wrap_callback(_ => ()))),
      ],
      () => {
        ignore(send(Globals(FinishImportAll(Some(file)))));
        check(
          bool,
          "saving",
          true,
          Poly.equal(Page.Store.phase^, Page.Store.Saving),
        );
        reported("Could not save", () => expire^());
      },
    );
    /* A successful open after the deadline cannot write the file. */
    flush();
    check(
      list(string),
      "only one refusal",
      [Page.Update.show(ImportFinished(false))],
      List.map(scheduled^, ~f=Page.Update.show),
    );
    List.iter(scheduled^, ~f=action => ignore(send(action)));
    check(
      bool,
      "input restored",
      true,
      Poly.equal(Page.Store.phase^, Page.Store.Idle),
    );
    check(
      option(string),
      "no late write",
      None,
      get(P.slide_key("scratch", "empty")),
    );
  });

let failed_file = () =>
  Test_HazelDB.with_transactions((~flush, ~get) => {
    let file = Test_LivePage.small_export(Off);
    let key = Settings.Store.key_string;
    Settings.Store.save({
      ...Settings.Model.init,
      autoprobe_mode: All,
    });
    let old: Log.Entry.s = [(5., Globals(Undo))];
    Log.import(serialize_log(old));
    flush();
    let before = get(key);
    check(
      bool,
      "distinct settings",
      true,
      !Option.equal(String.equal, before, Some(file.settings)),
    );
    import(~import_log=Log.import, file);
    HazelDB.kv_journal(() => ());
    reported("Could not save", () => flush(~fail_at=2, ()));
    check(option(string), "same cache", before, HazelDB.kv_get(key));
    check(option(string), "kept settings", before, get(key));
    HazelDB.kv_journal(() => ());
    Test_HazelDB.reload(flush);
    check(option(string), "rejected settings stay out", before, get(key));
    check(
      option(string),
      "no imported deck",
      None,
      get(P.meta_key("scratch")),
    );
    stored_actions(~flush, old);
    import(~import_log=Log.import, file);
    flush();
    check(
      option(string),
      "second import saved",
      Some(file.settings),
      get(key),
    );
    stored_actions(~flush, []);
  });

let replay_copies = () =>
  Test_HazelDB.with_transactions((~flush, ~get) => {
    let key = "recovery:" ++ HazelDB.digest("(") ++ ":scratch:A";
    let other = "recovery:2:scratch:A";
    let pending = "recovery:3:scratch:A";
    HazelDB.kv_save(other, "another tab");
    flush();
    Test_HazelDB.fresh();
    HazelDB.kv_save("scratch:A", "(");
    ignore(reported("scratch:A", () => P.load_slide_kind("scratch", "A")));
    HazelDB.kv_save("scratch:A", "live");
    HazelDB.kv_save("scratch:B", "more");
    flush();
    Store.clear_live();
    reported("replay", () => flush(~fail_at=2, ()));
    check(
      option(string),
      "failed reset rolled back",
      Some("live"),
      get("scratch:A"),
    );
    check(option(string), "copy after failed reset", Some("("), get(key));
    HazelDB.kv_journal(() => HazelDB.kv_save(pending, "pending"));
    Store.clear_live();
    Store.clear_live();
    flush();
    check(option(string), "only live data cleared", None, get("scratch:A"));
    check(option(string), "cached copy", Some("("), get(key));
    check(
      option(string),
      "uncached copy",
      Some("another tab"),
      get(other),
    );
    HazelDB.recover_journal();
    flush();
    check(option(string), "journaled copy", Some("pending"), get(pending));
  });

let rejected_position = () => {
  let file = Test_LivePage.small_export(Off);
  let (_, slides) =
    file.scratch
    |> Sexplib.Sexp.of_string
    |> ScratchMode.Model.persistent_of_sexp;
  let scratch =
    ScratchMode.Model.sexp_of_persistent((1, slides))
    |> Sexplib.Sexp.to_string;
  let ((), said) =
    with_alerts(() =>
      import({
        ...file,
        scratch,
        tutorial: "(",
      })
    );
  check(
    list(string),
    "just the rejection",
    ["Could not read tutorial. Nothing imported."],
    said,
  );
  Test_HazelDB.with_transactions((~flush, ~get as _) => {
    let ((), said) =
      with_alerts(() => {
        import({
          ...file,
          scratch,
        });
        flush(~fail_at=1, ());
      });
    check(
      list(string),
      "no announcements on abort",
      ["Could not save the import. Nothing imported."],
      said,
    );
  });
};

let empty_chats = () => {
  let p = Agent.Persistent.persist(Agent.Utils.init());
  let empty =
    ChatSystem.Utils.delete_chat(p.chat_system.current, p.chat_system);
  let restored =
    reported("chat", () =>
      Agent.Persistent.unpersist({
        ...p,
        prompting: {
          ...p.prompting,
          system_prompt: "custom prompt",
          dev_notes: "custom notes",
        },
        chat_system: empty,
      })
    );
  let chats = restored.chat_system;
  let messages =
    ChatSystem.Utils.find_chat(chats.current, chats) |> Chat.Utils.linearize;
  check(
    list(string),
    "prompt and notes",
    ["custom prompt", "custom notes"],
    List.map(messages, ~f=m => m.content),
  );
};

let stale_tab = () =>
  Test_HazelDB.with_transactions((~flush, ~get as _) => {
    let recover = data => {
      HazelDB.kv_save("scratch:A", data);
      ignore(P.load_slide_kind("scratch", "A"));
      flush();
    };
    recover("(");
    Test_HazelDB.reset_memory();
    recover("(cut");
    HazelDB.kv_save("scratch:A", "replacement");
    flush();
    Test_HazelDB.reload(flush);
    List.iter(["(", "(cut"], ~f=data =>
      check(bool, "kept " ++ data, true, stored_value(String.equal(data)))
    );
  });

let row = (~speed=`Quick, name, f) =>
  test_case(name, speed, TestStore.with_clean_store(f));
let tests = (
  "Saved work",
  [
    row("stale tabs preserve both damaged originals", stale_tab),
    row("tag each build and assignment run once", log_sections),
    row(
      "pre-section rows do not poison exported logs",
      log_ignores_legacy_rows,
    ),
    row("log feedback follows committed appends and clears", log_feedback),
    row("clearing starts a new run on the current exercise", log_clear),
    row(
      ~speed=`Slow,
      "change builds on one slide, abort and retry",
      log_build_change,
    ),
    row(
      "an aborted log import keeps the old log and a new import replaces it",
      log_transactions,
    ),
    row(
      "Import All stores exactly the readable actions",
      page_import(`Commit, ["empty"]),
    ),
    row("replay never deletes recovery data", replay_copies),
    row("import releases input and scheduled replies", pending_reply),
    row("a blocked import expires before a late open", blocked_open),
    row("a failed file write commits neither work nor log", failed_file),
    row(
      "off-screen slide survives a failed database open",
      failed_slide(~fail_open=true),
    ),
    row(
      "off-screen slide survives an aborted save",
      failed_slide(~fail_open=false),
    ),
    row(
      "input and autosave during a failed import",
      page_import(`Edit, ["A"]),
    ),
    row(
      "a second import cannot save the first file",
      page_import(`Again, ["A"]),
    ),
    row("reset during import wins", page_import(`Reset, ["A"])),
    row("a damaged roster cannot claim a chat key", damaged_chat_name),
    row("conflicting slide keys reject the entire file", conflicting_names),
    row("a rejected file makes no selection announcement", rejected_position),
    row("an empty chat map gets a usable selection", empty_chats),
    row(
      "a chat alone recovers its slide through import",
      Law.chat_without_roster,
    ),
    row("#3935 damaged tutorial leaves every key alone", damaged_import),
    row("#3936 open B beside a truncated A", () => {
      truncated();
      open_b();
    }),
    row("#3936 export B beside a truncated A", () => {
      truncated();
      reimport();
    }),
    row("#3937 recover current slide", bad_index),
    row(~speed=`Slow, "#3938 empty configuration", empty_config),
    row("#3940 retired lesson", retired_lesson),
    row("rejected files preserve live edits and history", invalid_file),
    row("autosave preserves each damaged original", kept_originals),
    row("the assistant opens an available chat", chat_selection),
    row("invalid logs leave saved work and the log intact", rejected_log),
    row(
      "#3879 importing another file changes nothing",
      import_of_another_file_changes_nothing,
    ),
    row(
      "#3880 cancelling keeps the last Documentation slide",
      last_slide_stays_without_a_new_name,
    ),
    row("damaged settings leave no copy of an API key", private_settings),
    row("damaged preferences quietly use defaults", quiet_defaults),
    row("import keeps actions around an unreadable entry", import_mixed_log),
    row(
      "import drops empty sections, merges adjacent ones, and tags Configuration",
      log_merge_and_config_sections,
    ),
    row(
      ~speed=`Slow,
      "replay keeps actions around an unreadable entry",
      replay_mixed_log,
    ),
  ]
  @ Law.tests,
);
