open Alcotest;
open Web;

/* Export All / Import All must carry every slide the app shows: the
   Configuration slides, and the Documentation derivation slides even when
   Documentation mode has never been opened (no slide meta stored yet). */

let settings = Language.CoreSettings.on;

let export = () =>
  Export.mk_all(~core_settings=settings, ~instructor_mode=false, ~log="");

/* Building a lesson from its source is what takes the time of an export, of an
   import and of loading Tutorial, which do it for each lesson. An export builds
   none that is saved, so this saves all [but] some, with no programs... */
let leave_out_lessons = (~but=[], ()) =>
  List.iter(TutorialSettings.lessons, ~f=lesson =>
    if (!List.mem(but, lesson.id, ~equal=Haz3lcore.Id.equal)) {
      HazelDB.kv_save(
        Store.key_to_string(Tutorial(lesson.id)),
        Sexplib.Sexp.to_string(TutorialMode.Model.sexp_of_persistent([])),
      );
    }
  );

let exported_lessons = (all: Export.all): TutorialsMode.Store.exercise_export =>
  all.tutorial
  |> Sexplib.Sexp.of_string
  |> TutorialsMode.Store.exercise_export_of_sexp;

/* ... and this imports only what has programs. */
let import = (all: Export.all) => {
  let lessons = exported_lessons(all);
  let all = {
    ...all,
    tutorial:
      {
        ...lessons,
        exercise_data:
          List.filter(lessons.exercise_data, ~f=((_, programs)) =>
            !List.is_empty(programs)
          ),
      }
      |> TutorialsMode.Store.sexp_of_exercise_export
      |> Sexplib.Sexp.to_string,
  };
  Export.import_all(
    ~import_log=_ => (),
    all |> Export.to_json |> Yojson.Safe.to_string,
    ~exercise_specs=ExerciseSettings.exercises,
    ~tutorial_lessons=TutorialSettings.lessons,
  );
};

let doc_names = (documentation: string): list(string) => {
  let (_, slides) =
    documentation
    |> Sexplib.Sexp.of_string
    |> ScratchMode.Model.persistent_of_sexp;
  List.map(~f=(sp: ScratchMode.Scratchpad.persistent) => sp.name, slides);
};

let derivation_doc_slides_exported = () => {
  HazelDB.kv_clear();
  leave_out_lessons();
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
  leave_out_lessons();
  let all = export();
  HazelDB.kv_clear();
  import(all);
  /* Read the imported names directly: loading the current (code) slide
     builds an editor we throw away. Missing metadata must fail the test
     instead of silently supplying the default names. */
  let meta = ScratchMode.Persist.load_meta("doc") |> Option.value_exn;
  let names = Init.documentation_drv_slide_names();
  List.iter(names, ~f=drv =>
    check(
      bool,
      drv ++ " is imported",
      true,
      List.mem(meta.names, drv, ~equal=String.equal),
    )
  );
  if (!QuickAndSlow.is_quick_run) {
    let doc = Editors.Store.load_documentation(~settings);
    let opened =
      List.map(doc.scratchpads, ~f=(s: ScratchMode.Scratchpad.t) => s.name);
    List.iter(names, ~f=name =>
      check(
        bool,
        name ++ " is listed",
        true,
        List.mem(opened, name, ~equal=String.equal),
      )
    );
  };
  /* An untouched slide has no stored kind. Open one from its imported
     name to check that it comes back as a derivation, all five in full. */
  List.iter(
    QuickAndSlow.is_quick_run ? List.take(names, 1) : names,
    ~f=drv => {
      let slide = ScratchMode.Persist.load_scratchpad(~settings, "doc", drv);
      check(string, "imported name", drv, slide.name);
      switch (slide.kind) {
      | Drv(_) => ()
      | Code(_) => fail(drv ++ " became a code slide")
      };
    },
  );
};

/* The program that Tutorial shows for a lesson, which is made of what
   TutorialsMode loads from the store. */
let lesson_code = (lesson: TutorialText.lesson): string => {
  let programs =
    List.Assoc.find_exn(
      TutorialsMode.Store.load().exercise_data,
      lesson.id,
      ~equal=Haz3lcore.Id.equal,
    );
  let model =
    TutorialMode.Model.unpersist(
      ~settings,
      ~instructor_mode=false,
      programs,
      Lazy.force(lesson.spec),
    );
  Haz3lcore.MarkerParse.to_text(model.editors.your_impl.state.zipper);
};

/* Tutorial mode is never entered before the export, so the store alone
   carries the work, and untouched lessons come from their sources: [every]
   other lesson, or one. */
let tutorial_work_round_trips = (~every, ()) => {
  HazelDB.kv_clear();
  let work = "let saved_work = 1 in saved_work";
  let lesson = List.nth_exn(TutorialSettings.lessons, 1);
  let untouched = List.nth_exn(TutorialSettings.lessons, 2);
  if (!every) {
    leave_out_lessons(~but=[lesson.id, untouched.id], ());
  };
  TutorialMode.Model.unpersist(
    ~settings,
    ~instructor_mode=false,
    [(Tutorial.YourImpl, Haz3lcore.PersistentZipper.of_text(work))],
    Lazy.force(lesson.spec),
  )
  |> TutorialsMode.Store.save_exercise;
  TutorialsMode.StoreTutorialKey.save(lesson.id);
  let all = export();
  check(
    int,
    "lessons exported with their programs",
    every ? List.length(TutorialSettings.lessons) : 2,
    List.count(exported_lessons(all).exercise_data, ~f=((_, programs)) =>
      !List.is_empty(programs)
    ),
  );
  HazelDB.kv_clear();
  import(all);
  check(
    string,
    "the current lesson",
    Haz3lcore.Id.to_string(lesson.id),
    Haz3lcore.Id.to_string(TutorialsMode.Store.load().cur_exercise),
  );
  check(string, "the saved work", work, lesson_code(lesson));
  check(
    string,
    "an untouched lesson's own program",
    Haz3lcore.MarkerParse.to_text(Lazy.force(untouched.spec).your_impl),
    lesson_code(untouched),
  );
};

/* Saved hidden tests stay in the store in either mode, but only an
   instructor's export holds them. */
let hidden_tests_are_exported_to_instructors_only = () => {
  HazelDB.kv_clear();
  let lesson = List.nth_exn(TutorialSettings.lessons, 1);
  leave_out_lessons(~but=[lesson.id], ());
  TutorialMode.Model.unpersist(
    ~settings,
    ~instructor_mode=true,
    [
      (
        Tutorial.HiddenTests,
        Haz3lcore.PersistentZipper.of_text("test 1 == 1 end"),
      ),
    ],
    Lazy.force(lesson.spec),
  )
  |> TutorialsMode.Store.save_exercise;
  let lessons_with_tests = (~instructor_mode) =>
    TutorialsMode.Store.export(~settings, ~instructor_mode)
    |> Sexplib.Sexp.of_string
    |> TutorialsMode.Store.exercise_export_of_sexp
    |> (data => data.exercise_data)
    |> List.filter_map(~f=((id, programs)) =>
         List.exists(programs, ~f=((pos, _)) =>
           switch (pos) {
           | Tutorial.HiddenTests => true
           | YourImpl => false
           }
         )
           ? Some(Haz3lcore.Id.to_string(id)) : None
       );
  check(
    list(string),
    "a student's export",
    [],
    lessons_with_tests(~instructor_mode=false),
  );
  check(
    list(string),
    "an instructor's export",
    [Haz3lcore.Id.to_string(lesson.id)],
    lessons_with_tests(~instructor_mode=true),
  );
  HazelDB.kv_clear();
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
  /* A short program of the slide's kind of text: the whole built-in slide
     takes seconds to parse, and what is exported is the stored text. */
  let edited = "# my shortcuts \nlet my_shortcuts =\n  ^^probe(1)\nin my_shortcuts";
  let stored = (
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
  );
  /* Import and export work on persistent data. Only the full run also
     opens both editors, including the large default Colors slide. */
  QuickAndSlow.is_quick_run
    ? stored : CM.Model.persist(CM.Model.unpersist(~settings, stored));
};

let configuration_round_trips = () => {
  HazelDB.kv_clear();
  leave_out_lessons();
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
  leave_out_lessons();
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

/* The page save, all store writes and log import must wait for both versions. */
let incompatible_import =
  TestStore.with_clean_store(() => {
    let all = Test_LivePage.small_export(Off);
    let inner =
      Sexplib.Sexp.of_string(all.exercise)
      |> ExportFormat.read_sexp(Fn.id)
      |> Sexplib.Sexp.to_string;
    let old =
      switch (Export.to_json(all)) {
      | `Assoc(fields) =>
        `Assoc(List.Assoc.remove(fields, "format", ~equal=String.equal))
      /* Only a JSON object can carry a format field. */
      | _ => fail("expected an object")
      };
    /* Both envelopes are current, but a student's editor is not. */
    let incompatible_editor = {
      module P = Haz3lcore.PersistentZipper;
      let saved = P.of_text("1");
      let id = ExercisesMode.StoreExerciseKey.load();
      let entry =
        ExercisesMode.Model.PCode({
          editors: [
            (
              YourImpl,
              {
                ...saved,
                format: P.current_format - 1,
              },
            ),
          ],
          title: None,
          hidden_bugs: None,
          prompt: None,
          point_distribution: None,
          required: None,
          module_name: None,
          syntax_tests: None,
          hidden_test_hints: None,
        });
      ExercisesMode.Store.write_export({
        cur_exercise: id,
        exercise_data: [(id, entry)],
      });
    };
    let files = [
      old,
      Export.to_json({
        ...all,
        exercise: incompatible_editor,
      }),
      Export.to_json({
        ...all,
        format: 0,
      }),
      Export.to_json({
        ...all,
        settings: "((format 0))",
      }),
      Export.to_json({
        ...all,
        exercise: inner,
      }),
      Export.to_json({
        ...all,
        exercise: "((format 0)(data " ++ inner ++ "))",
      }),
    ];
    List.iter(
      files,
      ~f=file => {
        let called = ref(false);
        let import = () =>
          Export.import_all(
            ~before=() => called := true,
            ~import_log=_ => called := true,
            Yojson.Safe.to_string(file),
            ~exercise_specs=ExerciseSettings.exercises,
            ~tutorial_lessons=TutorialSettings.lessons,
          );
        check_raises("old format", ExportFormat.Refused, import);
        check(bool, "page and log unchanged", false, called^);
        check(
          option(string),
          "settings untouched",
          None,
          HazelDB.kv_get(Store.key_to_string(Settings)),
        );
      },
    );
  });
/* Both import buttons check the envelope before reading any mode. */
let reject_old_exports = () => {
  let all: Export.all = {
    format: Haz3lcore.PersistentZipper.current_format,
    settings: "",
    explainThisModel: "",
    scratch: "",
    tutorial: "",
    exercise: "",
    documentation: "",
    configuration: "",
    log: "present",
  };
  let read = json => Export.import_just_log(Yojson.Safe.to_string(json));
  check(string, "current", "present", read(Export.to_json(all)));
  let reject = json =>
    switch (read(json)) {
    | _ => fail("accepted incompatible export")
    | exception ExportFormat.Refused => ()
    };
  reject(
    Export.to_json({
      ...all,
      format: all.format - 1,
    }),
  );
  switch (Export.to_json(all)) {
  | `Assoc(fields) =>
    List.iter(["format", "configuration"], ~f=key =>
      reject(
        `Assoc(List.filter(fields, ~f=((k, _)) => !String.equal(k, key))),
      )
    )
  | _ => fail("expected an object")
  };
};

/* Usable backup text does not authorize recovery across a format change. */
let reject_old_editors = () => {
  module P = Haz3lcore.PersistentZipper;
  let saved = P.of_text("1");
  let roundtrip = editor => P.t_of_sexp(P.sexp_of_t(editor));
  check(string, "current editor", "1", roundtrip(saved).backup_text);
  let rejected = (format, decode) =>
    switch (
      decode({
        ...saved,
        format,
      })
    ) {
    | _ => failf("accepted an editor in format %d", format)
    | exception (P.Unsupported_format(msg)) =>
      check(bool, "diagnostic", true, String.length(msg) > 0)
    };
  /* Format 2 had probes without folds and sizes. Read as the present ones,
     they would lose their drawer and their view. */
  List.iter(
    [2, P.current_format + 1],
    ~f=format => {
      rejected(format, editor => P.unpersist(editor, ~root=Exp));
      rejected(format, roundtrip);
      rejected(format, editor => P.t_of_yojson(P.yojson_of_t(editor)));
    },
  );
};

/* Share sets `name` only together with `share`. A derivation slide has no
   text to share, so it removes both: a previously shared slide's link must
   not survive Share on this one. */
let share_params_need_text = () => {
  HazelDB.kv_clear();
  /* One slide of each kind. */
  let drv_names = Init.documentation_drv_slide_names();
  let (drv_slides, code_slides) =
    Editors.Store.load_documentation(~settings).scratchpads
    |> List.partition_tf(~f=(sp: ScratchMode.Scratchpad.t) =>
         List.mem(drv_names, sp.name, ~equal=String.equal)
       );
  let load = (slides: list(ScratchMode.Scratchpad.t)) =>
    ScratchMode.Persist.load_scratchpad(
      ~settings,
      "doc",
      List.hd_exn(slides).name,
    );
  let is_drv = (sp: ScratchMode.Scratchpad.t) =>
    switch (sp.kind) {
    | Drv(_) => true
    | Code(_) => false
    };
  let drv_slide = load(drv_slides);
  check(bool, "a derivation slide", true, is_drv(drv_slide));
  let drv = ScratchMode.Update.share_params(drv_slide);
  check(
    list(pair(string, option(string))),
    "derivation slide removes both",
    [("name", None), ("share", None)],
    drv,
  );
  let code_slide = load(code_slides);
  check(bool, "a code slide", false, is_drv(code_slide));
  let code = ScratchMode.Update.share_params(code_slide);
  check(
    list(pair(string, bool)),
    "code slide sets both",
    [("name", true), ("share", true)],
    List.map(~f=((k, v)) => (k, Option.is_some(v)), code),
  );
};

let with_query = (query, f) => {
  open Js_of_ocaml;
  let href = Js.string("https://hazel.org/?" ++ query);
  FakePage.with_props(
    Js.Unsafe.get(FakePage.window, "location"),
    [("href", Js.Unsafe.inject(href))],
    f,
  );
};

let follow_share = (pad: ScratchMode.Scratchpad.t, model) => {
  let query =
    ScratchMode.Update.share_params(pad)
    |> List.filter_map(~f=((k, v)) =>
         Option.map(v, ~f=value => (k, value))
       )
    |> Js_of_ocaml.Url.encode_arguments;
  with_query(
    query,
    () => {
      let (name, text) = ScratchMode.read_share() |> Option.value_exn;
      ScratchMode.add_shared(~settings, ~name, ~text, model);
    },
  );
};

let code_pad = (name, zipper) => {
  open Haz3lcore;
  let editor = CellEditor.Model.mk(Editor.Model.mk(zipper, ~root=Exp));
  ScratchMode.Scratchpad.mk_code(~name, ~editor, ());
};

let pad_text = (pad: ScratchMode.Scratchpad.t) =>
  switch (pad.kind) {
  | Code({ editor, _ }) => CellEditor.Model.to_string(editor)
  | Drv(_) => fail("expected code")
  };

let share_roundtrip = {
  let typed = QuickAndSlow.aim("texts typed after a fast parse refusal");
  QuickAndSlow.law(
    ~aims=[typed],
    ~quick=5,
    ~count=200,
    ~slow_cases=
      QCheck.pair(Test_MenhirFuzz.arb_fuzzed_full(), QCheck.int_bound(3)),
    "a share link keeps all the text and reopens its scratchpad",
    QCheck.pair(Test_MenhirFuzz.arb_fuzzed, QCheck.int_bound(3)),
    (((text, choices), lines)) => {
      open Haz3lcore;
      let text =
        QCheck_Util.fuzz_whitespace(choices, text)
        ++ String.make(lines, '\n');
      let zipper =
        switch (FastParse.of_text(~root=Exp, text)) {
        | Some(seg) => Zipper.unzip(seg)
        | None =>
          QuickAndSlow.reach(typed);
          MarkerParse.of_text(~root=Exp, text) |> Option.value_exn;
        };
      let pad = code_pad("Mine", zipper);
      let empty: ScratchMode.Model.t = {
        current: 0,
        scratchpads: [],
      };
      let opened = follow_share(pad, empty);
      check(
        string,
        "shared text",
        pad_text(pad),
        pad_text(List.nth_exn(opened.scratchpads, opened.current)),
      );
      let own =
        follow_share(
          pad,
          {
            ...empty,
            scratchpads: [pad],
          },
        );
      check(
        list(string),
        "no copy",
        ["Mine"],
        ScratchMode.Model.scratchpad_names(own),
      );
      true;
    },
  );
};

let truncated_share = () =>
  with_query("name=Bad&share=100%25", () =>
    check(
      option(pair(string, string)),
      "invalid escape",
      None,
      ScratchMode.read_share(),
    )
  );

let save_text = (m: ScratchMode.Model.t, text) => {
  let seg = Haz3lcore.FastParse.of_text(~root=Exp, text) |> Option.value_exn;
  let pad =
    code_pad(
      List.nth_exn(m.scratchpads, m.current).name,
      Haz3lcore.Zipper.unzip(seg),
    );
  let scratchpads = Util.ListUtil.put_nth(m.current, pad, m.scratchpads);
  Editors.Store.save(
    ~autosave=true,
    Scratch({
      ...m,
      scratchpads,
    }),
  );
};

let with_link = (query, f) => {
  open Js_of_ocaml;
  let location = Js.Unsafe.get(FakePage.window, "location");
  let replace = (_, _, url: Js.t(Js.js_string)) =>
    Js.Unsafe.set(location, "href", url);
  let history =
    Js.Unsafe.obj([|
      ("replaceState", Js.Unsafe.inject(Js.wrap_callback(replace))),
    |]);
  HazelDB.kv_clear();
  Exn.protect(
    ~finally=HazelDB.kv_clear,
    ~f=() => {
      save_text(Editors.Store.load_scratch(~settings), "42");
      with_query(query, () =>
        FakePage.with_props(FakePage.window, [("history", history)], () =>
          f(() => Js.to_string(Js.Unsafe.get(location, "href")))
        )
      );
    },
  );
};

let load_pad = () =>
  switch (Editors.Store.load(~settings, ~instructor_mode=false)) {
  | Scratch(m) => m
  | _ => fail("expected scratch mode")
  };

let check_current = (name, text, m: ScratchMode.Model.t) => {
  let pad = List.nth_exn(m.scratchpads, m.current);
  check(string, "current name", name, pad.name);
  check(string, name, text, pad_text(pad));
};

let reload_share = () =>
  with_link("name=Scratchpad%201&share=999", address => {
    let mine = "Scratchpad 1";
    let shared = mine ++ " (shared)";
    let opened = load_pad();
    check_current(shared, "999", opened);
    check(
      string,
      "before startup finishes",
      "https://hazel.org/?name=Scratchpad%201&share=999",
      address(),
    );
    Editors.Store.link_followed(Scratch(opened));
    check(string, "link consumed", "https://hazel.org/", address());
    check_current(shared, "999", load_pad());
    save_text(opened, "9991");
    let reloaded = load_pad();
    check_current(shared, "9991", reloaded);
    check_current(
      mine,
      "42",
      ScratchMode.Persist.hydrate_current(
        ~settings,
        "scratch",
        {
          ...reloaded,
          current: 0,
        },
      ),
    );
  });

let malformed_share = () =>
  with_link("x&name=bad&share=%E0%A4%A&y=%20+#frag", address => {
    let loaded = load_pad();
    check_current("Scratchpad 1", "42", loaded);
    check(
      list(string),
      "no new pad",
      ["Scratchpad 1"],
      ScratchMode.Model.scratchpad_names(loaded),
    );
    check(
      string,
      "only link removed",
      "https://hazel.org/?x&y=%20+#frag",
      address(),
    );
  });

let tests = (
  "ExportAll",
  share_roundtrip
  @ [
    test_case(
      "refuse incompatible versions before Import All",
      `Quick,
      incompatible_import,
    ),
    test_case(
      "reload keeps edits after opening a link",
      `Quick,
      reload_share,
    ),
    test_case("an unreadable link is removed", `Quick, malformed_share),
    test_case(
      "a share link with invalid URL encoding is ignored",
      `Quick,
      truncated_share,
    ),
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
      "tutorial work survives export + import before Tutorial is opened",
      `Quick,
      tutorial_work_round_trips(~every=false),
    ),
    test_case(
      "tutorial work survives export + import, with every lesson",
      `Slow,
      tutorial_work_round_trips(~every=true),
    ),
    test_case(
      "only an instructor's tutorial export holds hidden tests",
      `Quick,
      hidden_tests_are_exported_to_instructors_only,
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
      "exports require the current version and all fields",
      `Quick,
      reject_old_exports,
    ),
    test_case(
      "saved editors require the current version",
      `Quick,
      reject_old_editors,
    ),
    test_case(
      "Share on a derivation slide removes the share params",
      `Quick,
      share_params_need_text,
    ),
  ],
);
