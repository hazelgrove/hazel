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
    all |> Export.yojson_of_all |> Yojson.Safe.to_string,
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
  let edited = "# my shortcuts #\nlet my_shortcuts =\n  ^^probe(1)\nin my_shortcuts";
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

/* Rejection is before the first write, even when the rest of the file
   is a valid export with different settings. */
let reject_incompatible = () => {
  HazelDB.kv_clear();
  leave_out_lessons();
  let fields =
    switch (Export.yojson_of_all(export())) {
    | `Assoc(fields) =>
      List.Assoc.remove(fields, "version", ~equal=String.equal)
    | _ => fail("expected a JSON object")
    };
  let edited = edited_config();
  CM.StoreConfig.save(edited);
  List.iter(
    [fields, [("version", `Int(1)), ...fields]],
    ~f=fields => {
      let data = Yojson.Safe.to_string(`Assoc(fields));
      switch (
        Export.import_all(
          ~import_log=_ => fail("imported log"),
          data,
          ~exercise_specs=ExerciseSettings.exercises,
          ~tutorial_lessons=TutorialSettings.lessons,
        )
      ) {
      | exception (Export.Unsupported_format(message)) =>
        check(
          bool,
          "version message",
          true,
          String.is_substring(message, ~substring="version"),
        )
      | () => fail("accepted incompatible format")
      };
      check(
        string,
        "stored configuration is unchanged",
        CM.StoreConfig.serialize(edited),
        CM.StoreConfig.export(),
      );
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
  with_query(query, () => ScratchMode.integrate_share(~settings, model));
};

let share_roundtrip =
  QuickAndSlow.law(
    ~quick=10,
    ~count=200,
    "a share link keeps all the text and reopens its scratchpad",
    QCheck.pair(Test_MenhirFuzz.arb_fuzzed, QCheck.int_bound(3)),
    (((text, choices), lines)) => {
      open Haz3lcore;
      let text =
        QCheck_Util.fuzz_whitespace(choices, text)
        ++ String.make(lines, '\n');
      let seg =
        FastParse.of_text(~root=Exp, text)
        |> Option.value_or_thunk(~default=() => QCheck.assume_fail());
      let editor =
        CellEditor.Model.mk(Editor.Model.mk(Zipper.unzip(seg), ~root=Exp));
      let pad = ScratchMode.Scratchpad.mk_code(~name="Mine", ~editor, ());
      let empty: ScratchMode.Model.t = {
        current: 0,
        scratchpads: [],
      };
      let opened = follow_share(pad, empty);
      let received =
        switch (List.nth_exn(opened.scratchpads, opened.current).kind) {
        | Code({ editor, _ }) => CellEditor.Model.to_string(editor)
        | Drv(_) => fail("expected code")
        };
      check(
        string,
        "shared text",
        CellEditor.Model.to_string(editor),
        received,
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

let truncated_share = () => {
  let scratch = Editors.Store.load_scratch(~settings);
  with_query("name=Bad&share=100%25", () => {
    let loaded = ScratchMode.integrate_share(~settings, scratch);
    check(
      bool,
      "no change to the scratchpads",
      true,
      phys_equal(scratch, loaded),
    );
  });
};

let persistent_zipper_version = () => {
  open Haz3lcore;
  let saved = PersistentZipper.of_text("1 + 2\n");
  let sexp = PersistentZipper.sexp_of_t(saved);
  check(
    string,
    "sexp round-trip",
    saved.backup_text,
    PersistentZipper.t_of_sexp(sexp).backup_text,
  );
  let json = PersistentZipper.yojson_of_t(saved);
  check(
    string,
    "yojson round-trip",
    saved.backup_text,
    PersistentZipper.t_of_yojson(json).backup_text,
  );
  let payload_sexp =
    switch (sexp) {
    | Sexplib.Sexp.List([_, body]) => body
    | _ => fail("expected versioned sexp pair")
    };
  let payload_json =
    switch (json) {
    | `List([_, body]) => body
    | _ => fail("expected versioned json pair")
    };
  let expect_version_error = (label, f) =>
    switch (f()) {
    | exception (Failure(msg)) =>
      check(
        bool,
        label,
        true,
        String.is_substring(msg, ~substring="version"),
      )
    | _ => fail(label ++ ": accepted incompatible PersistentZipper")
    };
  expect_version_error("wrong sexp version", () =>
    PersistentZipper.t_of_sexp(Sexplib.Sexp.List([Atom("1"), payload_sexp]))
  );
  expect_version_error("unversioned sexp", () =>
    PersistentZipper.t_of_sexp(payload_sexp)
  );
  expect_version_error("wrong json version", () =>
    PersistentZipper.t_of_yojson(`List([`Int(1), payload_json]))
  );
};

let tests = (
  "ExportAll",
  share_roundtrip
  @ [
    test_case(
      "PersistentZipper checks its wire version in sexp and yojson",
      `Quick,
      persistent_zipper_version,
    ),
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
      "Reject missing and wrong versions before importing",
      `Quick,
      reject_incompatible,
    ),
    test_case(
      "Share on a derivation slide removes the share params",
      `Quick,
      share_params_need_text,
    ),
  ],
);
