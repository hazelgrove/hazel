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
    ~tutorial_lessons=TutorialSettings.lessons,
  );

let doc_names = (documentation: string): list(string) => {
  SlideStore.import_all(Documentation, documentation);
  SlideStore.load_meta(Documentation)
  |> Option.value_exn
  |> (meta => meta.names);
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
  let drv_names = Init.documentation_drv_slide_names();
  let kinds =
    m.slides
    |> List.filter(~f=(sp: Slide.t) =>
         List.mem(drv_names, sp.name, ~equal=String.equal)
       )
    |> List.map(~f=(sp: Slide.t) =>
         SlideStore.load_slide(~settings, Documentation, sp.name)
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
              (sp: Slide.t) =>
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
    drv_names,
  );
};

let invalid_slide_roster = () => {
  HazelDB.kv_clear();
  let invalid = (current, names) =>
    SlideStore.export_all(
      Scratch,
      ~default_names=names,
      ~default_current=current,
    );
  let files = [
    "(0 ())",
    invalid(-1, ["Other"]),
    invalid(1, ["Other"]),
    invalid(1, ["Other", "_meta"]),
    invalid(0, ["Other", "Other"]),
    invalid(0, ["Other", "Other:agent"]),
  ];
  SlideStore.save_meta(
    Scratch,
    {
      current: 0,
      names: ["Mine"],
    },
  );
  let selected = () =>
    SlideDeck.current(Editors.Store.load_scratch(~settings)).name;
  List.iter(
    files,
    ~f=data => {
      SlideStore.import_all(Scratch, data);
      check(string, "kept the stored deck", "Mine", selected());
      check(
        option(string),
        "wrote no slide before rejecting the roster",
        None,
        HazelDB.kv_get(SlideStore.slide_key(Scratch, "Other")),
      );
    },
  );
  /* A bad roster may already be in the store. */
  let (current, names) = Editors.Store.scratch_defaults();
  let default_name = List.nth_exn(names, current);
  List.iter(
    [[], ["Other", "Other:agent"]],
    ~f=names => {
      SlideStore.save_meta(
        Scratch,
        {
          current: 0,
          names,
        },
      );
      check(string, "opened the default slide", default_name, selected());
    },
  );
  HazelDB.kv_save(
    "scratch:_meta",
    "((selected 0)(slots((a First)(b Second))))",
  );
  check(string, "distinct ids", "First", selected());
  /* Distinct display names can still share a record in a damaged index. */
  List.iter(
    [
      "((selected 0)(slots((a First)(a Second))))",
      "((selected 0)(slots((a First)(a:agent Second))))",
      "((selected 0)(slots((_meta First))))",
    ],
    ~f=raw => {
      HazelDB.kv_save("scratch:_meta", raw);
      check(string, "opened the default slide", default_name, selected());
      check(
        string,
        "discarded the unsafe mapping",
        "scratch:First",
        SlideStore.slide_key(Scratch, "First"),
      );
    },
  );
  HazelDB.kv_clear();
};

let lesson_code = (model: TutorialsMode.Model.t): string =>
  Haz3lcore.MarkerParse.to_text(
    TutorialsMode.Model.get_current(model).editors.your_impl.state.zipper,
  );

let load_tutorial = () =>
  TutorialsMode.Store.load()
  |> TutorialsMode.Model.unpersist(~settings, ~instructor_mode=false);

/* Tutorial mode is never entered before the export, so the store alone
   carries the work, and untouched lessons come from their sources. */
let tutorial_work_round_trips = () => {
  HazelDB.kv_clear();
  let work = "let saved_work = 1 in saved_work";
  let lesson = List.nth_exn(TutorialSettings.lessons, 1);
  let untouched = List.nth_exn(TutorialSettings.lessons, 2);
  TutorialMode.Model.unpersist(
    ~settings,
    ~instructor_mode=false,
    [(Tutorial.YourImpl, Haz3lcore.PersistentZipper.of_text(work))],
    Lazy.force(lesson.spec),
  )
  |> TutorialsMode.Store.save_exercise;
  TutorialsMode.StoreTutorialKey.save(lesson.id);
  let all = export();
  let exported =
    all.tutorial
    |> Sexplib.Sexp.of_string
    |> TutorialsMode.Store.exercise_export_of_sexp;
  check(
    list(string),
    "lessons exported without their programs",
    [],
    List.filter_map(exported.exercise_data, ~f=((id, programs)) =>
      List.is_empty(programs) ? Some(Haz3lcore.Id.to_string(id)) : None
    ),
  );
  HazelDB.kv_clear();
  import(all);
  let model = load_tutorial();
  check(string, "the saved work", work, lesson_code(model));
  check(
    string,
    "an untouched lesson's own program",
    Haz3lcore.MarkerParse.to_text(Lazy.force(untouched.spec).your_impl),
    lesson_code({
      ...model,
      current: 2,
    }),
  );
};

/* Saved hidden tests stay in the store in either mode, but only an
   instructor's export holds them. */
let hidden_tests_are_exported_to_instructors_only = () => {
  HazelDB.kv_clear();
  let lesson = List.nth_exn(TutorialSettings.lessons, 1);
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
    ~tutorial_lessons=TutorialSettings.lessons,
  );
  check(
    string,
    "stored configuration is unchanged",
    CM.StoreConfig.serialize(edited),
    CM.StoreConfig.export(),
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
    Editors.Store.load_documentation(~settings).slides
    |> List.partition_tf(~f=(sp: Slide.t) =>
         List.mem(drv_names, sp.name, ~equal=String.equal)
       );
  let load = (slides: list(Slide.t)) =>
    SlideStore.load_slide(
      ~settings,
      Documentation,
      List.hd_exn(slides).name,
    );
  let is_drv = (sp: Slide.t) =>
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
      "a deck needs a selected slide and distinct storage keys",
      `Quick,
      invalid_slide_roster,
    ),
    test_case(
      "tutorial work survives export + import before Tutorial is opened",
      `Quick,
      tutorial_work_round_trips,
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
      "Share on a derivation slide removes the share params",
      `Quick,
      share_params_need_text,
    ),
  ],
);
