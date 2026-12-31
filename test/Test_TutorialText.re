open Alcotest;
open Web;

/* TutorialText.title_of derives a lesson's title from its filename when the
   .hzt has no @title. Every lesson currently sets one, so this is the path
   that only runs for a new lesson that omits it -- notably one filed in a
   subdirectory, which is how a lesson picks up a folder without an explicit
   title. */

/* Read as this module is linked, after `web` and before any test runs: how
   many lessons loading the modules so far has parsed. */
let parsed_at_load =
  List.count(TutorialText.lessons, ~f=(l: TutorialText.lesson) =>
    Lazy.is_val(l.spec)
  );

let store_tests = [
  test_case("loading parses no lesson", `Quick, () =>
    check(int, "lessons parsed", 0, parsed_at_load)
  ),
  test_case(
    "a lesson is parsed when first asked for",
    `Quick,
    () => {
      /* A fresh one: other tests may have asked for the listed lessons. */
      let lesson =
        TutorialText.lesson_of(0, List.hd_exn(Tutorialslides.Slides.all));
      check(
        bool,
        "title and id parse nothing",
        false,
        Lazy.is_val(lesson.spec),
      );
      ignore(Lazy.force(lesson.spec): Tutorial.spec);
      check(bool, "asking parses", true, Lazy.is_val(lesson.spec));
    },
  ),
  test_case(
    "Tutorial mode builds only the lesson shown, with its saved work",
    `Quick,
    () => {
      let lessons = TutorialSettings.lessons;
      let lesson = List.nth_exn(lessons, 1);
      let saved =
        Haz3lcore.PersistentZipper.of_text(
          "let saved_work = 1 in saved_work",
        );
      let model =
        TutorialsMode.Model.unpersist(
          ~settings=Language.CoreSettings.on,
          ~instructor_mode=false,
          {
            cur_exercise: lesson.id,
            exercise_data:
              List.map(lessons, ~f=(l: TutorialText.lesson) =>
                (
                  l.id,
                  Haz3lcore.Id.equal(l.id, lesson.id)
                    ? [(Tutorial.YourImpl, saved)] : [],
                )
              ),
          },
        );
      let built = () =>
        List.count(model.exercises, ~f=(e: TutorialsMode.Exercise.t) =>
          Lazy.is_val(e.model)
        );
      check(
        list(string),
        "the menu's titles",
        List.map(lessons, ~f=(l: TutorialText.lesson) => l.title),
        TutorialsMode.Model.titles(model),
      );
      check(int, "the menu builds none", 0, built());
      let exercise = TutorialsMode.Model.get_current(model);
      check(
        string,
        "the saved work",
        "let saved_work = 1 in saved_work",
        Haz3lcore.MarkerParse.to_text(
          exercise.editors.your_impl.state.zipper,
        ),
      );
      check(int, "one built", 1, built());
    },
  ),
];

let reset_restores_the_lesson = () => {
  let spec = Lazy.force(List.nth_exn(TutorialSettings.lessons, 1).spec);
  let settings = Globals.Model.init().settings;
  let text = (editor: Haz3lcore.Editor.t) =>
    Haz3lcore.MarkerParse.to_text(editor.state.zipper);
  let loaded =
    TutorialMode.Model.unpersist(
      ~settings=settings.core,
      ~instructor_mode=false,
      [(Tutorial.YourImpl, Haz3lcore.PersistentZipper.of_text("41 + 1"))],
      spec,
    );
  check(string, "the saved work", "41 + 1", text(loaded.editors.your_impl));
  let reset =
    TutorialMode.Update.update(
      ~settings,
      ~schedule_action=_ => (),
      ResetTutorial,
      loaded,
    ).
      model;
  check(
    string,
    "the lesson's own code",
    Haz3lcore.MarkerParse.to_text(spec.your_impl),
    text(reset.editors.your_impl),
  );
};

/* Work saved in one mode, then edited in the other and saved, is all there in
   either mode. Only instructor mode can edit the hidden tests. */
let work_survives_toggling = (~first: bool, ()) => {
  HazelDB.kv_clear();
  let lesson = List.nth_exn(TutorialSettings.lessons, 1);
  TutorialsMode.StoreTutorialKey.save(lesson.id);
  let text = (editor: Haz3lcore.Editor.t) =>
    Haz3lcore.MarkerParse.to_text(editor.state.zipper);
  let load = (~instructor_mode) =>
    TutorialsMode.Store.load()
    |> TutorialsMode.Model.unpersist(
         ~settings=Language.CoreSettings.on,
         ~instructor_mode,
       )
    |> TutorialsMode.Model.get_current;
  let edit = (~instructor_mode, ~impl, ~tests) => {
    let exercise = load(~instructor_mode);
    let put = (selection, source, editors) =>
      Tutorial.put_main_editor(
        ~selection,
        editors,
        Haz3lcore.Editor.Model.mk(
          Haz3lcore.PersistentZipper.from_backup_text(source, ~root=Exp),
          ~root=Exp,
        ),
      );
    let editors = put(YourImpl, impl, exercise.editors);
    TutorialsMode.Store.save_exercise({
      ...exercise,
      editors: instructor_mode ? put(HiddenTests, tests, editors) : editors,
    });
  };
  let own_tests =
    text(load(~instructor_mode=false).editors.hidden_tests.tests);
  edit(~instructor_mode=first, ~impl="1", ~tests="test 1 == 1 end");
  edit(~instructor_mode=!first, ~impl="2", ~tests="test 2 == 2 end");
  let expected = !first ? "test 2 == 2 end" : "test 1 == 1 end";
  List.iter(
    [false, true],
    ~f=instructor_mode => {
      let exercise = load(~instructor_mode);
      check(string, "implementation", "2", text(exercise.editors.your_impl));
      check(
        string,
        "hidden tests",
        expected,
        text(exercise.editors.hidden_tests.tests),
      );
      check(
        bool,
        "not the lesson's",
        false,
        String.equal(expected, own_tests),
      );
    },
  );
  HazelDB.kv_clear();
};

let unchanged_tests_are_left_to_the_lesson = () => {
  let lesson = List.nth_exn(TutorialSettings.lessons, 1);
  let exercise =
    TutorialMode.Model.of_spec(
      ~settings=Language.CoreSettings.on,
      ~instructor_mode=true,
      Lazy.force(lesson.spec),
    );
  check(
    bool,
    "only the implementation is saved",
    true,
    switch (TutorialMode.Model.persist(exercise)) {
    | [(Tutorial.YourImpl, _)] => true
    | _ => false
    },
  );
};

let reset_opens_the_first_lesson = () => {
  HazelDB.kv_clear();
  TutorialsMode.Store.reset(
    ~settings=Language.CoreSettings.on,
    ~instructor_mode=false,
  );
  check(
    string,
    "current lesson",
    Haz3lcore.Id.to_string(List.hd_exn(TutorialSettings.lessons).id),
    Haz3lcore.Id.to_string(TutorialsMode.Store.load().cur_exercise),
  );
  HazelDB.kv_clear();
};

/* Moving whole sections cannot change the lesson that opens. */
let sections = {
  let draw = st =>
    QCheck.Gen.shuffle_list(
      [
        "@flags\nwrapper show_report version=7",
        "@hint\nnext",
        "@hints\nfirst\nsecond",
        "@code\n1",
        "@test\ntest answer == 2 end",
        "@reference\nhelp",
        "@solution\n2",
        "@prompt\ntry",
        "@title\nOne / Two",
      ],
      st,
    )
    |> String.concat(~sep="\n\n");
  let text = Haz3lcore.MarkerParse.to_text;
  /* Every field must still carry the value from its own marker. */
  let same_lesson = source => {
    let lesson = TutorialText.lesson_of(0, ("one.hzt", source));
    let spec = Lazy.force(lesson.spec);
    String.equal(lesson.title, "One / Two")
    && String.equal(spec.prompt, "try")
    && String.equal(spec.display_hint, "next")
    && List.equal(
         String.equal,
         spec.hidden_tests.hints,
         ["first", "second"],
       )
    && Option.equal(String.equal, spec.task_reference, Some("help"))
    && spec.wrapper
    && spec.show_report
    && spec.version == 7
    && String.equal(text(spec.your_impl), "1")
    && String.equal(text(spec.hidden_tests.tests), "test answer == 2 end")
    && Option.exists(spec.solution, ~f=z => String.equal(text(z), "2"));
  };
  QuickAndSlow.law(
    ~quick=4,
    ~count=60,
    "section order preserves code, tests, hints and flags",
    QCheck.make(~print=Fn.id, draw),
    same_lesson,
  );
};

/* The tests of solutions choose their lessons by this. */
let solution_tests =
  [
    ("a marker", "@code\n1\n@solution\n2\n", true),
    ("a marker with a trailing space", "@code\n1\n@solution \n2\n", true),
    ("a marker on the first line", "@solution\n2\n", true),
    ("an empty section", "@solution\n\n@test\n", false),
    ("no marker", "@code\n1\n", false),
  ]
  |> List.map(~f=((name, source, expected)) =>
       test_case(name, `Quick, () =>
         check(bool, name, expected, TutorialText.has_solution(source))
       )
     );

let title_of_tests =
  [
    ("a numbered lesson", "01-holes.hzt", "01 - Holes"),
    (
      "several words",
      "02-the-tylr-parser-and-backpack.hzt",
      "02 - The Tylr Parser And Backpack",
    ),
    /* A "task"/"extra" token right after the number is called out. */
    ("a category token", "26-task-grove-name.hzt", "26 - Task - Grove Name"),
    ("no leading number", "holes.hzt", "Holes"),
    /* Directory segments become the folders of the resulting SlidePath. */
    ("a subdirectory", "basics/01-holes.hzt", "Basics / 01 - Holes"),
    (
      "nested subdirectories",
      "table-study/tasks/03-tidy-term.hzt",
      "Table Study / Tasks / 03 - Tidy Term",
    ),
    /* An empty segment must not become an empty folder. */
    ("a doubled separator", "basics//01-holes.hzt", "Basics / 01 - Holes"),
  ]
  |> List.map(~f=((name, rel, expected)) =>
       test_case(name, `Quick, () =>
         check(string, rel, expected, TutorialText.title_of(rel))
       )
     );

/* Exercise the compiled .hzt -> lesson path: source indentation must survive
   importing both the student's implementation and its hidden tests. */
let indentation_tests = [
  test_case(
    "Markdown code fences preserve nested indentation",
    `Quick,
    () => {
      let code = {|let f = fun x ->
  let y = x + 1 in
  y * 2
in
f(3)|};
      switch (ExplainThis.memo_parse(code)) {
      | None => fail("Markdown code fence did not parse")
      | Some(zipper) =>
        check(
          string,
          "authored whitespace",
          code,
          Haz3lcore.MarkerParse.to_text(zipper),
        )
      };
    },
  ),
  test_case(
    "implementation keeps nested function-body indentation",
    `Quick,
    () => {
      let lesson = OneLessonPage.lesson("Basics / Mean of String Integers");
      check(
        string,
        "nested let bindings and the hole stay inside the function",
        {|let string_mean : [String] -> Float = fun strings ->
  let floats : [Float] = ¿ in
  let sum : Float = ¿ in
  ¿
in
string_mean(["1", "2", "3"])|},
        Haz3lcore.MarkerParse.to_text(lesson.your_impl),
      );
    },
  ),
  test_case(
    "hidden tests keep continuation indentation",
    `Quick,
    () => {
      let lesson =
        OneLessonPage.lesson(
          "Tuple Structural Operations / Labeled Tuple Extension",
        );
      let lines =
        Haz3lcore.MarkerParse.to_text(lesson.hidden_tests.tests)
        |> String.split(~on='\n');
      check(
        string,
        "test equality continuation",
        "  ==",
        List.nth_exn(lines, 1),
      );
      check(
        string,
        "expected tuple continuation",
        "  (first=\"Thor\", age=31, last=\"Odinson\", name=\"Thor Odinson\")",
        List.nth_exn(lines, 2),
      );
    },
  ),
];

let tests = [
  ("TutorialText.laziness", store_tests),
  ("TutorialText.sections", sections),
  (
    "TutorialMode.saved work",
    [
      test_case(
        "reset restores the lesson, not the saved work",
        `Quick,
        reset_restores_the_lesson,
      ),
      test_case(
        "work saved as a student survives toggling",
        `Quick,
        work_survives_toggling(~first=false),
      ),
      test_case(
        "work saved as an instructor survives toggling",
        `Quick,
        work_survives_toggling(~first=true),
      ),
      test_case(
        "unchanged hidden tests are not saved",
        `Quick,
        unchanged_tests_are_left_to_the_lesson,
      ),
      /* Slow: a reset builds every lesson. */
      test_case(
        "resetting all opens the first lesson",
        `Slow,
        reset_opens_the_first_lesson,
      ),
    ],
  ),
  ("TutorialText.has_solution", solution_tests),
  ("TutorialText.title_of", title_of_tests),
  ("TutorialText.indentation", indentation_tests),
];
