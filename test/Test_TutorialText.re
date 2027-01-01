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

let export_tests =
  [
    test_case(
      "indented lesson solution stays out of student code",
      `Quick,
      () => {
        let spec =
          Lazy.force(
            TutorialText.lesson_of(
              0,
              ("answer.hzt", "@code\n1\n @solution\n2"),
            ).
              spec,
          );
        check(
          string,
          "starter",
          "1",
          Haz3lcore.MarkerParse.to_text(spec.your_impl),
        );
        check(
          string,
          "solution",
          "2",
          Haz3lcore.MarkerParse.to_text(Option.value_exn(spec.solution)),
        );
      },
    ),
    test_case(
      "a blank prompt uses the inline instructions",
      `Quick,
      () => {
        let prompt = source =>
          Lazy.force(TutorialText.lesson_of(0, ("sample.hzt", source)).spec).
            prompt;
        check(
          string,
          "instructions",
          prompt("@code\n1"),
          prompt("@prompt\n\n@code\n1"),
        );
      },
    ),
    test_case(
      "a blank lesson test still passes",
      `Quick,
      () => {
        let spec =
          Lazy.force(
            TutorialText.lesson_of(0, ("blank.hzt", "@code\n1\n@test\n")).
              spec,
          );
        let results = Test_Tutorial.test_results_with(spec, spec.your_impl);
        check(
          pair(int, int),
          "score",
          (1, 1),
          (results.passing, results.total),
        );
      },
    ),
    test_case(
      "lesson export preserves literal markers and edge whitespace",
      `Quick,
      () => {
        let read = source =>
          Lazy.force(
            TutorialText.lesson_of(0, ("sample.hzt", source)).spec,
          );
        let spec =
          read(
            "@prompt\n@@test\n@@@bug\n\n\n@code\n[1]\n@@ [2]\n\n\n@test\ntest true end\n",
          );
        let loaded = read(TutorialText.to_text(spec));
        check(string, "prompt", "@test\n@@bug\n", loaded.prompt);
        check(
          string,
          "code",
          "[1]\n@ [2]\n",
          Haz3lcore.MarkerParse.to_text(loaded.your_impl),
        );
      },
    ),
    test_case("ambiguous lessons identify the file and line", `Quick, () =>
      List.iter(
        [
          "@code\n@code",
          "@code\n@tes",
          "@flags\nwrapper wrapper",
          "@flags\nversion=-1",
          "@flags\nid=bad",
        ],
        ~f=body =>
        switch (TutorialText.lesson_of(0, ("bad.hzt", body))) {
        | exception (Failure(msg)) =>
          check(bool, msg, true, String.is_prefix(msg, ~prefix="bad.hzt:2:"))
        | _ => fail(body)
        }
      )
    ),
  ]
  @ List.map2_exn(
      TutorialText.lessons,
      Tutorialslides.Slides.all,
      ~f=(lesson: TutorialText.lesson, (rel, src)) =>
      test_case(rel ++ " exports as authored", `Slow, () =>
        check(
          string,
          rel,
          src,
          TutorialText.to_text(Lazy.force(lesson.spec)),
        )
      )
    );

module H = Virtual_dom_test_helpers.Node_helpers;

let lessons_of = (page: Page.Model.t) =>
  switch (page.editors) {
  | Tutorial(lessons) => lessons
  /* Only Tutorial carries the lesson collection this fixture needs. */
  | _ => fail("expected a lesson")
  };

let current = page => TutorialsMode.Model.get_current(lessons_of(page));

/* Calculate stitched cells synchronously, including the report shown by the view. */
let lesson_page = (~instructor_mode, ~marked, ~code="1 +", ()) => {
  let lesson =
    TutorialText.lesson_of(
      0,
      (
        "jump.hzt",
        "@flags\nwrapper show_report\n@code\n"
        ++ code
        ++ "\n@test\ntest true end",
      ),
    );
  let spec = Lazy.force(lesson.spec);
  let prompt = marked ? "Read {{no_editor}} this {{no_editor}}." : "Task";
  let page =
    OneLessonPage.of_lesson(
      ~settings={
        ...Settings.Model.init,
        instructor_mode,
        line_numbers: true,
      },
      {
        ...spec,
        prompt,
      },
    );
  let model = current(page);
  let cells =
    Tutorial.map2_stitched(
      (_, item: Tutorial.TermItem.t, cell) =>
        CellEditor.Update.calculate(
          ~settings=page.globals.settings.core,
          ~is_edited=true,
          ~queue_worker=None,
          ~stitch=_ => item.term,
          cell,
        ),
      Tutorial.stitch_term(model.editors),
      model.cells,
    );
  let lessons =
    TutorialsMode.Model.put_current(
      lessons_of(page),
      {
        ...model,
        cells,
      },
    );
  {
    ...page,
    editors: Tutorial(lessons),
  };
};

let render = (~inject_global=_ => Ui_effect.Ignore, page: Page.Model.t) =>
  TutorialMode.View.view(
    ~globals={
      ...page.globals,
      inject_global,
    },
    ~signal=_ => Ui_effect.Ignore,
    ~inject=_ => Ui_effect.Ignore,
    ~inject_explainthis=_ => Ui_effect.Ignore,
    ~selection=None,
    ~is_first=true,
    ~is_last=true,
    current(page),
  )
  |> Test_LineNumbers.html;

/* A slide contributes exactly its visible implementation to Problems. */
let visible_cells = (~instructor_mode, ~marked, ()) => {
  let page = lesson_page(~instructor_mode, ~marked, ());
  let nodes = render(page);
  check(
    bool,
    "implementation",
    !marked,
    Test_LineNumbers.renders(".your-impl-wrapper", nodes),
  );
  check(
    int,
    "editor gutters",
    Bool.to_int(!marked) + Bool.to_int(instructor_mode),
    Test_LineNumbers.count_line_numbers(nodes),
  );
  let problems =
    Page.Update.get_problem_editors(page) |> List.concat_map(~f=snd);
  check(
    int,
    "problem editors",
    Bool.to_int(!marked),
    List.length(problems),
  );
  List.iter(problems, ~f=editor =>
    check(
      bool,
      "implementation in Problems",
      true,
      phys_equal(editor, current(page).cells.user_impl.editor),
    )
  );
};

let apply_jump = (page: Page.Model.t, action) =>
  Page.Update.update_global(
    ~globals=page.globals,
    ~import_log=_ => (),
    ~schedule_action=_ => (),
    action,
    page,
  ).
    model;

/* Check the selected subeditor and the actual caret for the requested ID. */
let check_jump = (page, pos, id, action) => {
  let zipper = page =>
    Tutorial.main_editor_of_state(~selection=pos, current(page).editors).
      state.
      zipper;
  let after = apply_jump(page, action);
  switch (after.selection) {
  | Tutorial(Cell(selected, MainEditor)) when Poly.equal(pos, selected) =>
    ()
  /* Only the requested main editor can show this source caret. */
  | _ => fail("wrong jump selection")
  };
  let expected =
    Option.value_exn(Haz3lcore.Move.jump_to_tile(zipper(page), id));
  check(
    bool,
    "requested tile",
    true,
    Haz3lcore.Zipper.equal(expected, zipper(after)),
  );
};

/* Both jump routes must reject a hidden selection, even on a fresh page. */
let jump_destinations = (~instructor_mode, ~marked, ()) => {
  let page = lesson_page(~instructor_mode, ~marked, ());
  List.iter(
    Tutorial.positioned_editors(current(page).editors),
    ~f=((pos, editor: Haz3lcore.Editor.t)) => {
      let visible =
        switch (pos) {
        | YourImpl => !marked
        | HiddenTests => instructor_mode
        };
      let z = editor.state.zipper;
      let id =
        Haz3lcore.Id.Map.keys(editor.syntax.term_data)
        |> List.find_exn(~f=id =>
             Option.exists(Haz3lcore.Move.jump_to_tile(z, id), ~f=next =>
               !Haz3lcore.Zipper.equal(z, next)
             )
           );
      List.iter(
        [Globals.Action.JumpToTile(id), JumpToTileInActiveEditor(id)],
        ~f=action =>
        if (visible) {
          check_jump(page, pos, id, action);
        } else {
          check_raises("hidden destination", Updated.InvalidAction, () =>
            ignore(apply_jump(page, action))
          );
        }
      );
    },
  );
};

/* The report remains visible. A link selects and moves to the test. */
let report_link = (selector, ~instructor_mode, ~marked, ()) => {
  let page =
    lesson_page(~instructor_mode, ~marked, ~code="test false end; 42", ());
  let model = current(page);
  let results =
    Option.value_exn(
      EvalResult.Model.test_results(model.cells.hidden_tests.result),
    );
  let sent = ref([]);
  let inject_global = action => {
    sent := [action, ...sent^];
    Ui_effect.Ignore;
  };
  let nodes = render(~inject_global, page);
  /* The implementation test runs before the hidden test in the stitched term. */
  let targets = [
    (Tutorial.YourImpl, !marked),
    (Tutorial.HiddenTests, instructor_mode),
  ];
  let rows = Test_LineNumbers.select(selector, nodes);
  check(int, selector, 2, List.length(rows));
  List.iter2_exn(
    List.zip_exn(targets, results.test_map),
    rows,
    ~f=(((pos, visible), (id, _)), row) => {
      sent := [];
      switch (row) {
      | Element(el) =>
        if (visible) {
          H.User_actions.click_on(row);
          switch (sent^) {
          | [JumpToTile(tile) as action] when Haz3lcore.Id.equal(tile, id) =>
            check_jump(page, pos, id, action)
          /* A click must send exactly one jump and no other action. */
          | _ => fail("the link did not request the test tile")
          };
        } else {
          check(
            bool,
            "no link to a hidden editor",
            true,
            List.is_empty(el.handlers),
          );
        }
      /* Only an element can carry the click handler under test. */
      | _ => fail("expected an element for " ++ selector)
      };
    },
  );
};

let visibility_tests =
  List.concat_map([false, true], ~f=instructor_mode =>
    List.concat_map(
      [false, true],
      ~f=marked => {
        let case = (name, f) =>
          test_case(
            (instructor_mode ? "instructor " : "student ")
            ++ (marked ? "text " : "task ")
            ++ name,
            `Quick,
            f(~instructor_mode, ~marked),
          );
        [
          case("editors and Problems", visible_cells),
          case("jump destinations", jump_destinations),
          case("report link", report_link(".test-report")),
          case("report bar", report_link(".segment")),
        ];
      },
    )
  );

let tests = [
  ("TutorialMode.visibility", visibility_tests),
  ("TutorialText.export", export_tests),
  ("TutorialText.laziness", store_tests),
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
