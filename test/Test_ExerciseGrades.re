/* A grade counts work in the requested cell against the assigned rubric.
   The generator knows the answers to the tests before Hazel evaluates them. */
open Alcotest;
open Language;
open Web;
open CodeGrading;

let settings = CoreSettings.on;

let blank = () =>
  CodeExercise.blank_spec(
    ~title="Boolean",
    ~module_name="Boolean",
    ~point_distribution={
      test_validation: 2,
      mutation_testing: 3,
      impl_grading: 5,
    },
    ~required_tests=3,
    ~provided_tests=1,
    ~num_wrong_impls=1,
  );

let grade_editors = (~limit=1000, eds) =>
  GradeExercise.grade_code_editors(
    ~step_limit=limit,
    ~on_timeout=() => fail("exercise ran out of steps"),
    eds,
  );

let grade = spec => grade_editors(CodeExercise.eds_of_spec(spec, ~settings));

let points = float(1e-9);

let implementation_credit = (report: GradingReport.t) =>
  ImplGradingReport.percentage(
    report.impl_grading_report,
    report.syntax_report,
  );

let empty = () => {
  let report = grade(blank());
  check(
    points,
    "no implementation credit",
    0.,
    implementation_credit(report),
  );
  check(
    points,
    "finite total",
    0.,
    fst(GradingReport.overall_score(report)),
  );
};

/* Hints label results. Adding a hint cannot add a test or hide the first result. */
let hints_label_tests = () => {
  let base = blank();
  let spec = {
    ...base,
    hidden_tests: {
      tests: AtOnce.zipper("test true end"),
      hints: ["one", "two"],
    },
  };
  let report = grade(spec);
  let code = report.impl_grading_report;
  let lesson =
    TutorialGrading.ImplGradingReport.mk(
      ~hints=code.hints,
      ~test_results=code.test_results,
    );
  check(points, "exercise", 1., implementation_credit(report));
  check(
    points,
    "tutorial",
    1.,
    TutorialGrading.ImplGradingReport.percentage(lesson),
  );
  check(int, "one exercise row", 1, List.length(code.hinted_results));
  check(int, "one tutorial row", 1, List.length(lesson.hinted_results));
};

/* Changing points and the visible rows preserves any hints without a row. */
let keep_hints = () => {
  let spec = blank();
  let eds = CodeExercise.eds_of_spec(spec, ~settings);
  let eds = {
    ...eds,
    hidden_tests: {
      ...eds.hidden_tests,
      hints: ["one", "two"],
    },
  };
  let update = rows =>
    CodeExercise.update_impl_grd_rep({ eds: eds }, 8, rows).eds.hidden_tests.
      hints;
  check(list(string), "no results", ["one", "two"], update([]));
  check(
    list(string),
    "one visible row",
    ["edited", "two"],
    update(["edited"]),
  );
};

/* The shipped reference answer passes every written hidden test and syntax rule. */
let reference = (spec: CodeExercise.spec) => {
  let eds =
    CodeExercise.eds_of_spec(
      {
        ...spec,
        your_impl: spec.correct_impl,
      },
      ~settings,
    );
  let report = grade_editors(~limit=1000000, eds);
  let expected =
    Programs.test_sites(
      Haz3lcore.MakeTerm.from_zip_for_sem(spec.hidden_tests.tests, ~root=Exp).
        term,
    );
  check(bool, "has hidden tests", true, !List.is_empty(expected));
  check(
    int,
    "all hidden tests pass",
    List.length(expected),
    ImplGradingReport.num_passed(report.impl_grading_report),
  );
  check(
    points,
    "full implementation credit",
    1.,
    implementation_credit(report),
  );
};

/* A passing test in the implementation cannot earn credit for a failing hidden test. */
let self_test = () => {
  let base = blank();
  let spec = {
    ...base,
    your_impl: AtOnce.zipper("test true end"),
    hidden_tests: {
      tests: AtOnce.zipper("test false end"),
      hints: [],
    },
  };
  check(
    points,
    "only the hidden test counts",
    0.,
    implementation_credit(grade(spec)),
  );
};

let visible = () => {
  let model =
    CodeExerciseMode.Model.of_spec(
      ~settings,
      ~instructor_mode=false,
      blank(),
    );
  let labels = instructor_mode =>
    CodeExerciseMode.Model.get_problem_editors(~instructor_mode, model)
    |> List.filter_map(~f=fst);
  let public = [
    "Prelude",
    "Test Validation",
    "Implementation Validation",
    "Your Implementation",
  ];
  check(list(string), "student problem sources", public, labels(false));
  check(
    list(string),
    "instructor problem sources",
    public @ ["Correct Implementation", "Hidden Tests", "Mutant 1"],
    labels(true),
  );
};

type submission = {
  conditions: list(string),
  tests: string,
  value: bool,
  own: string,
  hidden: string,
  hints: int,
};

let draw = st => {
  let conditions =
    QCheck.Gen.list_size(
      QCheck.Gen.int_range(0, 5),
      QCheck.Gen.oneof_list(["x", "true", "false", "?"]),
      st,
    );
  let tests =
    List.map(conditions, ~f=c => Programs.gen_test(~fold=true, c, st))
    |> String.concat(~sep="; ");
  {
    conditions,
    tests,
    value: QCheck.Gen.bool(st),
    own:
      QCheck.Gen.oneof_list(["", "test true end; ", "test false end; "], st),
    hidden: Programs.gen_test(~fold=true, "x", st),
    hints: QCheck.Gen.int_range(0, 2, st),
  };
};

let program = s => s.own ++ "let x = " ++ Bool.to_string(s.value) ++ " in x";

let exercise = s => {
  let base = blank();
  let z = AtOnce.zipper;
  {
    ...base,
    prelude: z("test true end"),
    correct_impl: z("test false end; let x = true in x"),
    your_impl: z(program(s)),
    your_tests: {
      ...base.your_tests,
      tests: String.is_empty(s.tests) ? Haz3lcore.Zipper.init() : z(s.tests),
    },
    hidden_bugs: [
      {
        impl: z("let x = false in x"),
        hint: "opposite",
      },
    ],
    hidden_tests: {
      tests: z(s.hidden),
      hints: List.init(s.hints, ~f=Int.to_string),
    },
    syntax_tests: [
      ("recursive", IsRecursive("f")),
      ("nonrecursive", IsNotRecursive("f")),
    ],
  };
};

let expect = (law, expected, actual) =>
  if (!Float.(abs(expected -. actual) < 1e-9)) {
    QCheck.Test.fail_reportf("%s expected %g, got %g", law, expected, actual);
  };

/* One provided test earns nothing. The next two fill one point each, scaled by validity. */
let validation = (s, report: GradingReport.t) => {
  let n = List.length(s.conditions);
  let valid =
    List.count(s.conditions, ~f=c =>
      String.equal(c, "true") || String.equal(c, "x")
    );
  let credit = n <= 1 ? 0. : n == 2 ? 1. : 2.;
  let points = credit *. float_of_int(valid) /. float_of_int(max(1, n));
  expect(
    "validation",
    points,
    2. *. TestValidationReport.percentage(report.test_validation_report),
  );
  points;
};

/* Only testing x distinguishes true from false. A constant failure never does. */
let mutation = (s, report: GradingReport.t) => {
  let points = List.mem(s.conditions, "x", ~equal=String.equal) ? 3. : 0.;
  expect(
    "mutation",
    points,
    3. *. MutationTestingReport.percentage(report.mutation_testing_report),
  );
  points;
};

/* The hidden test asks for true, and exactly one of two syntax rules holds. */
let implementation = (s, report: GradingReport.t) => {
  let points = s.value ? 2.5 : 0.;
  expect("implementation", points, 5. *. implementation_credit(report));
  points;
};

let folds = QuickAndSlow.aim(~minimum=1, "folded hidden tests");
let own = QuickAndSlow.aim(~minimum=1, "tests in the implementation");
let surplus = QuickAndSlow.aim(~minimum=1, "extra hints");
let holes = QuickAndSlow.aim(~minimum=1, "unfinished tests");
let provided = QuickAndSlow.aim(~minimum=1, "only a provided test");

let count_shapes = s => {
  if (String.is_prefix(s.hidden, ~prefix="^^fold")) {
    QuickAndSlow.reach(folds);
  };
  if (!String.is_empty(s.own)) {
    QuickAndSlow.reach(own);
  };
  if (s.hints > 1) {
    QuickAndSlow.reach(surplus);
  };
  if (List.mem(s.conditions, "?", ~equal=String.equal)) {
    QuickAndSlow.reach(holes);
  };
  if (List.length(s.conditions) == 1) {
    QuickAndSlow.reach(provided);
  };
};

/* A student export omits changes to the instructor's hidden test and points. */
let student_export = (~spec, eds: CodeExercise.eds) => {
  let changed = {
    ...eds,
    point_distribution: {
      ...eds.point_distribution,
      impl_grading: 99,
    },
    hidden_tests: {
      ...eds.hidden_tests,
      tests:
        Haz3lcore.Editor.Model.mk(
          AtOnce.zipper("test false end"),
          ~root=Exp,
        ),
    },
  };
  let saved =
    CodeExercise.persist({ eds: changed }, ~spec)
    |> CodeExercise.students_part(~spec);
  if (List.exists(saved.editors, ~f=((pos, _)) =>
        switch (pos) {
        | YourImpl
        | YourTestsValidation
        | YourTestsTesting => false
        | Prelude
        | CorrectImpl
        | HiddenBugs(_)
        | HiddenTests => true
        }
      )) {
    QCheck.Test.fail_report("student export includes an instructor editor");
  };
  saved;
};

/* Saving cannot change the rubric or introduce extra tests on reload. */
let reloaded = (work: CodeExercise.spec) => {
  let spec = CodeExercise.map(work, _ => Haz3lcore.Zipper.init(), Fn.id);
  let eds = CodeExercise.eds_of_spec(work, ~settings);
  let saved = student_export(~spec, eds);
  let restored = CodeExerciseMode.Model.unpersist(spec, saved).editors;
  let text = (e: Haz3lcore.Editor.t) =>
    Haz3lcore.MarkerParse.to_text(e.state.zipper);
  if (!String.equal(text(eds.your_impl), text(restored.your_impl))
      || !
           String.equal(
             text(eds.your_tests.tests),
             text(restored.your_tests.tests),
           )) {
    QCheck.Test.fail_report("saving changed the student's work");
  };
  grade_editors(restored);
};

let totals = (law, expected, report) => {
  let (earned, maximum) = GradingReport.overall_score(report);
  expect(law, expected, earned);
  expect(law ++ " maximum", 10., maximum);
};

/* Each panel must match the answer key, even when errors would cancel. */
let panels = (law, s, report) => {
  let expected =
    validation(s, report)
    +. mutation(s, report)
    +. implementation(s, report);
  totals(law, expected, report);
};

/* Each panel follows its answer key before and after a student export. */
let rubric = s => {
  count_shapes(s);
  let spec = exercise(s);
  panels("sum of points", s, grade(spec));
  panels("score after student export", s, reloaded(spec));
  true;
};

let print = s =>
  Printf.sprintf(
    "%s / %s / %s (%d hints)",
    program(s),
    s.tests,
    s.hidden,
    s.hints,
  );

/* The cursor after hiding or deleting an editor must belong to a visible cell. */
let remaining_cursor = (history: History.Model.t) => {
  let page = history.current;
  let cursor =
    Editors.Selection.get_cursor_info(
      ~inject=_ => Ui_effect.Ignore,
      ~selection=page.selection,
      page.editors,
    );
  let editor = Option.value_exn(cursor.editor);
  let visible =
    Page.Update.get_problem_editors(page) |> List.concat_map(~f=snd);
  check(
    bool,
    "cursor belongs to a visible editor",
    true,
    List.exists(visible, ~f=(cell: CodeEditable.Model.t) =>
      phys_equal(cell.editor, editor)
    ),
  );
};

let hidden_cursor = (mode, selection) =>
  TestStore.with_clean_store(() => {
    open Test_SaveLeft;
    let page = open_in(mode) |> instructor_mode(true);
    let selected = run(page, MakeActive(selection));
    check(
      bool,
      "instructor can select the tests",
      true,
      Poly.equal(selected.current.selection, selection),
    );
    remaining_cursor(instructor_mode(false, selected));
  });

let hidden_text_only_lesson_cursor =
  TestStore.with_clean_store(() => {
    open Test_SaveLeft;
    let intro =
      List.findi_exn(TutorialSettings.lessons, ~f=(_, l: TutorialText.lesson) =>
        String.equal(l.title, "Probes / Intro")
      )
      |> fst;
    let with_editor =
      List.findi_exn(TutorialSettings.lessons, ~f=(_, l: TutorialText.lesson) =>
        String.equal(l.title, "Basics / Holes")
      )
      |> fst;
    let selection =
      Editors.Selection.Tutorial(Cell(HiddenTests, MainEditor));
    let selected =
      run_all(
        open_in(Tutorial) |> instructor_mode(true),
        [lesson(intro), MakeActive(selection)],
      );
    check(
      bool,
      "instructor can select hidden tests on a text-only lesson",
      true,
      Poly.equal(selected.current.selection, selection),
    );
    let hidden = instructor_mode(false, selected);
    let page = hidden.current;
    let cursor =
      Editors.Selection.get_cursor_info(
        ~inject=_ => Ui_effect.Ignore,
        ~selection=page.selection,
        page.editors,
      );
    check(
      bool,
      "empty cursor on text-only lesson",
      true,
      Option.is_none(cursor.editor),
    );
    check(
      int,
      "no problem editors on text-only lesson",
      0,
      List.length(Page.Update.get_problem_editors(page)),
    );
    let impl_before =
      switch (page.editors) {
      | Tutorial(m) =>
        Haz3lcore.MarkerParse.to_text(
          TutorialsMode.Model.get_current(m).editors.your_impl.state.zipper,
        )
      | Scratch(_)
      | Documentation(_)
      | Config(_)
      | Exercises(_) => fail("expected tutorial")
      };
    let tile_in_impl =
      switch (page.editors) {
      | Tutorial(m) =>
        Haz3lcore.Segment.IDs.all(
          TutorialsMode.Model.get_current(m).editors.your_impl.syntax.segment,
        )
        |> List.hd_exn
      | Scratch(_)
      | Documentation(_)
      | Config(_)
      | Exercises(_) => fail("expected tutorial")
      };
    check(
      bool,
      "jump_to_tile skips hidden implementation editor",
      true,
      Option.is_none(
        Editors.Selection.jump_to_tile(
          ~settings=page.globals.settings,
          tile_in_impl,
          page.editors,
        ),
      ),
    );
    let after_paste = run(hidden, paste);
    let impl_after =
      switch (after_paste.current.editors) {
      | Tutorial(m) =>
        Haz3lcore.MarkerParse.to_text(
          TutorialsMode.Model.get_current(m).editors.your_impl.state.zipper,
        )
      | Scratch(_)
      | Documentation(_)
      | Config(_)
      | Exercises(_) => fail("expected tutorial")
      };
    check(
      string,
      "ActiveEditor cannot edit hidden lesson cell",
      impl_before,
      impl_after,
    );
    remaining_cursor(run(after_paste, lesson(with_editor)));
  });

let calculate_page =
  History.Update.calculate(
    ~schedule_action=_ => (),
    ~is_edited=false,
    ~dynamics=true,
  );

let evaluate_hidden_tests = term => {
  let statics =
    Haz3lcore.CachedStatics.init_from_term(
      ~settings,
      ~is_dynamic_term=false,
      term,
    );

  switch (
    Evaluator.evaluate_and_limit(
      ~step_limit=1000000,
      ~env=Builtins.env_init,
      statics.elaborated,
    )
  ) {
  | StepLimitExceeded => fail("hidden tests ran out of steps")
  | LimitedCompleted((result, state)) =>
    ProgramResult.{
      result,
      state,
    }
  };
};

/* Some Probes tasks have all their tests in the visible editor. */
let tutorial_grading_jump =
  TestStore.with_clean_store(() => {
    open Test_SaveLeft;
    let i =
      List.findi_exn(TutorialSettings.lessons, ~f=(_, l: TutorialText.lesson) =>
        String.equal(l.title, "Probes / Task - Planting Bug")
      )
      |> fst;
    let current = (h: History.Model.t) =>
      switch (h.current.editors) {
      | Tutorial(m) => TutorialsMode.Model.get_current(m)
      | Exercises(_)
      | Config(_)
      | Scratch(_)
      | Documentation(_) => fail("expected tutorial")
      };
    let page =
      run(open_in(Tutorial) |> instructor_mode(false), lesson(i))
      |> calculate_page;
    let term = Tutorial.stitch_term(current(page).editors).hidden_tests.term;
    let result: EvalResult.Update.t =
      UpdateResult(ResultOk(evaluate_hidden_tests(term)));
    let graded =
      run(
        page,
        Editors(
          Tutorial(Tutorial(Editor(HiddenTests, ResultAction(result)))),
        ),
      )
      |> calculate_page;
    let model = current(graded);
    let actions = ref([]);
    let push = a =>
      Ui_effect.of_sync_fun(() => actions := [a, ...actions^], ());
    let globals = {
      ...graded.current.globals,
      inject_global: a => push(Page.Update.Globals(a)),
    };
    let view =
      Virtual_dom.Vdom.Node.div(
        TutorialMode.View.view(
          ~globals,
          ~signal=_ => Ui_effect.Ignore,
          ~inject=a => push(Page.Update.Editors(Tutorial(Tutorial(a)))),
          ~inject_explainthis=_ => Ui_effect.Ignore,
          ~selection=None,
          ~is_first=false,
          ~is_last=false,
          model,
        ),
      )
      |> H.unsafe_convert_exn;
    let rows = H.select(view, ~selector=".test-report");
    H.User_actions.click_on(List.nth_exn(rows, 1));
    let after = run_all(graded, List.rev(actions^));
    check(
      bool,
      "select visible test",
      true,
      Poly.equal(
        after.current.selection,
        Editors.Selection.Tutorial(Cell(YourImpl, MainEditor)),
      ),
    );
    check(
      bool,
      "move to clicked test",
      false,
      Haz3lcore.Zipper.equal(
        model.editors.your_impl.state.zipper,
        current(after).editors.your_impl.state.zipper,
      ),
    );
  });

let impl_grading_jump =
  TestStore.with_clean_store(() => {
    open Test_SaveLeft;
    module H = Virtual_dom_test_helpers.Node_helpers;
    let fib =
      List.findi_exn(ExerciseSettings.exercises, ~f=(_, spec) =>
        switch (spec) {
        | Code(s) => String.equal(s.title, "Recursive Fibonacci")
        | Derivation(_)
        | Theorem(_) => false
        }
      )
      |> fst;
    let code_model = (h: History.Model.t) =>
      switch (h.current.editors) {
      | Exercises(m) =>
        switch (ExercisesMode.Model.get_current(m)) {
        | Code(e) => e
        | Derivation(_)
        | Theorem(_) => fail("expected code")
        }
      | Scratch(_)
      | Documentation(_)
      | Config(_)
      | Tutorial(_) => fail("expected exercises")
      };
    let page =
      run_all(
        open_in(Exercises) |> instructor_mode(true),
        [exercise(fib), answer(`Code)],
      )
      |> calculate_page;
    let e = code_model(page);
    let term = CodeExercise.stitch_term(e.editors).hidden_tests.term;
    let inner = evaluate_hidden_tests(term);
    let graded =
      run(
        page,
        Editors(
          Exercises(
            Exercise(
              Editor(
                HiddenTests,
                ResultAction(UpdateResult(ResultOk(inner))),
              ),
            ),
          ),
        ),
      )
      |> calculate_page;
    let render_and_click =
        (~extra_event_fields=?, h: History.Model.t, ~selector, ~index) => {
      let actions = ref([]);
      let push = a =>
        Ui_effect.of_sync_fun(() => actions := actions^ @ [a], ());
      let globals = {
        ...h.current.globals,
        inject_global: a => push(Page.Update.Globals(a)),
      };
      let selection =
        switch (h.current.selection) {
        | Exercises(Code(s)) => Some(s)
        | Exercises(Derivation(_) | TheoremExercise(_))
        | Scratch(_)
        | Tutorial(_)
        | Configuration(_)
        | Assistant => None
        };
      let view =
        Virtual_dom.Vdom.Node.div(
          CodeExerciseMode.View.view(
            ~globals,
            ~signal=
              fun
              | MakeActive(s) =>
                push(Page.Update.MakeActive(Exercises(Code(s)))),
            ~inject=a => push(Page.Update.Editors(Exercises(Exercise(a)))),
            ~inject_explainthis=a => push(Page.Update.ExplainThis(a)),
            ~selection,
            code_model(h),
          ),
        )
        |> H.unsafe_convert_exn;
      let panel =
        H.select(view, ~selector=".cell")
        |> List.find_exn(~f=node =>
             String.is_substring(
               H.to_string_html(node),
               ~substring="Implementation Grading",
             )
           );
      let targets = H.select(panel, ~selector);
      H.User_actions.click_on(
        ~extra_event_fields?,
        List.nth_exn(targets, index),
      );
      actions^;
    };
    /* The row's jump would move keyboard focus away from the hint input. */
    let editing =
      run(
        graded,
        Editors(Exercises(Exercise(Instructor(EditingImplGrdRep)))),
      );
    let stopped = ref(false);
    let hint_actions =
      render_and_click(
        ~extra_event_fields=[
          (
            "stopPropagation",
            Js_of_ocaml.Js.Unsafe.inject(
              Js_of_ocaml.Js.wrap_callback(() => stopped := true),
            ),
          ),
        ],
        editing,
        ~selector="input.test-hint",
        ~index=0,
      );
    check(bool, "hint click stops before the row", true, stopped^);
    check(int, "hint click does not jump", 0, List.length(hint_actions));
    let hidden_zipper = h =>
      code_model(h).editors.hidden_tests.tests.state.zipper;
    let initial_zipper = hidden_zipper(graded);
    /* Clicking a row selects Hidden Tests and moves its caret to that test. */
    let row_actions =
      render_and_click(graded, ~selector=".test-report", ~index=1);
    check(
      bool,
      "row click emits an action",
      true,
      !List.is_empty(row_actions),
    );
    let after_row = run_all(graded, row_actions);
    check(
      bool,
      "row click selects HiddenTests",
      true,
      Poly.equal(
        after_row.current.selection,
        Editors.Selection.Exercises(Code(Cell(HiddenTests, MainEditor))),
      ),
    );
    check(
      bool,
      "row click moves HiddenTests caret",
      false,
      Haz3lcore.Zipper.equal(initial_zipper, hidden_zipper(after_row)),
    );
    /* Clicking a test bar segment also selects Hidden Tests and moves its caret. */
    let bar_actions =
      render_and_click(after_row, ~selector=".test-bar .segment", ~index=2);
    let after_bar = run_all(after_row, bar_actions);
    check(
      bool,
      "test bar click moves HiddenTests caret",
      false,
      Haz3lcore.Zipper.equal(
        hidden_zipper(after_row),
        hidden_zipper(after_bar),
      ),
    );
    /* Turning instructor mode off moves selection back to YourImpl. */
    let student = instructor_mode(false, after_bar);
    check(
      bool,
      "hiding HiddenTests returns selection to YourImpl",
      true,
      Poly.equal(
        student.current.selection,
        Editors.Selection.Exercises(Code(Cell(YourImpl, MainEditor))),
      ),
    );
    /* In student mode, clicking hidden test rows or bar segments does nothing. */
    check(
      int,
      "student row click is ignored",
      0,
      List.length(
        render_and_click(student, ~selector=".test-report", ~index=0),
      ),
    );
    check(
      int,
      "student test bar click is ignored",
      0,
      List.length(
        render_and_click(student, ~selector=".test-bar .segment", ~index=0),
      ),
    );
  });

let removed_cursor =
  TestStore.with_clean_store(() => {
    open Test_SaveLeft;
    let page = open_in(Exercises) |> instructor_mode(true);
    let count =
      switch (page.current.editors) {
      | Exercises(m) =>
        switch (ExercisesMode.Model.get_current(m)) {
        | Code(e) => List.length(e.editors.hidden_bugs)
        | Derivation(_)
        | Theorem(_) => fail("expected code")
        }
      | Scratch(_)
      | Documentation(_)
      | Config(_)
      | Tutorial(_) => fail("expected exercises")
      };
    check(bool, "mutants to delete", true, count > 0);
    let rec delete = (page, i) =>
      if (i >= 0) {
        let selected =
          run(
            page,
            MakeActive(Exercises(Code(Cell(HiddenBugs(i), MainEditor)))),
          );
        remaining_cursor(selected);
        let after =
          run(
            selected,
            Editors(
              Exercises(
                Exercise(Instructor(DeleteBuggyImplementation(i))),
              ),
            ),
          );
        remaining_cursor(after);
        delete(after, i - 1);
      };
    delete(page, count - 1);
  });

let tests = (
  "ExerciseGrades",
  [
    test_case(
      "click tutorial report with tests in the program",
      `Quick,
      tutorial_grading_jump,
    ),
    test_case("delete selected mutant", `Quick, removed_cursor),
    test_case(
      "click implementation grading row and bar",
      `Quick,
      impl_grading_jump,
    ),
    test_case(
      "hide selected tests",
      `Quick,
      hidden_cursor(
        Exercises,
        Exercises(Code(Cell(HiddenTests, MainEditor))),
      ),
    ),
    test_case(
      "hide selected lesson tests",
      `Quick,
      hidden_cursor(Tutorial, Tutorial(Cell(HiddenTests, MainEditor))),
    ),
    test_case(
      "hide selected tests on text-only lesson",
      `Quick,
      hidden_text_only_lesson_cursor,
    ),
    test_case(
      "student tests cannot earn implementation credit",
      `Quick,
      self_test,
    ),
    test_case("edit points with missing rows", `Quick, keep_hints),
    test_case("hints label tests", `Quick, hints_label_tests),
    test_case("no tests give a finite grade", `Quick, empty),
    test_case("only instructors see hidden problem sources", `Quick, visible),
  ]
  @ List.filter_map(
      Specs.specs,
      ~f=
        fun
        | Code(s) =>
          Some(test_case(s.title ++ " reference", `Slow, () => reference(s)))
        | Derivation(_)
        | Theorem(_) => None,
    )
  @ QuickAndSlow.law(
      ~quick=5,
      ~count=100,
      ~aims=[folds, own, surplus, holes, provided],
      "each panel and the total follow the Boolean exercise rubric",
      QCheck.make(~print, draw),
      rubric,
    ),
);
