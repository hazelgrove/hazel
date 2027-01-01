open Alcotest;
open Web;
module H = Virtual_dom_test_helpers.Node_helpers;

/* What leaves the screen is saved. Autosave saves only what is on screen, a
   second after the last edit, so nothing here waits for it (or runs it, but
   where a test says so): each test makes an edit and leaves at once. */

let with_clean_store = TestStore.with_clean_store;

let run = (m: History.Model.t, action: Page.Update.t): History.Model.t =>
  History.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action=_ => (),
    action,
    m,
  ).
    model;
let run_all = (m, actions) => List.fold(actions, ~init=m, ~f=run);

/* As on a page load: the slide each mode opens at first, unless stored. */
let open_in = (mode: Editors.Model.mode): History.Model.t => {
  Editors.StoreMode.save(mode);
  History.Model.load();
};

let mark = "zq";
let marked = String.is_substring(~substring=mark);

let paste: Page.Update.t = Globals(ActiveEditor(Paste(mark)));
let undo: Page.Update.t = Globals(Undo);
let redo: Page.Update.t = Globals(Redo);
let switch_mode = (mode): Page.Update.t => Editors(SwitchMode(mode));
let exercise = (i): Page.Update.t => Editors(Exercises(SwitchExercise(i)));
let lesson = (i): Page.Update.t => Editors(Tutorial(SwitchExercise(i)));
let slide = (i): Page.Update.t => Editors(Scratch(SwitchSlide(i)));

type part =
  | Scratchpads
  | Documentation
  | Lessons
  | Exercises
  | Configuration;

/* Whether what the store has of a part holds the mark. Lessons and exercises
   are read by their keys, as an export builds each one that has nothing
   stored. The quick suite samples exports in export_takes_what_is_stored
   and Test_ExportAll. The full suite checks every edit both ways. */
let in_store = (part): bool => {
  let slides = (prefix, (default_current, default_names)) => [
    ScratchMode.Persist.export_all(prefix, ~default_names, ~default_current),
  ];
  let at =
    List.filter_map(~f=key => HazelDB.kv_get(Store.key_to_string(key)));
  let stored =
    (
      switch (part) {
      | Scratchpads => slides("scratch", Editors.Store.scratch_defaults())
      | Documentation => slides("doc", Editors.Store.doc_defaults())
      | Lessons =>
        List.map(TutorialSettings.lessons, ~f=l => Store.Tutorial(l.id)) |> at
      | Exercises =>
        List.map(ExerciseSettings.exercises, ~f=spec =>
          Store.Exercise(ExercisesMode.Model.id_of_spec(spec))
        )
        |> at
      | Configuration => at([Store.Configuration])
      }
    )
    |> List.exists(~f=marked);
  if (!QuickAndSlow.is_quick_run) {
    let all =
      Export.mk_all(
        ~core_settings=Language.CoreSettings.on,
        ~instructor_mode=true,
        ~log="",
      );
    let exported =
      switch (part) {
      | Scratchpads => all.scratch
      | Documentation => all.documentation
      | Lessons => all.tutorial
      | Exercises => all.exercise
      | Configuration => all.configuration
      };
    check(
      bool,
      "the export agrees with the store",
      stored,
      marked(exported),
    );
  };
  stored;
};

let kind_of = (e: ExercisesMode.Model.exercise) =>
  switch (e) {
  | Code(_) => `Code
  | Derivation(_) => `Derivation
  | Theorem(_) => `Theorem
  };

let index_of_kind = kind =>
  List.findi_exn(ExerciseSettings.exercises, ~f=(_, spec) =>
    Poly.equal(
      kind,
      kind_of(
        ExercisesMode.Model.exercise_of_spec(
          ~settings=Language.CoreSettings.on,
          ~instructor_mode=true,
          spec,
        ),
      ),
    )
  )
  |> fst;

let answer = (kind): Page.Update.t =>
  MakeActive(
    Exercises(
      switch (kind) {
      | `Code => Code(Cell(YourImpl, MainEditor))
      | `Derivation => Derivation(InCell(Setup, MainEditor))
      | `Theorem => TheoremExercise(Lemmas(MainEditor))
      },
    ),
  );

let config_cell: Page.Update.t =
  MakeActive(Configuration(Cell(MainEditor)));
let lesson_cell: Page.Update.t =
  MakeActive(Tutorial(Cell(YourImpl, MainEditor)));

/* Edit after `enter`, then leave by `leave`: the edit is stored. */
let leaving_saves =
    (~mode, ~enter: list(Page.Update.t)=[], ~leave: Page.Update.t, part) =>
  with_clean_store(() => {
    let m = run_all(open_in(mode), enter);
    check(bool, "not there before", false, in_store(part));
    let _: History.Model.t = run_all(m, [paste, leave]);
    check(bool, "the edit is stored", true, in_store(part));
  });

let exercise_after = i =>
  exercise((i + 1) % List.length(ExerciseSettings.exercises));

let leaving_an_exercise = kind => {
  let i = index_of_kind(kind);
  leaving_saves(
    ~mode=Exercises,
    ~enter=[exercise(i), answer(kind)],
    ~leave=exercise_after(i),
    Exercises,
  );
};

/* The redo goes from a third exercise to the second, where the undo was made,
   and brings back the edit to the first: off screen before and after. */
let redo_elsewhere =
  with_clean_store(() => {
    let i = index_of_kind(`Code);
    let m =
      run_all(
        open_in(Exercises),
        [
          exercise(i),
          answer(`Code),
          paste,
          exercise(i + 1),
          undo,
          exercise(i + 2),
        ],
      );
    check(bool, "undone", false, in_store(Exercises));
    let _: History.Model.t = run(m, redo);
    check(bool, "redone", true, in_store(Exercises));
  });

/* Undo to before a slide was first opened leaves a placeholder for it, to be
   filled from the store: from the slide as undone, not as autosaved. */
let undo_past_opening =
  with_clean_store(() => {
    let name = List.nth_exn(snd(Editors.Store.doc_defaults()), 1);
    let stored = () =>
      ScratchMode.Persist.slide_key("doc", name)
      |> HazelDB.kv_get
      |> Option.exists(~f=marked);
    let m =
      run_all(open_in(Documentation), [paste, slide(1), paste, Save]);
    check(bool, "saved", true, stored());
    let _: History.Model.t = run_all(m, [undo, undo]);
    check(bool, "the undone edit is gone from the store", false, stored());
  });

/* Undoing the switch takes the second mode off the screen. */
let undo_of_a_mode_switch =
  with_clean_store(() => {
    let m =
      run_all(
        open_in(Documentation),
        [switch_mode(Tutorial), lesson_cell, paste, Save],
      );
    check(bool, "saved", true, in_store(Lessons));
    let _: History.Model.t = run_all(m, [undo, undo]);
    check(
      bool,
      "the undone edit is gone from the store",
      false,
      in_store(Lessons),
    );
  });

let undo_saves_only_what_changed =
  with_clean_store(() => {
    let key = ScratchMode.Persist.slide_key("scratch", "Scratchpad 1");
    let m =
      run_all(open_in(Scratch), [Editors(Scratch(AddSlide)), paste]);
    HazelDB.kv_save(key, mark);
    let _: History.Model.t = run(m, undo);
    check(option(string), "as it was", Some(mark), HazelDB.kv_get(key));
  });

let editing_does_not_save =
  with_clean_store(() => {
    let _: History.Model.t = run(open_in(Tutorial), paste);
    check(bool, "left to autosave", false, in_store(Lessons));
  });

/* The export takes everything from the store, so a setting changed a moment
   ago has to be there too. */
let export_saves_the_page =
  with_clean_store(() => {
    let m = open_in(Exercises);
    let before = m.current.globals.settings.core.statics;
    let _: History.Model.t =
      run_all(
        m,
        [Globals(Set(Statics)), Editors(Exercises(ExportSubmission))],
      );
    check(bool, "statics", !before, Settings.Store.load().core.statics);
  });

let scratchpads = (m: History.Model.t): ScratchMode.Model.t =>
  switch (m.current.editors) {
  | Scratch(m)
  | Documentation(m) => m
  | Tutorial(_)
  | Exercises(_)
  | Config(_) => fail("not on a slide")
  };

let slide_on_page = (m: History.Model.t): ScratchMode.Scratchpad.t => {
  let { scratchpads, current }: ScratchMode.Model.t = scratchpads(m);
  List.nth_exn(scratchpads, current);
};

let conversation = (m: History.Model.t): Agent.Model.t =>
  switch (slide_on_page(m).kind) {
  | Code({ agent, _ }) => agent
  | Drv(_) => fail("a derivation slide has no conversation")
  };

let conversation_text = (chat: Agent.Persistent.t): string =>
  Sexplib.Sexp.to_string(Agent.Persistent.sexp_of_t(chat));

/* Adds the text to the conversation on screen. */
let saying = (m: History.Model.t, text): Page.Update.t => {
  let chat_id = conversation(m).chat_system.current;
  Editors(
    Scratch(AgentAction(AppendSlashCommandOutput(chat_id, Notice(text)))),
  );
};
let say = (m: History.Model.t): History.Model.t => run(m, saying(m, mark));

/* Test_ExportAll has the lessons and the configuration. */
let export_takes_what_is_stored =
  with_clean_store(() => {
    Test_ExportAll.leave_out_lessons();
    let _: History.Model.t =
      run_all(
        open_in(Scratch),
        [
          paste,
          switch_mode(Documentation),
          MakeActive(Scratch(Cell(MainEditor))),
          paste,
          switch_mode(Exercises),
          exercise(index_of_kind(`Code)),
          answer(`Code),
          paste,
          Save,
        ],
      );
    let all = Test_ExportAll.export();
    check(bool, "the scratchpad", true, marked(all.scratch));
    check(bool, "the documentation slide", true, marked(all.documentation));
    check(bool, "the exercise", true, marked(all.exercise));
  });

/* Hiding the tab journals the page, but what is read back later (by an export,
   or on returning to a mode) is the store. */
let hidden_tab_then_export =
  with_clean_store(() => {
    let m = say(open_in(Scratch));
    HazelDB.kv_journal(() => Page.Store.save(m.current));
    Page.Store.save(m.current);
    check(bool, "the conversation is stored", true, in_store(Scratchpads));
  });

let toggle_instructor: Page.Update.t = Globals(Set(InstructorMode));

let instructor_mode = (on, m: History.Model.t) =>
  Bool.equal(m.current.globals.settings.instructor_mode, on)
    ? m : run(m, toggle_instructor);

/* The lesson is saved without its hidden tests while instructor mode is off;
   undoing the toggle brings them back, in the store too. */
let undo_of_instructor_toggle =
  with_clean_store(() => {
    let stored = () =>
      Store.key_to_string(
        Tutorial(List.nth_exn(TutorialSettings.lessons, 0).id),
      )
      |> HazelDB.kv_get
      |> Option.exists(~f=marked);
    let m =
      run_all(
        open_in(Tutorial) |> instructor_mode(true),
        [
          lesson(0),
          MakeActive(Tutorial(Cell(HiddenTests, MainEditor))),
          paste,
          lesson(1),
        ],
      );
    check(bool, "saved in instructor mode", true, stored());
    /* On screen, a lesson is recalculated, so it is not the same value. */
    let m =
      run_all(m, [toggle_instructor, lesson(0)])
      |> History.Update.calculate(
           ~schedule_action=_ => (),
           ~is_edited=true,
           ~dynamics=false,
         );
    let _: History.Model.t = run_all(m, [lesson(1), undo]);
    check(bool, "saved after undoing the toggle", true, stored());
  });

let spec_of = kind =>
  List.nth_exn(ExerciseSettings.exercises, index_of_kind(kind));
let stored_exercise = kind =>
  spec_of(kind)
  |> ExercisesMode.Model.id_of_spec
  |> (id => Store.key_to_string(Exercise(id)))
  |> HazelDB.kv_get
  |> Option.value(~default="");

/* An edit to each part of an exercise that only an instructor can edit. */
let instructor_edits = () => {
  let in_code = (pos): list(Page.Update.t) => [
    MakeActive(Exercises(Code(Cell(pos, MainEditor)))),
    paste,
  ];
  let in_derivation = (pos): list(Page.Update.t) => [
    MakeActive(Exercises(Derivation(InCell(pos, MainEditor)))),
    paste,
  ];
  let in_theorem = (pos): list(Page.Update.t) => [
    MakeActive(Exercises(TheoremExercise(pos))),
    paste,
  ];
  let goal =
    switch (spec_of(`Derivation)) {
    | Derivation(spec) =>
      DerivationExercise.Trees(List.length(spec.trees) - 1, Value)
    | Code(_)
    | Theorem(_) => fail("not a derivation exercise")
    };
  let code = (a): list(Page.Update.t) => [
    Editors(Exercises(Exercise(Instructor(a)))),
  ];
  let derivation = (a): list(Page.Update.t) => [
    Editors(Exercises(Derivation(Instructor(a)))),
  ];
  let theorem = (a): list(Page.Update.t) => [
    Editors(Exercises(TheoremExercise(Instructor(a)))),
  ];
  [
    ("prelude", `Code, in_code(Prelude)),
    ("solution", `Code, in_code(CorrectImpl)),
    ("hidden tests", `Code, in_code(HiddenTests)),
    ("mutant", `Code, in_code(HiddenBugs(0))),
    ("title", `Code, code(UpdateTitle(mark))),
    ("prompt", `Code, code(UpdatePrompt(mark))),
    ("derivation's prelude", `Derivation, in_derivation(Prelude)),
    ("derivation's goal", `Derivation, in_derivation(goal)),
    ("derivation's prompt", `Derivation, derivation(UpdatePrompt(mark))),
    ("theorem's prelude", `Theorem, in_theorem(Prelude(MainEditor))),
    ("statement", `Theorem, in_theorem(Theorem(MainEditor))),
    ("theorem's title", `Theorem, theorem(UpdateTitle(mark))),
    ("theorem's module", `Theorem, theorem(UpdateModuleName(mark))),
    ("theorem's prompt", `Theorem, theorem(UpdatePrompt(mark))),
  ];
};

/* Passing through an exercise with instructor mode off keeps the instructor's
   edits to it, which a student's export does not hold. */
let instructor_edits_survive_student_mode =
  with_clean_store(() =>
    List.iter(
      instructor_edits(),
      ~f=((name, kind, edit)) => {
        HazelDB.kv_clear();
        let i = index_of_kind(kind);
        let pass_through = [exercise(i), exercise_after(i)];
        let check = (what, expected, text) =>
          check(bool, name ++ " " ++ what, expected, marked(text));
        let m =
          run_all(
            open_in(Exercises) |> instructor_mode(true),
            [exercise(i)] @ edit @ pass_through,
          );
        let _: History.Model.t =
          run_all(m |> instructor_mode(false), pass_through);
        check("stored", true, stored_exercise(kind));
        let export =
          ExercisesMode.Store.export(~settings=Language.CoreSettings.on);
        check("not in a student's", false, export(~instructor_mode=false));
        check("in an instructor's", true, export(~instructor_mode=true));
        /* and after a reload, instructor mode shows it */
        let m = History.Model.load() |> instructor_mode(true);
        let _: History.Model.t = run_all(m, pass_through);
        check("still stored", true, stored_exercise(kind));
      },
    )
  );

/* The entry of an exercise that was opened and left, and after `edit`. */
let entry_after = (~edit=[], kind): ExercisesMode.Model.persistent_exercise => {
  HazelDB.kv_clear();
  let i = index_of_kind(kind);
  let _: History.Model.t =
    run_all(
      open_in(Exercises) |> instructor_mode(true),
      [exercise(i)] @ edit @ [exercise_after(i)],
    );
  ExercisesMode.Store.load_exercise(
    ~settings=Language.CoreSettings.on,
    ExercisesMode.Model.id_of_spec(spec_of(kind)),
    spec_of(kind),
    ~instructor_mode=true,
  );
};

let entry =
  testable(
    ExercisesMode.Model.pp_persistent_exercise,
    Poly.equal:
                (
                  ExercisesMode.Model.persistent_exercise,
                  ExercisesMode.Model.persistent_exercise
                ) =>
                bool,
  );

/* What only an instructor can edit is in the entry only if it was edited. */
let entries_hold_only_changes =
  with_clean_store(() => {
    let students = (e: ExercisesMode.Model.persistent_exercise) =>
      switch (e) {
      | PCode(e) => ExercisesMode.Model.PCode(CodeExercise.students_part(e))
      | PDerivation(e) => PDerivation(DerivationExercise.students_part(e))
      | PTheorem(e) => PTheorem(TheoremExerciseMode.Model.students_part(e))
      };
    let untouched = entry_after(`Code);
    check(entry, "opened and left", students(untouched), untouched);
    switch (
      entry_after(
        `Code,
        ~edit=[
          Editors(Exercises(Exercise(Instructor(UpdatePrompt(mark))))),
        ],
      )
    ) {
    | PCode(e) as edited =>
      check(option(string), "the prompt", Some(mark), e.prompt);
      check(
        entry,
        "and just that",
        students(edited),
        PCode({
          ...e,
          prompt: None,
        }),
      );
    | PDerivation(_)
    | PTheorem(_) => fail("not a code exercise")
    };
    let untouched = entry_after(`Derivation);
    check(entry, "a derivation", students(untouched), untouched);
    let untouched = entry_after(`Theorem);
    check(entry, "a theorem", students(untouched), untouched);
  });

/* The student answers, then the course staff correct every instructor field.
   Give the whole corrected records so adding a field requires a case here.
   Compare the cells by text, independent of cursors and node ids. */
let corrections_are_seen =
  with_clean_store(() => {
    let replace = (cell, text): list(Page.Update.t) => [
      cell,
      Globals(ActiveEditor(Select(All))),
      Globals(ActiveEditor(Paste(text))),
    ];
    let reload = (kind, edit, corrected) =>
      entry_after(kind, ~edit)
      |> ExercisesMode.Model.unpersist_exercise(
           ~settings=Language.CoreSettings.on,
           ~instructor_mode=false,
           corrected,
         );
    let text = (e: Haz3lcore.Editor.t) =>
      Haz3lcore.PersistentZipper.to_string(e.state.zipper);
    let code: CodeExercise.transitionary_spec = {
      id: Exercise.id_of(spec_of(`Code)),
      title: "New title",
      module_name: "NewModule",
      prompt: "New prompt",
      point_distribution: {
        test_validation: 3,
        mutation_testing: 4,
        impl_grading: 5,
      },
      prelude: "1",
      correct_impl: "2",
      your_tests: {
        tests: "3",
        required: 7,
        provided: 1,
      },
      your_impl: "4",
      hidden_bugs: [
        {
          impl: "5",
          hint: "New mutant hint",
        },
      ],
      hidden_tests: {
        tests: "6",
        hints: ["New hidden test hint"],
      },
      syntax_tests: [("New syntax hint", IsTailRecursive("f"))],
    };
    let exp = DerivationExercise.zipper_of_code(~root=Exp);
    let tests: Page.Update.t =
      MakeActive(Exercises(Code(Cell(YourTestsValidation, MainEditor))));
    switch (
      reload(
        `Code,
        replace(tests, "myTests") @ replace(answer(`Code), "myCode"),
        Code(CodeExercise.map(code, exp, exp)),
      )
    ) {
    | Code(e) =>
      check(
        testable(CodeExercise.pp_transitionary_spec, Poly.equal),
        "corrected code exercise with the student's tests and implementation",
        {
          ...code,
          your_tests: {
            ...code.your_tests,
            tests: "myTests",
          },
          your_impl: "myCode",
        },
        CodeExercise.map(e.editors, text, text),
      )
    | Derivation(_)
    | Theorem(_) => fail("not a code exercise")
    };
    let derivation: DerivationExercise.transitionary_spec = {
      id: Exercise.id_of(spec_of(`Derivation)),
      title: "New derivation",
      module_name: "NewDerivation",
      prompt: "New derivation prompt",
      max_points: 12,
      prelude: "7",
      setup: "8",
      rule_set: AL,
      trees: [
        Node(
          Just({
            jdmt: "9",
            starter: None,
            rule: None,
          }),
          [],
        ),
      ],
    };
    switch (
      reload(
        `Derivation,
        replace(answer(`Derivation), "mySetup"),
        Derivation(DerivationExercise.transition(derivation)),
      )
    ) {
    | Derivation(e) =>
      check(
        testable(DerivationExercise.pp_transitionary_spec, Poly.equal),
        "corrected derivation with the student's setup",
        {
          ...derivation,
          setup: "mySetup",
        },
        DerivationExercise.map(e.editors, text),
      )
    | Code(_)
    | Theorem(_) => fail("not a derivation exercise")
    };
  });

/* A file of a small saved state, but no documentation. */
let file_without_documentation = () => {
  let file =
    {
      ...Test_LivePage.small_export(Off),
      documentation: "",
    }
    |> Export.to_json
    |> Yojson.Safe.to_string;
  /* Not a color scheme, so the import applies no theme: that needs a
     document, which Node has not. */
  ConfigurationMode.StoreConfig.save((
    0,
    [
      (
        ConfigurationMode.Model.persistence_key(ColorScheme),
        Some(
          CellEditor.Model.from_persistent_zipper(
            ~root=Exp,
            Haz3lcore.PersistentZipper.of_text("1"),
          ),
        ),
      ),
    ],
  ));
  file;
};

/* What the file lacks stays as it was, with the edit made just before, and so
   does the mode. */
let import_all_keeps_what_the_file_lacks =
  with_clean_store(() => {
    let file = file_without_documentation();
    let m =
      run_all(
        open_in(Tutorial),
        [
          switch_mode(Documentation),
          MakeActive(Scratch(Cell(MainEditor))),
          paste,
          Globals(FinishImportAll(Some(file))),
        ],
      );
    check(
      string,
      "mode",
      "Documentation",
      Editors.Model.mode_string(m.current.editors),
    );
    check(bool, "the edit is stored", true, in_store(Documentation));
  });

let with_undo_and_redo = () => {
  let m = run_all(open_in(Documentation), [paste, slide(1), paste, undo]);
  check(bool, "something to undo", false, List.is_empty(m.undo_stack));
  check(bool, "something to redo", false, List.is_empty(m.redo_stack));
  m;
};

/* An undo entry does not hold what the store had, so an import cannot be
   undone in part: there is nothing left to undo or redo. */
let import_all_ends_the_undo_history =
  with_clean_store(() => {
    let file = file_without_documentation();
    let m = with_undo_and_redo();
    let m = run(m, Globals(FinishImportAll(Some(file))));
    check(int, "undo", 0, List.length(m.undo_stack));
    check(int, "redo", 0, List.length(m.redo_stack));
  });

let rejected_import_keeps_history =
  with_clean_store(() => {
    module Js = Js_of_ocaml.Js;
    let file =
      {
        ...Test_LivePage.small_export(Off),
        settings: "(",
      }
      |> Export.to_json
      |> Yojson.Safe.to_string;
    let before = with_undo_and_redo();
    let alerted = ref(false);
    let alert = Js.wrap_callback(_ => alerted := true);
    let after =
      FakePage.with_props(
        FakePage.window, [("alert", Js.Unsafe.inject(alert))], ()
        /* A refused import unwinds through History. Logged displays the
           alert and retains the page and its undo and redo stacks. */
        =>
          Logged.Update.update(
            ~import_log=_ => fail("refused file imported a log"),
            ~get_log_and=_ => (),
            ~schedule_action=_ => (),
            Globals(FinishImportAll(Some(file))),
            {
              current: before,
              future_log: [],
              past_log: [],
              replay_messages: [],
              replay_toggle: false,
            },
          ).
            model.
            current
        );
    check(bool, "rejection alert", true, alerted^);
    check(
      bool,
      "undo preserved",
      true,
      phys_equal(before.undo_stack, after.undo_stack),
    );
    check(
      bool,
      "redo preserved",
      true,
      phys_equal(before.redo_stack, after.redo_stack),
    );
  });

/* A share link named like a scratchpad leaves that one alone. */
let share_link_keeps_the_scratchpad =
  with_clean_store(() => {
    let settings = Language.CoreSettings.on;
    let mine = "Scratchpad 1";
    let m = open_in(Scratch);
    let _: History.Model.t =
      run_all(m, [paste, switch_mode(Documentation)]);
    /* As the link is loaded or returned to, then saved */
    let follow = text => {
      let loaded =
        Editors.Store.load_scratch(~settings)
        |> ScratchMode.add_shared(~settings, ~name=mine, ~text);
      ScratchMode.Persist.save_current(~autosave=false, "scratch", loaded);
      (
        List.nth_exn(loaded.scratchpads, loaded.current).name,
        ScratchMode.Model.scratchpad_names(loaded),
      );
    };
    let stored = name =>
      HazelDB.kv_get(ScratchMode.Persist.slide_key("scratch", name))
      |> Option.value(~default="");
    let (first, names) = follow("1 + 2");
    check(string, "a name of its own", mine ++ " (shared)", first);
    check(bool, "mine is kept", true, marked(stored(mine)));
    let (again, names_again) = follow("1 + 2");
    check(string, "the reload opens it", first, again);
    check(list(string), "the reload adds nothing", names, names_again);
    let (other, _) = follow("3 + 4");
    check(string, "another text", mine ++ " (shared 2)", other);
    let conversation = mine ++ ":agent";
    let loaded =
      Editors.Store.load_scratch(~settings)
      |> ScratchMode.add_shared(~settings, ~name=conversation, ~text="5");
    check(
      string,
      "not the key of a conversation",
      conversation ++ " (shared)",
      List.nth_exn(loaded.scratchpads, loaded.current).name,
    );
    let loaded =
      Editors.Store.load_scratch(~settings)
      |> ScratchMode.add_shared(~settings, ~name="_meta", ~text="5");
    check(
      string,
      "not the key of the slide list",
      "_meta (shared)",
      List.nth_exn(loaded.scratchpads, loaded.current).name,
    );
  });

/* A share link's scratchpad would keep its conversation under the key of a
   scratchpad called "<name>:agent", so it takes another name. */
let share_link_keeps_the_text_at_its_conversation_key =
  with_clean_store(() => {
    let settings = Language.CoreSettings.on;
    let name = "A";
    let other = name ++ ":agent";
    let scratch = Editors.Store.load_scratch(~settings);
    let _: ScratchMode.Model.t =
      ScratchMode.add_shared(~settings, ~name="B", ~text="1 + 2", scratch)
      |> (
        m => {
          /* as renamed by hand */
          let renamed: ScratchMode.Model.t = {
            ...m,
            scratchpads:
              List.map(m.scratchpads, ~f=sp =>
                String.equal(sp.name, "B")
                  ? {
                    ...sp,
                    name: other,
                  }
                  : sp
              ),
          };
          ScratchMode.Persist.save_current(
            ~autosave=false,
            "scratch",
            renamed,
          );
          renamed;
        }
      );
    let stored = () =>
      HazelDB.kv_get(ScratchMode.Persist.slide_key("scratch", other));
    let before = stored();
    check(bool, "stored", true, Option.is_some(before));
    let loaded =
      Editors.Store.load_scratch(~settings)
      |> ScratchMode.add_shared(~settings, ~name, ~text="3 + 4");
    ScratchMode.Persist.save_current(~autosave=false, "scratch", loaded);
    check(option(string), "the text is kept", before, stored());
    check(
      string,
      "another name",
      name ++ " (shared)",
      List.nth_exn(loaded.scratchpads, loaded.current).name,
    );
  });

/* Answers the browser's prompts in turn. */
let answering = (answers: list(string), f) => {
  let left = ref(answers);
  let prompt = (_, _) =>
    switch (left^) {
    | [] => fail("asked once more than expected")
    | [answer, ...rest] =>
      left := rest;
      Js_of_ocaml.Js.some(Js_of_ocaml.Js.string(answer));
    };
  FakePage.with_props(
    FakePage.window,
    [
      (
        "prompt",
        Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.wrap_callback(prompt)),
      ),
    ],
    f,
  );
};

/* Slide `i` under another name, with no check of it */
let named = (m: History.Model.t, i: int, name: string): History.Model.t => {
  let { scratchpads, current }: ScratchMode.Model.t = scratchpads(m);
  let renamed = {
    ...List.nth_exn(scratchpads, i),
    name,
  };
  {
    ...m,
    current: {
      ...m.current,
      editors:
        Scratch({
          current,
          scratchpads: Util.ListUtil.put_nth(i, renamed, scratchpads),
        }),
    },
  };
};

/* An undo entry holds no conversation. While another mode is on screen, a
   slide's is stored under the name it had last. */
let undo_of_a_rename_after_a_mode_switch =
  with_clean_store(() => {
    let m = run_all(open_in(Scratch), [paste, Save]);
    let m =
      answering(["Renamed"], () => run(m, Editors(Scratch(RenameSlide))))
      |> say;
    let check = (what, name, m) => {
      check(string, what, name, slide_on_page(m).name);
      Agent.Persistent.persist(conversation(m))
      |> conversation_text
      |> marked
      |> check(bool, what ++ ": the conversation", true);
    };
    let back = run_all(m, [switch_mode(Documentation), undo]);
    check("undo of the switch", "Renamed", back);
    check("and of the rename", "Scratchpad 1", run(back, undo));
  });

/* A new name must not only differ from the others: the slide list, and each
   conversation, is stored under a key that a slide could be called. */
let slide_names_keep_the_keys_apart =
  with_clean_store(() => {
    let rename: Page.Update.t = Editors(Scratch(RenameSlide));
    let add: Page.Update.t = Editors(Scratch(AddSlide));
    let m = run_all(open_in(Scratch), [add]);
    let m =
      answering(
        ["_meta", "Scratchpad 1", "Scratchpad 1:agent", "Else:agent", "Mine"],
        () =>
        run(m, rename)
      );
    /* The name the prompt offers is accepted. */
    let m = answering(["Mine"], () => run(m, rename));
    Page.Store.save(m.current);
    check(
      list(string),
      "the names asked for again, and all slides after a reload",
      ["Scratchpad 1", "Mine"],
      ScratchMode.Model.scratchpad_names(scratchpads(History.Model.load())),
    );
    /* A name given by number is new in the same way. A slide can have such a
       name from before it was refused. */
    let m = named(m, 1, "Scratchpad 2:agent");
    check(
      list(string),
      "the number whose conversation has a slide's key is passed over",
      ["Scratchpad 1", "Scratchpad 2:agent", "Scratchpad 3"],
      ScratchMode.Model.scratchpad_names(scratchpads(run(m, add))),
    );
  });

/* Whether the conversation on screen, after a save and a reload, has the mark */
let conversation_after_reload = (m: History.Model.t) => {
  Page.Store.save(m.current);
  conversation(History.Model.load())
  |> Agent.Persistent.persist
  |> Agent.Persistent.sexp_of_t
  |> Sexplib.Sexp.to_string
  |> marked;
};

/* A slide called "<name>:agent" would have its text stored under the key of
   the conversation of "<name>", which is not written again after an undo, as
   it has not changed. The second name is for when the first is refused. */
let renamed_and_undone = (~renames: list(string), ()) => {
  let name = "Scratchpad 1";
  let m = say(open_in(Scratch));
  Page.Store.save(m.current);
  let rename = (m, to_) => {
    let m =
      answering([to_, "Other"], () =>
        run(m, Editors(Scratch(RenameSlide)))
      );
    Page.Store.save(m.current);
    m;
  };
  let m = List.fold(renames, ~init=m, ~f=rename);
  let m =
    List.fold(
      renames,
      ~init=m,
      ~f=(m, _) => {
        let m = run(m, undo);
        Page.Store.save(m.current);
        m;
      },
    );
  check(
    list(string),
    "the name is back",
    [name],
    ScratchMode.Model.scratchpad_names(scratchpads(m)),
  );
  check(
    bool,
    "the conversation is there",
    true,
    conversation_after_reload(m),
  );
};

/* As while the model speaks. */
let busy = (~seq=1, m: History.Model.t): History.Model.t => {
  let agent = conversation(m);
  let { scratchpads, current }: ScratchMode.Model.t = scratchpads(m);
  let on_screen = List.nth_exn(scratchpads, current);
  let on_screen =
    switch (on_screen.kind) {
    | Code({ editor, _ }) => {
        ...on_screen,
        kind:
          Code({
            editor,
            agent: {
              ...agent,
              awaiting_response: Some(agent.chat_system.current),
              main_llm_seq: seq,
            },
          }),
      }
    | Drv(_) => on_screen
    };
  {
    ...m,
    current: {
      ...m.current,
      editors:
        Scratch({
          current,
          scratchpads: Util.ListUtil.put_nth(current, on_screen, scratchpads),
        }),
    },
  };
};

/* While a conversation goes on, autosave stores it only every 10 s; leaving
   the slide, after which autosave no longer sees it, stores all of it. */
let leaving_a_busy_conversation =
  with_clean_store(() => {
    let stored = () =>
      HazelDB.kv_get(
        ScratchMode.Persist.agent_key("scratch", "Scratchpad 1"),
      )
      |> Option.exists(~f=marked);
    let m = open_in(Scratch) |> busy;
    Page.Store.save(m.current);
    let m = say(m);
    Page.Store.save(~autosave=true, m.current);
    check(bool, "left to a later autosave", false, stored());
    let _: History.Model.t = run(m, Editors(Scratch(AddSlide)));
    check(bool, "stored on leaving", true, stored());
  });

let mode_menu_value = (m: History.Model.t): option(string) => {
  let menu =
    Editors.View.top_bar(
      ~globals=m.current.globals,
      ~inject=_ => Ui_effect.Ignore,
      ~editors=m.current.editors,
    )
    |> H.unsafe_convert_exn
    |> H.select_first_exn(~selector=".mode-name select");
  switch (menu) {
  | Element({ string_properties, _ }) =>
    List.Assoc.find(string_properties, "value", ~equal=String.equal)
  | Text(_)
  | Widget => None
  };
};

let mode_menu_follows_undo =
  with_clean_store(() => {
    let m = run(open_in(Scratch), switch_mode(Documentation));
    check(
      option(string),
      "after the switch",
      Some("Documentation"),
      mode_menu_value(m),
    );
    check(
      option(string),
      "after undo",
      Some("Scratch"),
      mode_menu_value(run(m, undo)),
    );
  });

/* The law: whatever one does, the page and the store hold what was last seen, as
   of the point in the undo history that one is at. A slide, lesson or exercise
   that is off screen is stored with its last text; undo and redo go back to the
   place and the slides there were; and as they take back only what is in the
   program, no reply in a slide's conversation is ever lost, and the panels stay
   as they are. */
module Law = {
  type place =
    | Slide(string, string) // by key prefix and name
    | Lesson(int)
    | Exercise(int);

  /* `GoTo` stays in the mode. What does not apply is passed over: undo with
     nothing to undo, or going to where one is. */
  [@deriving show({ with_path: false })]
  type step =
    | Edit(int)
    | GoTo(int)
    | Undo
    | Redo
    | Save
    | Add(ScratchMode.Update.new_slide_kind)
    | Rename(string)
    | Delete
    | Reply
    | Panel(Settings.Update.t)
    | GoToMode(EditorMode.t);

  /* The slides are few, so that steps often come back to one. */
  let steps = (~quick) => {
    open QCheck.Gen;
    let edit = map(n => Edit(n), int_bound(99));
    let step =
      oneof_weighted([
        (6, edit),
        (6, map(i => GoTo(i), int_bound(2))),
        (6, return(Undo)),
        (4, return(Redo)),
        (1, return(Save)),
        (3, return(Reply)),
        (2, return(Delete)),
        /* few names, so that one takes a name that another had */
        (
          2,
          map(name => Rename(name), oneof_list(["A", "B", "Scratchpad 1"])),
        ),
        (
          2,
          map(
            action => Panel(action),
            oneof_list(
              Settings.Update.[
                Sidebar(ToggleShow),
                ContextInspector,
                ShowDebugPanel,
                AutoprobeMode,
              ],
            ),
          ),
        ),
        (
          2,
          map(
            kind => Add(kind),
            oneof_list(ScratchMode.Update.[NewCode, NewDrv]),
          ),
        ),
        (
          2,
          map(
            (mode: EditorMode.t) => GoToMode(mode),
            oneof_list(
              EditorMode.[Scratch, Documentation, Tutorial, Exercises],
            ),
          ),
        ),
      ]);
    /* What the law is most about, which few steps drawn one by one have: a redo
       elsewhere than the undo, of an edit to a third place. */
    let redo_elsewhere = {
      let* i = int_bound(2);
      let* change = edit;
      let* before = list_size(int_bound(3), step);
      let+ after = list_size(int_bound(3), step);
      before
      @ [
        GoTo(i),
        change,
        GoTo((i + 1) mod 3),
        Undo,
        GoTo((i + 2) mod 3),
        Redo,
      ]
      @ after;
    };
    /* Cross a reply and a panel change in both directions. */
    let across_reply = {
      let* change = edit;
      let+ i = int_bound(2);
      [
        GoTo(i),
        change,
        Reply,
        GoTo((i + 1) mod 3),
        Undo,
        Panel(Sidebar(ToggleShow)),
        Redo,
        Reply,
        Delete,
        Undo,
      ];
    };
    /* Deleting the only Scratch slide reuses its name immediately. */
    let replace_only = {
      let+ change = edit;
      [GoToMode(Scratch), change, Reply, Delete, Reply, Undo, Redo, Undo];
    };
    QCheck.make(
      ~print=QCheck.Print.list(show_step),
      ~shrink=QCheck.Shrink.list,
      quick
        ? oneof([across_reply, replace_only])
        : oneof_weighted([
            (1, replace_only),
            (1, across_reply),
            (2, redo_elsewhere),
            (1, list_size(int_range(1, 25), step)),
          ]),
    );
  };

  let settings = Language.CoreSettings.on;

  /* One exercise of each kind */
  let exercises =
    lazy(List.map([`Code, `Derivation, `Theorem], ~f=index_of_kind));

  let key = place =>
    switch (place) {
    | Slide(prefix, name) => ScratchMode.Persist.slide_key(prefix, name)
    | Lesson(i) =>
      Store.key_to_string(
        Tutorial(List.nth_exn(TutorialSettings.lessons, i).id),
      )
    | Exercise(i) =>
      Store.key_to_string(
        Exercise(
          ExercisesMode.Model.id_of_spec(
            List.nth_exn(ExerciseSettings.exercises, i),
          ),
        ),
      )
    };

  let slide_text = (slide: ScratchMode.Scratchpad.t) =>
    switch (slide.kind) {
    | Code({ editor, _ }) => CellEditor.Model.to_string(editor)
    | Drv(m) => DerivationExerciseMode.Model.persist(m).setup.backup_text
    };
  let lesson_text = (m: TutorialMode.Model.t) =>
    Haz3lcore.PersistentZipper.to_string(m.editors.your_impl.state.zipper);
  let exercise_text = (e: ExercisesMode.Model.exercise) =>
    switch (e) {
    | Code(m) => Haz3lcore.Editor.Model.to_string(m.editors.your_impl)
    | Derivation(m) => Haz3lcore.Editor.Model.to_string(m.editors.setup)
    | Theorem(m) => CellEditor.Model.to_string(m.cells.lemmas)
    };

  let load = place =>
    switch (place) {
    | Slide(prefix, name) =>
      ScratchMode.Persist.load_scratchpad(~settings, prefix, name)
      |> slide_text
    | Lesson(i) =>
      let lesson = List.nth_exn(TutorialSettings.lessons, i);
      TutorialsMode.Store.load_exercise(lesson.id, ~default=() => [])
      |> TutorialMode.Model.unpersist(
           ~settings,
           ~instructor_mode=false,
           _,
           Lazy.force(lesson.spec),
         )
      |> lesson_text;
    | Exercise(i) =>
      let spec = List.nth_exn(ExerciseSettings.exercises, i);
      ExercisesMode.Store.load_exercise(
        ~settings,
        ExercisesMode.Model.id_of_spec(spec),
        spec,
        ~instructor_mode=false,
      )
      |> ExercisesMode.Model.unpersist_exercise(
           ~settings,
           ~instructor_mode=false,
           spec,
         )
      |> exercise_text;
    };

  /* The text one would find on returning to `place`. Kept by what is stored,
     as reading it takes long and most steps change little. */
  let texts = Hashtbl.create((module String));
  let stored = (place): string => {
    let data = HazelDB.kv_get(key(place)) |> Option.value(~default="");
    Hashtbl.find_or_add(texts, key(place) ++ " " ++ data, ~default=() =>
      load(place)
    );
  };

  let slide_on_screen =
      (prefix, { scratchpads, current }: ScratchMode.Model.t) => {
    let slide = List.nth_exn(scratchpads, current);
    (Slide(prefix, slide.name), slide_text(slide));
  };
  let on_screen = (m: History.Model.t): (place, string) =>
    switch (m.current.editors) {
    | Scratch(m) => slide_on_screen("scratch", m)
    | Documentation(m) => slide_on_screen("doc", m)
    | Tutorial(m) => (
        Lesson(m.current),
        lesson_text(TutorialsMode.Model.get_current(m)),
      )
    | Exercises(m) => (
        Exercise(m.current),
        ExercisesMode.Model.get_current(m) |> exercise_text,
      )
    | Config(_) => fail("the law does not go to Configuration")
    };

  /* The cell of what is on screen whose text the law reads */
  let cell = (m: History.Model.t): Page.Update.t => {
    let of_slide =
        ({ scratchpads, current }: ScratchMode.Model.t): Page.Update.t =>
      switch (List.nth_exn(scratchpads, current).kind) {
      | Code(_) => MakeActive(Scratch(Cell(MainEditor)))
      | Drv(_) => MakeActive(Scratch(Drv(InCell(Setup, MainEditor))))
      };
    switch (m.current.editors) {
    | Scratch(m)
    | Documentation(m) => of_slide(m)
    | Tutorial(_) => lesson_cell
    | Exercises(m) => answer(kind_of(ExercisesMode.Model.get_current(m)))
    | Config(_) => config_cell
    };
  };

  /* What was last seen in a place. A slide that is renamed is still the same,
     and one that takes the name of another is not, so each has a number. */
  type seen = {
    number: int,
    place,
    text: string,
  };
  /* Everything seen, and the place on screen. */
  type view = {
    seen: list(seen),
    here: place,
  };
  /* The page, with what was last seen: now, and at each entry of the page's undo
     and redo stacks. A reply, with the number of its slide, is in no history. */
  type t = {
    page: History.Model.t,
    now: view,
    undo: list(view),
    redo: list(view),
    replies: list((int, string)),
    next: int,
  };

  let is_at = (place, seen) => Poly.equal(seen.place, place);

  let start = steps => {
    HazelDB.kv_clear();
    let visits = mode => List.mem(steps, GoToMode(mode), ~equal=Poly.equal);
    let documentation = ["One", "Two", "Three"];
    List.iteri(documentation, ~f=(i, name) =>
      TestStore.save_code_slide("doc", name, Int.to_string(i))
    );
    ScratchMode.Persist.save_meta(
      "doc",
      {
        current: 0,
        names: documentation,
      },
    );
    let places =
      [Slide("scratch", "Scratchpad 1")]
      @ List.map(documentation, ~f=name => Slide("doc", name))
      @ (visits(Tutorial) ? List.init(3, ~f=i => Lesson(i)) : [])
      @ (
        visits(Exercises)
          ? List.map(Lazy.force(exercises), ~f=i => Exercise(i)) : []
      );
    let page = open_in(Documentation);
    {
      page,
      now: {
        seen:
          List.mapi(places, ~f=(number, place) =>
            {
              number,
              place,
              text: stored(place),
            }
          ),
        here: fst(on_screen(page)),
      },
      undo: [],
      redo: [],
      replies: [],
      next: List.length(places),
    };
  };

  /* `known` tells what becomes of what was seen before by the action itself. */
  let act = (~known=Fn.id, ~step=?, t: t, action): t => {
    let page = run(t.page, action);
    let (here, text) = on_screen(page);
    let before = known(t.now.seen);
    let seen =
      List.exists(before, ~f=is_at(here))
        ? List.map(before, ~f=s =>
            is_at(here, s)
              ? {
                ...s,
                text,
              }
              : s
          )
        : before
          @ [
            {
              number: t.next,
              place: here,
              text,
            },
          ];
    let historic = !phys_equal(page.undo_stack, t.page.undo_stack);
    if (Option.exists(step, ~f=expected => !Bool.equal(expected, historic))) {
      QCheck.Test.fail_reportf(
        "wrong history step for %s",
        Page.Update.show(action),
      );
    };
    {
      ...t,
      page,
      now: {
        seen,
        here,
      },
      undo: historic ? [t.now, ...t.undo] : t.undo,
      redo: historic ? [] : t.redo,
      next: t.next + 1,
    };
  };

  let settings_of = (m: History.Model.t) =>
    Settings.Store.serialize(m.current.globals.settings);

  /* To `now`, which was seen before */
  let travel = (t: t, action, ~now, ~undo, ~redo): t => {
    let page = run(t.page, action);
    if (!String.equal(settings_of(page), settings_of(t.page))) {
      QCheck.Test.fail_report("a panel changed");
    };
    {
      ...t,
      page,
      now,
      undo,
      redo,
    };
  };

  /* Panels and replies leave both histories untouched. */
  let outside_history = (t, action) => {
    let after = act(~step=false, t, action);
    if (!phys_equal(t.page.redo_stack, after.page.redo_stack)) {
      QCheck.Test.fail_reportf(
        "changed history: %s",
        Page.Update.show(action),
      );
    };
    after;
  };

  let take = (t: t, step): t =>
    switch (step) {
    | Edit(n) =>
      act(
        act(t, cell(t.page)),
        Globals(ActiveEditor(Paste(Int.to_string(n)))),
      )
    | Undo =>
      switch (t.undo) {
      | [] => t
      | [now, ...rest] =>
        travel(t, undo, ~now, ~undo=rest, ~redo=[t.now, ...t.redo])
      }
    | Redo =>
      switch (t.redo) {
      | [] => t
      | [now, ...rest] =>
        travel(t, redo, ~now, ~undo=[t.now, ...t.undo], ~redo=rest)
      }
    | Save => act(t, Save)
    | Panel(action) => outside_history(t, Globals(Set(action)))
    | GoTo(i) =>
      switch (t.page.current.editors) {
      | Scratch({ scratchpads, _ })
      | Documentation({ scratchpads, _ }) =>
        act(t, slide(i % List.length(scratchpads)))
      | Tutorial(_) => act(t, lesson(i))
      | Exercises(_) =>
        act(t, exercise(List.nth_exn(Lazy.force(exercises), i)))
      | Config(_) => t
      }
    | Add(kind) =>
      switch (t.now.here) {
      | Slide(_) =>
        let add: ScratchMode.Update.t =
          switch (kind) {
          | NewCode => AddSlide
          | NewDrv => AddDrvSlide
          };
        answering(["New " ++ Int.to_string(t.next)], () =>
          act(~step=true, t, Editors(Scratch(add)))
        );
      | Lesson(_)
      | Exercise(_) => t
      }
    | Rename(first) =>
      switch (t.now.here) {
      | Slide(prefix, current) =>
        /* A name belonging to another slide prompts again. */
        let taken =
          !String.equal(first, current)
          && List.exists(t.now.seen, ~f=is_at(Slide(prefix, first)));
        let name = taken ? "Retry " ++ Int.to_string(t.next) : first;
        let known =
          List.map(~f=s =>
            is_at(t.now.here, s)
              ? {
                ...s,
                place: Slide(prefix, name),
              }
              : s
          );
        answering([first, name], () =>
          act(~known, ~step=true, t, Editors(Scratch(RenameSlide)))
        );
      | Lesson(_)
      | Exercise(_) => t
      }
    | Delete =>
      switch (t.now.here) {
      | Slide(_) =>
        let known = List.filter(~f=s => !is_at(t.now.here, s));
        /* asked for if the only documentation slide goes */
        answering(["A"], () =>
          act(~known, ~step=true, t, Editors(Scratch(DeleteSlide)))
        );
      | Lesson(_)
      | Exercise(_) => t
      }
    | Reply =>
      let reply = Printf.sprintf("reply %d.", t.next);
      let slide = List.find_exn(t.now.seen, ~f=is_at(t.now.here));
      switch (slide.place) {
      | Slide(_)
          when
            switch (slide_on_page(t.page).kind) {
            | Code(_) => true
            | Drv(_) => false
            } => {
          ...outside_history(t, saying(t.page, reply)),
          replies: [(slide.number, reply), ...t.replies],
        }
      | Slide(_)
      | Lesson(_)
      | Exercise(_) => t
      };
    | GoToMode(mode) =>
      String.equal(
        Editors.Model.mode_string(t.page.current.editors),
        EditorMode.show(mode),
      )
        ? t : act(t, switch_mode(mode))
    };

  /* The conversation one would find on returning to a slide, or has there */
  let chat = (page, ~is_here, prefix, name): string =>
    (
      is_here
        ? switch (slide_on_page(page).kind) {
          | Code(c) => Some(Agent.Persistent.persist(c.agent))
          | Drv(_) => None
          }
        : ScratchMode.Persist.load_agent(prefix, name)
    )
    |> Option.value_map(~default="", ~f=conversation_text);

  let slides_seen = (prefix, seen) =>
    List.filter_map(seen, ~f=({ place, _ }) =>
      switch (place) {
      | Slide(p, name) when String.equal(p, prefix) => Some(name)
      | Slide(_)
      | Lesson(_)
      | Exercise(_) => None
      }
    );

  /* History returns to the same place and the same set of slides. */
  let same_place = ({ page, now: { seen, here }, _ }: t, on_page) => {
    if (!Poly.equal(on_page, here)) {
      QCheck.Test.fail_reportf("at %s and not %s", key(on_page), key(here));
    };
    switch (here) {
    | Slide(prefix, _) =>
      let names = ScratchMode.Model.scratchpad_names(scratchpads(page));
      if (!List.equal(String.equal, names, slides_seen(prefix, seen))) {
        QCheck.Test.fail_reportf(
          "the slides are %s",
          String.concat(~sep=", ", names),
        );
      };
    | Lesson(_)
    | Exercise(_) => ()
    };
  };

  /* Every program is as last seen at this point in its history. */
  let same_text = ({ now: { seen, here }, _ }: t, text) => {
    List.iter(
      seen,
      ~f=({ place, text: last_seen, _ }) => {
        let is_here = Poly.equal(place, here);
        let found = is_here ? text : stored(place);
        if (!String.equal(found, last_seen)) {
          QCheck.Test.fail_reportf(
            "%s\nlast seen: %S\nfound: %S",
            key(place),
            last_seen,
            found,
          );
        };
      },
    );
  };

  /* Every reply belongs to exactly its own slide, even after name reuse. */
  let same_replies = ({ page, now: { seen, here }, replies, _ }: t) =>
    List.iter(seen, ~f=({ number, place, _ }) =>
      switch (place) {
      | Slide(prefix, name) =>
        let is_here = Poly.equal(here, place);
        let contents = chat(page, ~is_here, prefix, name);
        List.iter(replies, ~f=((slide, substring)) =>
          if (!
                Bool.equal(
                  String.is_substring(contents, ~substring),
                  slide == number,
                )) {
            QCheck.Test.fail_reportf(
              "wrong replies at %s for %s",
              key(place),
              substring,
            );
          }
        );
      | Lesson(_)
      | Exercise(_) => ()
      }
    );

  let check = (t: t) => {
    let (place, text) = on_screen(t.page);
    same_place(t, place);
    same_text(t, text);
    same_replies(t);
  };

  let holds = steps => {
    let yes = Js_of_ocaml.Js.(wrap_callback(_ => _true));
    FakePage.with_props(
      FakePage.window,
      [("confirm", Js_of_ocaml.Js.Unsafe.inject(yes))],
      () => {
        let _: t =
          List.fold(
            steps,
            ~init=start(steps),
            ~f=(t, step) => {
              let t = take(t, step);
              check(t);
              t;
            },
          );
        ();
      },
    );
    HazelDB.kv_clear();
    true;
  };

  let tests =
    QuickAndSlow.law(
      ~quick=4,
      ~count=200,
      ~parts=16,
      ~slow_cases=steps(~quick=false),
      "undo restores programs and places while replies and panels stay current",
      steps(~quick=true),
      holds,
    );
};

/* The law for conversations, which renaming can lose: after a save, the store
   has all of each one that the page holds. */
module ConversationLaw = {
  [@deriving show({ with_path: false })]
  type step =
    | Say
    | Rename(string)
    | Add
    | GoTo(int)
    | Undo
    | Redo;

  /* Mostly renaming and undo, among a few names. */
  let steps = {
    open QCheck.Gen;
    let step =
      oneof_weighted([
        (
          6,
          map(
            name => Rename(name),
            oneof_list(["Mine", "Scratchpad 1:agent"]),
          ),
        ),
        (6, return(Undo)),
        (1, return(Redo)),
        (1, return(Say)),
        (1, return(Add)),
        (1, map(i => GoTo(i), int_bound(1))),
      ]);
    QCheck.make(
      ~print=QCheck.Print.list(show_step),
      ~shrink=QCheck.Shrink.list,
      list_size(int_range(1, 10), step),
    );
  };

  /* Types `answer` into the prompt, and cancels if asked again. */
  let renaming = (m, answer) => {
    let asked = ref(false);
    let prompt = (_, _) =>
      if (asked^) {
        Js_of_ocaml.Js.null;
      } else {
        asked := true;
        Js_of_ocaml.Js.some(Js_of_ocaml.Js.string(answer));
      };
    FakePage.with_props(
      FakePage.window,
      [
        (
          "prompt",
          Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.wrap_callback(prompt)),
        ),
      ],
      () =>
      run(m, Editors(Scratch(RenameSlide)))
    );
  };

  let take = (m: History.Model.t, step) =>
    switch (step) {
    | Say => say(m)
    | Rename(name) => renaming(m, name)
    | Add => run(m, Editors(Scratch(AddSlide)))
    | GoTo(i) => run(m, slide(i % List.length(scratchpads(m).scratchpads)))
    | Undo => List.is_empty(m.undo_stack) ? m : run(m, undo)
    | Redo => List.is_empty(m.redo_stack) ? m : run(m, redo)
    };

  let said = (agent: Agent.Persistent.t) =>
    agent
    |> Agent.Persistent.sexp_of_t
    |> Sexplib.Sexp.to_string
    |> String.substr_index_all(~pattern=mark, ~may_overlap=false)
    |> List.length;

  let check = (m: History.Model.t) =>
    List.iter(scratchpads(m).scratchpads, ~f=sp =>
      switch (sp.kind) {
      | Code({ agent, _ }) =>
        let held = said(Agent.Persistent.persist(agent));
        let stored =
          ScratchMode.Persist.load_agent("scratch", sp.name)
          |> Option.value_map(~f=said, ~default=0);
        if (held != stored) {
          QCheck.Test.fail_reportf(
            "%s: %d messages in the page, %d in the store",
            sp.name,
            held,
            stored,
          );
        };
      | Drv(_) => ()
      }
    );

  let save = (m: History.Model.t) => {
    Page.Store.save(m.current);
    m;
  };

  let holds = steps => {
    HazelDB.kv_clear();
    /* There is a conversation from the start. */
    let _: History.Model.t =
      List.fold(
        steps,
        ~init=save(say(open_in(Scratch))),
        ~f=(m, step) => {
          let m = save(take(m, step));
          check(m);
          m;
        },
      );
    HazelDB.kv_clear();
    true;
  };

  let tests =
    QuickAndSlow.law(
      ~quick=20,
      ~count=300,
      "every conversation is stored",
      steps,
      holds,
    );
};

module ProofCorrections = {
  open DerivationExercise;
  module M = DerivationExerciseMode.Model;

  let cases = {
    open QCheck;
    let few = cell => list_size(Gen.int_bound(4), cell);
    pair(few(int_bound(9)), few(option(int_bound(9))));
  };

  let goal: pos = Trees(0, Value);
  let premise = (i): pos => Trees(0, Children(i, Value));
  let cell = text => zipper_of_code(text, ~root=Drv(Exp));
  let editor = text =>
    Haz3lcore.Editor.Model.mk(~root=Drv(Exp), cell(text));
  let put = (pos, text, eds) =>
    put_main_editor(~selection=pos, eds, editor(text));

  let proof = (blank: transitionary_spec, extra, goal, premises) => {
    let tree = (jdmt, children): tree(abbr(deduction(string))) =>
      Node(
        Just({
          jdmt,
          starter: None,
          rule: None,
        }),
        children,
      );
    let leaves = List.map(~f=s => tree(s, []));
    {
      ...blank,
      trees: leaves(extra) @ [tree(goal, leaves(premises))],
    };
  };

  let write = (eds, edits, added) => {
    let eds =
      List.foldi(edits, ~init=eds, ~f=(i, eds, edit) =>
        switch (edit) {
        | None => eds
        | Some(n) => put(premise(i), n == 0 ? "" : Int.to_string(n), eds)
        }
      );
    /* Match the displaced starter exactly whenever there is one. */
    let eds =
      add_premise(eds, ~pos=goal, ~index=0) |> put(premise(0), "10");
    List.foldi(added, ~init=eds, ~f=(i, eds, n) =>
      add_abbr(eds, ~index=i) |> put(Trees(i, Value), Int.to_string(n))
    );
  };

  let reload = (spec, model) => {
    let work =
      model
      |> M.persist_exercise
      |> students_part
      |> Saved.sexp_of_t
      |> Saved.t_of_sexp;
    M.unpersist_exercise(
      ~settings=Language.CoreSettings.on,
      ~instructor_mode=false,
      work,
      spec,
    );
  };

  let open_proof = spec =>
    M.of_spec(
      ~settings=Language.CoreSettings.on,
      ~instructor_mode=false,
      spec,
    );

  let contents = spec =>
    positioned_editors(spec)
    |> List.map(~f=((pos, z)) =>
         (show_pos(pos), Haz3lcore.PersistentZipper.to_string(z))
       );

  /* A correction follows each untouched premise through insertions and
     a second save, while new cells and edits keep their written text. */
  let corrected_proof = ((added, edits)) => {
    let blank = blank_spec(~title="D", ~module_name="D") |> map(_, _ => "");
    let premises = base =>
      List.mapi(edits, ~f=(i, _) => Int.to_string(i + base));
    let spec = transition(proof(blank, [], "1", premises(10)));
    let start = open_proof(spec);
    let work = {
      ...start,
      editors: write(start.editors, edits, added),
    };
    let current = transition(proof(blank, [], "8", premises(20)));
    let after = reload(spec, work) |> reload(current);
    let answers =
      List.mapi(edits, ~f=(i, edit) =>
        switch (edit) {
        | None => Int.to_string(i + 20)
        | Some(0) => ""
        | Some(n) => Int.to_string(n)
        }
      );
    let extra = List.map(added, ~f=Int.to_string);
    let expected = transition(proof(blank, extra, "8", ["10", ...answers]));
    check(
      list(pair(string, string)),
      "corrected_proof",
      contents(expected),
      contents(map(after.editors, e => e.state.zipper)),
    );
    true;
  };

  /* Lifting a starter into an abbreviation moves it. Inlining the
     abbreviation makes a separate copy with the student's current text. */
  let copied_premise = () => {
    let blank = blank_spec(~title="D", ~module_name="D") |> map(_, _ => "");
    let spec = transition(proof(blank, [], "1", ["2"]));
    let start = open_proof(spec);
    let editors =
      start.editors
      |> pop_premise(~pos=premise(0))
      |> push_premise(~pos=Trees(1, Children(0, Value)));
    let after =
      reload(
        transition(proof(blank, [], "3", ["4"])),
        {
          ...start,
          editors,
        },
      );
    let expected = transition(proof(blank, ["4"], "3", ["2"]));
    check(
      list(pair(string, string)),
      "copied_premise",
      contents(expected),
      contents(map(after.editors, e => e.state.zipper)),
    );
  };

  let tests =
    QuickAndSlow.law(
      ~quick=4,
      ~count=200,
      "corrected_proof",
      cases,
      corrected_proof,
    );
};

module Corrections = {
  open Haz3lcore;
  let cases = {
    let exp =
      QCheck.Gen.map(
        QCheck_Util.show_core_exp,
        QCheck_Util.arb_exp(~minimal_idents=false, 4).gen,
      );
    QCheck.Gen.(
      QCheck.make(
        ~print=
          QCheck.Print.(
            let two = pair(bool, bool);
            pair(triple(string, string, string), triple(two, two, two))
          ),
        pair(
          triple(exp, exp, exp),
          triple(pair(bool, bool), pair(bool, bool), pair(bool, bool)),
        ),
      )
    );
  };

  let text = PersistentZipper.to_string;
  let editor = Editor.Model.mk(~root=Exp);
  let saved = exercise =>
    ExercisesMode.Model.(
      persist_exercise(exercise)
      |> sexp_of_persistent_exercise
      |> Sexplib.Sexp.to_string
      |> Sexplib.Sexp.of_string
      |> persistent_exercise_of_sexp
    );
  let reopen = (spec, work) =>
    ExercisesMode.Model.unpersist_exercise(
      ~settings=Language.CoreSettings.on,
      ~instructor_mode=false,
      spec,
      work,
    );

  let code_spec = () => {
    switch (spec_of(`Code)) {
    | Code(s) => s
    | Derivation(_)
    | Theorem(_) => fail("expected code")
    };
  };
  let corrected_code = (spec: CodeExercise.spec) => {
    let exp = DerivationExercise.zipper_of_code(~root=Exp);
    {
      ...spec,
      your_impl: exp("111"),
      your_tests: {
        ...spec.your_tests,
        tests: exp("222"),
      },
      hidden_tests: {
        ...spec.hidden_tests,
        tests: exp("333"),
      },
      point_distribution: {
        ...spec.point_distribution,
        impl_grading: 99,
      },
    };
  };

  let edit_code = (spec, edited, restored, answer) => {
    open CodeExercise;
    let start =
      CodeExerciseMode.Model.of_spec(
        ~settings=Language.CoreSettings.on,
        ~instructor_mode=false,
        spec,
      );
    let original = main_editor_of_state(~selection=restored, start.editors);
    let editors =
      start.editors
      |> put_main_editor(~selection=edited, _, editor(answer))
      |> put_main_editor(~selection=restored, _, editor(answer))
      |> put_main_editor(
           ~selection=restored,
           _,
           Editor.Model.refresh_ids(original),
         );
    saved(
      Code({
        ...start,
        editors,
      }),
    );
  };

  /* Students edit one cell and restore the other to its starting text. */
  let code = (answer, impl) => {
    open CodeExercise;
    let spec = code_spec();
    let edited = impl ? YourImpl : YourTestsValidation;
    let restored = impl ? YourTestsValidation : YourImpl;
    let work = edit_code(spec, edited, restored, answer);
    let corrected = corrected_code(spec);
    switch (reopen(Code(corrected), work)) {
    | Code(m) =>
      let expected = put_main_editor(~selection=edited, corrected, answer);
      check(
        testable(pp_transitionary_spec, Poly.equal),
        "student edit and current starter, tests and points",
        map(expected, text, text),
        map(
          m.editors,
          e => text(e.state.zipper),
          e => text(e.state.zipper),
        ),
      );
    | Derivation(_)
    | Theorem(_) => fail("expected code")
    };
  };

  /* An untouched setup follows the exercise while a written one survives. */
  let derivation = (answer, edit) => {
    let spec = DerivationExercise.blank_spec(~title="D", ~module_name="D");
    let start =
      DerivationExerciseMode.Model.of_spec(
        ~settings=Language.CoreSettings.on,
        ~instructor_mode=false,
        spec,
      );
    let editors =
      edit
        ? {
          ...start.editors,
          setup: editor(answer),
        }
        : start.editors;
    let work =
      saved(
        Derivation({
          ...start,
          editors,
        }),
      );
    let setup = DerivationExercise.zipper_of_code("444", ~root=Exp);
    switch (
      reopen(
        Derivation({
          ...spec,
          setup,
        }),
        work,
      )
    ) {
    | Derivation(m) =>
      check(
        string,
        "setup",
        text(edit ? answer : setup),
        text(m.editors.setup.state.zipper),
      )
    | Code(_)
    | Theorem(_) => fail("expected derivation")
    };
  };

  let edit_theorem = (spec, (setup, answer, goal), edits) => {
    let ((title, module_name), (prompt, prelude), (lemmas, statement)) = edits;
    let start = TheoremExerciseMode.Model.of_spec(spec);
    let cell = zipper => CellEditor.Model.mk(editor(zipper));
    saved(
      Theorem({
        ...start,
        title: title ? "Local title" : start.title,
        prompt: prompt ? "Local prompt" : start.prompt,
        module_name: module_name ? "Local" : start.module_name,
        cells: {
          prelude: prelude ? cell(setup) : start.cells.prelude,
          lemmas: lemmas ? cell(answer) : start.cells.lemmas,
          theorem: statement ? cell(goal) : start.cells.theorem,
        },
      }),
    );
  };

  let corrected_theorem = (spec: TheoremExercise.spec) => {
    let exp = DerivationExercise.zipper_of_code(~root=Exp);
    {
      ...spec,
      title: "New title",
      module_name: "New",
      prompt: "New prompt",
      prelude: exp("444"),
      lemmas: exp("555"),
      theorem: exp("666"),
    };
  };

  /* After two saves each edited theorem field survives and the others follow corrections. */
  let theorem = ((setup, answer, goal) as cells, edits) => {
    let ((title, module_name), (prompt, prelude), (lemmas, statement)) = edits;
    let spec = TheoremExercise.blank_spec(~title="T", ~module_name="T");
    let work = edit_theorem(spec, cells, edits);
    let load = reopen(Exercise.Theorem(corrected_theorem(spec)));
    let again = load(work) |> saved;
    switch (load(again)) {
    | Theorem(m) =>
      let t = TheoremExerciseMode.Model.spec_of_t(m);
      let expect = check(string);
      expect("Prelude", prelude ? text(setup) : "444", text(t.prelude));
      expect("lemmas", lemmas ? text(answer) : "555", text(t.lemmas));
      expect("statement", statement ? text(goal) : "666", text(t.theorem));
      expect("title", title ? "Local title" : "New title", t.title);
      expect("module", module_name ? "Local" : "New", t.module_name);
      expect("prompt", prompt ? "Local prompt" : "New prompt", t.prompt);
    | Code(_)
    | Derivation(_) => fail("expected theorem")
    };
  };

  let program = source =>
    PersistentZipper.parse_text(
      ~source="student answer",
      "let answer = (" ++ source ++ ") in answer",
      ~root=Exp,
    )
    |> Option.value_exn;
  let holds = (((prelude, source, goal), edits)) => {
    let ((impl, setup), _, _) = edits;
    let answer = program(source);
    code(answer, impl);
    derivation(answer, setup);
    theorem((program(prelude), answer, program(goal)), edits);
    true;
  };
  let tests =
    QuickAndSlow.law(
      ~quick=3,
      ~count=50,
      "only changed answers survive a starter correction",
      cases,
      holds,
    );
};

/* A readable code prompt from another format must not become an override. */
let incompatible_entry =
  with_clean_store(() => {
    let spec = spec_of(`Code);
    let id = Exercise.id_of(spec);
    let key = Store.key_to_string(Exercise(id));
    let answer = "(PCode ((editors ())(prompt " ++ mark ++ ")))";
    let load = () =>
      ExercisesMode.Store.load_exercise(
        ~settings=Language.CoreSettings.on,
        id,
        spec,
        ~instructor_mode=true,
      );
    let original = load();
    List.iter(
      [answer, "((format 0)(data " ++ answer ++ "))"],
      ~f=data => {
        HazelDB.kv_save(key, data);
        check(entry, "use the assignment", original, load());
        check(
          option(string),
          "no migration on load",
          Some(data),
          HazelDB.kv_get(key),
        );
      },
    );
  });

let import_unmatched_exercises =
  with_clean_store(() => {
    let settings = Language.CoreSettings.on;
    let proof = Exercise.id_of(spec_of(`Derivation));
    let code = Exercise.id_of(spec_of(`Code));
    let unknown = Haz3lcore.Id.mk();
    let answer =
      ExercisesMode.Store.load_exercise(
        ~settings,
        code,
        spec_of(`Code),
        ~instructor_mode=false,
      );
    let stored = id => HazelDB.kv_get(Store.key_to_string(Exercise(id)));
    let warnings = ref([]);
    let data =
      ExercisesMode.Store.write_export({
        cur_exercise: code,
        exercise_data: [
          (proof, answer),
          (unknown, answer),
          (code, answer),
        ],
      });
    ExercisesMode.Store.import(
      ~report=message => warnings := [message, ...warnings^],
      data,
      ~exercise_specs=ExerciseSettings.exercises,
      ~settings,
      ~instructor_mode=false,
    );
    let warning = id =>
      "Could not import exercise " ++ Haz3lcore.Id.to_string(id) ++ ".";
    check(
      list(string),
      "unmatched answers",
      [warning(proof), warning(unknown)],
      List.rev(warnings^),
    );
    check(option(string), "no replacement proof", None, stored(proof));
    check(
      bool,
      "later answer restored",
      true,
      Option.is_some(stored(code)),
    );
  });

/* The unversioned parent encoded an untouched theorem exactly like this. */
let old_theorem =
  with_clean_store(() => {
    let spec = spec_of(`Theorem);
    let id = Exercise.id_of(spec);
    let exercise =
      switch (spec) {
      | Theorem(s) => TheoremExerciseMode.Model.of_spec(s)
      | Code(_)
      | Derivation(_) => fail("expected theorem")
      };
    let untouched = ExercisesMode.Model.persist_exercise(Theorem(exercise));
    let data =
      ExercisesMode.Model.sexp_of_persistent({
        cur_exercise: id,
        exercise_data: [(id, untouched)],
      })
      |> Sexplib.Sexp.to_string;
    ExercisesMode.Store.save_exercise(
      Theorem({
        ...exercise,
        title: mark,
      }),
    );
    let before = stored_exercise(`Theorem);
    let import = file =>
      ExercisesMode.Store.import(
        file,
        ~exercise_specs=ExerciseSettings.exercises,
        ~settings=Language.CoreSettings.on,
        ~instructor_mode=true,
      );
    List.iter(
      [data, "((format 0)(data " ++ data ++ "))"],
      ~f=file => {
        check_raises("refuse incompatible exercises", ExportFormat.Refused, () =>
          import(file)
        );
        check(
          string,
          "title survives old import",
          before,
          stored_exercise(`Theorem),
        );
        check(
          option(string),
          "selection untouched",
          None,
          HazelDB.kv_get(Store.key_to_string(CurrentExercise)),
        );
      },
    );
    let title = () =>
      switch (
        ExercisesMode.Store.load_exercise(
          ~settings=Language.CoreSettings.on,
          id,
          spec,
          ~instructor_mode=true,
        )
      ) {
      | PTheorem(t) => t.title
      | PCode(_)
      | PDerivation(_) => fail("expected theorem")
      };
    check(option(string), "versioned local entry", Some(mark), title());
    let raw =
      before
      |> Sexplib.Sexp.of_string
      |> ExportFormat.read_sexp(Fn.id)
      |> Sexplib.Sexp.to_string;
    List.iter(
      [raw, "((format 0)(data " ++ raw ++ "))"],
      ~f=entry => {
        HazelDB.kv_save(Store.key_to_string(Exercise(id)), entry);
        check(option(string), "use the assignment", None, title());
        check(
          string,
          "leave stored bytes alone",
          entry,
          stored_exercise(`Theorem),
        );
      },
    );
  });

let import_independent_exercises = bad_derivation =>
  with_clean_store(() => {
    let settings = Language.CoreSettings.on;
    let spec = spec_of(`Code);
    let key = Exercise.id_of(spec);
    let code = Haz3lcore.Id.to_string(key);
    let proof =
      Haz3lcore.Id.to_string(Exercise.id_of(spec_of(`Derivation)));
    let theorem = Haz3lcore.Id.to_string(Exercise.id_of(spec_of(`Theorem)));
    let missing = Haz3lcore.Id.to_string(Haz3lcore.Id.mk());
    /* A bad theorem id fails in Id.t_of_sexp, outside Sexplib's own
       conversion errors. The exercise key itself is valid. */
    let result = "((stepper ())(theorems ((thm_map ((bad ((stepper_view ((root ((step_kind (MissingStep ())) (next_step ()))))))))))))";
    let data =
      Printf.sprintf(
        "((cur_exercise %s)(exercise_data ((%s (PCode ((editors ())))) (%s %s) (%s (PTheorem ((lemmas_result %s)(theorem %s)))) (%s (PCode ((editors ())(prompt %s)))))))",
        code,
        missing,
        proof,
        bad_derivation,
        theorem,
        result,
        result,
        code,
        mark,
      )
      |> Sexplib.Sexp.of_string
      |> ExportFormat.write_sexp(Fn.id)
      |> Sexplib.Sexp.to_string;
    let warnings = ref([]);
    ExercisesMode.Store.import(
      ~report=message => warnings := [message, ...warnings^],
      data,
      ~exercise_specs=ExerciseSettings.exercises,
      ~settings,
      ~instructor_mode=true,
    );
    let warning = id => "Could not import exercise " ++ id ++ ".";
    let sorted = List.sort(~compare=String.compare);
    check(
      list(string),
      "one warning for each unreadable exercise",
      sorted([warning(missing), warning(proof), warning(theorem)]),
      sorted(warnings^),
    );
    switch (
      ExercisesMode.Store.load_exercise(
        ~settings,
        key,
        spec,
        ~instructor_mode=true,
      )
    ) {
    | PCode(e) =>
      check(option(string), "imported prompt", Some(mark), e.prompt)
    | PDerivation(_)
    | PTheorem(_) => fail("expected code")
    };
  });

let import_wrong_kind_keeps_work =
  with_clean_store(() => {
    let settings = Language.CoreSettings.on;
    let spec = spec_of(`Theorem);
    let key = Exercise.id_of(spec);
    let theorem = Haz3lcore.Id.to_string(key);
    let exercise =
      switch (spec) {
      | Theorem(s) => TheoremExerciseMode.Model.of_spec(s)
      | Code(_)
      | Derivation(_) => fail("expected theorem")
      };
    ExercisesMode.Store.save_exercise(
      Theorem({
        ...exercise,
        title: mark,
      }),
    );
    let data =
      Printf.sprintf(
        "((cur_exercise %s)(exercise_data ((%s (PCode ((editors ())))))))",
        theorem,
        theorem,
      )
      |> Sexplib.Sexp.of_string
      |> ExportFormat.write_sexp(Fn.id)
      |> Sexplib.Sexp.to_string;
    let warnings = ref([]);
    ExercisesMode.Store.import(
      ~report=message => warnings := [message, ...warnings^],
      data,
      ~exercise_specs=ExerciseSettings.exercises,
      ~settings,
      ~instructor_mode=true,
    );
    check(
      list(string),
      "warning for mismatched kind",
      ["Could not import exercise " ++ theorem ++ "."],
      warnings^,
    );
    switch (
      ExercisesMode.Store.load_exercise(
        ~settings,
        key,
        spec,
        ~instructor_mode=true,
      )
    ) {
    | PTheorem(t) =>
      check(
        option(string),
        "existing theorem work survives",
        Some(mark),
        t.title,
      )
    | PCode(_)
    | PDerivation(_) => fail("expected theorem")
    };
  });

let quick = (name, f) => test_case(name, `Quick, f);

let tests = (
  "SaveLeft",
  [
    quick("skip unknown and mismatched answers", import_unmatched_exercises),
    quick(
      "import exercises independently",
      import_independent_exercises("(PDerivation ())"),
    ),
    quick(
      "a premise referring to its own tree does not interrupt import",
      import_independent_exercises(
        "(PDerivation ((trees ((Node (Just ((rule ()))) ((Node (Abbr (0)) ())))))))",
      ),
    ),
    quick("import wrong kind keeps work", import_wrong_kind_keeps_work),
    quick("reject incompatible local answers", incompatible_entry),
    quick("corrections reach existing answers", corrections_are_seen),
    quick("leaving a code exercise", leaving_an_exercise(`Code)),
    quick("leaving a derivation exercise", leaving_an_exercise(`Derivation)),
    quick("leaving a theorem exercise", leaving_an_exercise(`Theorem)),
    quick(
      "leaving a lesson by the menu",
      leaving_saves(~mode=Tutorial, ~leave=lesson(3), Lessons),
    ),
    quick(
      "leaving a lesson by its arrow",
      leaving_saves(
        ~mode=Tutorial,
        ~leave=Editors(Tutorial(Tutorial(MoveToNextExercise))),
        Lessons,
      ),
    ),
    quick(
      "leaving a documentation slide",
      leaving_saves(~mode=Documentation, ~leave=slide(1), Documentation),
    ),
    quick(
      "leaving a scratchpad by adding one",
      leaving_saves(
        ~mode=Scratch,
        ~leave=Editors(Scratch(AddSlide)),
        Scratchpads,
      ),
    ),
    quick(
      "leaving Scratch",
      leaving_saves(
        ~mode=Scratch,
        ~leave=switch_mode(Documentation),
        Scratchpads,
      ),
    ),
    quick(
      "leaving Documentation for a config slide",
      leaving_saves(
        ~mode=Documentation,
        ~leave=Editors(ShowConfig(Shortcuts)),
        Documentation,
      ),
    ),
    quick(
      "leaving Tutorial",
      leaving_saves(~mode=Tutorial, ~leave=switch_mode(Scratch), Lessons),
    ),
    quick(
      "leaving Exercises",
      leaving_saves(
        ~mode=Exercises,
        ~enter=[exercise(index_of_kind(`Code)), answer(`Code)],
        ~leave=switch_mode(Scratch),
        Exercises,
      ),
    ),
    quick(
      "leaving Configuration",
      leaving_saves(
        ~mode=Config,
        ~enter=[Editors(ShowConfig(Shortcuts)), config_cell],
        ~leave=switch_mode(Scratch),
        Configuration,
      ),
    ),
    quick("redo elsewhere saves what it redoes", redo_elsewhere),
    quick("undo past a slide's first opening", undo_past_opening),
    quick("undo of a mode switch", undo_of_a_mode_switch),
    quick(
      "undo of a rename after a mode switch",
      undo_of_a_rename_after_a_mode_switch,
    ),
    quick("undo saves only what it changes", undo_saves_only_what_changed),
    quick("an edit alone does not save", editing_does_not_save),
    quick("an export saves the page first", export_saves_the_page),
    quick("an export takes what is stored", export_takes_what_is_stored),
    quick(
      "a slide renamed to its conversation's key, and back",
      with_clean_store(renamed_and_undone(~renames=["Scratchpad 1:agent"])),
    ),
    quick(
      "the same by way of another name",
      with_clean_store(
        renamed_and_undone(~renames=["Mine", "Scratchpad 1:agent"]),
      ),
    ),
    quick(
      "a hidden tab leaves the conversation unsaved",
      hidden_tab_then_export,
    ),
    quick("undo of the instructor toggle", undo_of_instructor_toggle),
    quick(
      "Import All saves the page first",
      import_all_keeps_what_the_file_lacks,
    ),
    test_case(
      "instructor edits survive student mode",
      `Slow,
      instructor_edits_survive_student_mode,
    ),
    quick("entries hold only changes", entries_hold_only_changes),
    quick(
      "Import All ends the undo history",
      import_all_ends_the_undo_history,
    ),
    quick(
      "a rejected import keeps undo and redo",
      rejected_import_keeps_history,
    ),
    quick(
      "a share link keeps the scratchpad",
      share_link_keeps_the_scratchpad,
    ),
    quick(
      "a share link keeps the text at its conversation's key",
      share_link_keeps_the_text_at_its_conversation_key,
    ),
    quick(
      "slide names keep the store's keys apart",
      slide_names_keep_the_keys_apart,
    ),
    quick("leaving a busy conversation", leaving_a_busy_conversation),
    quick("the mode menu shows the mode after undo", mode_menu_follows_undo),
    quick("old theorem import leaves edits intact", old_theorem),
  ]
  @ [quick("copied premise", ProofCorrections.copied_premise)]
  @ ProofCorrections.tests
  @ Corrections.tests
  @ Law.tests
  @ ConversationLaw.tests,
);
