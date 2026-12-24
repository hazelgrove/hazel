open Alcotest;
open Web;
module H = Virtual_dom_test_helpers.Node_helpers;

/* What leaves the screen is saved. Autosave saves only what is on screen, a
   second after the last edit, so nothing here waits for it (or runs it, but
   where a test says so): each test makes an edit and leaves at once. */

let with_clean_store = (f, ()) => {
  HazelDB.kv_clear();
  Exn.protect(~f, ~finally=HazelDB.kv_clear);
};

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

/* Everything the store holds, by the part of an export it goes in. */
let exported = (part: Export.all => string): string =>
  Export.mk_all(
    ~core_settings=Language.CoreSettings.on,
    ~instructor_mode=true,
    ~log="",
  )
  |> part;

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
    check(bool, "not there before", false, marked(exported(part)));
    let _: History.Model.t = run_all(m, [paste, leave]);
    check(bool, "the edit is stored", true, marked(exported(part)));
  });

let leaving_an_exercise = kind => {
  let i = index_of_kind(kind);
  let next = (i + 1) % List.length(ExerciseSettings.exercises);
  leaving_saves(
    ~mode=Exercises,
    ~enter=[exercise(i), answer(kind)],
    ~leave=exercise(next),
    all =>
    all.exercise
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
    check(bool, "undone", false, marked(exported(all => all.exercise)));
    let _: History.Model.t = run(m, redo);
    check(bool, "redone", true, marked(exported(all => all.exercise)));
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
    check(bool, "saved", true, marked(exported(all => all.tutorial)));
    let _: History.Model.t = run_all(m, [undo, undo]);
    check(
      bool,
      "the undone edit is gone from the store",
      false,
      marked(exported(all => all.tutorial)),
    );
  });

let editing_does_not_save =
  with_clean_store(() => {
    let _: History.Model.t = run(open_in(Tutorial), paste);
    check(
      bool,
      "left to autosave",
      false,
      marked(exported(all => all.tutorial)),
    );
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

/* Hiding the tab journals the page, but what is read back later (by an export,
   or on returning to a mode) is the store. */
let hidden_tab_then_export =
  with_clean_store(() => {
    let m = open_in(Scratch);
    let chat_id =
      switch (m.current.editors) {
      | Scratch({ scratchpads, current }) =>
        switch (List.nth_exn(scratchpads, current).kind) {
        | Code({ agent, _ }) => agent.chat_system.current
        | Drv(_) => fail("a derivation slide has no conversation")
        }
      | Documentation(_)
      | Tutorial(_)
      | Exercises(_)
      | Config(_) => fail("not in Scratch")
      };
    let m =
      run(
        m,
        Editors(
          Scratch(
            AgentAction(AppendSlashCommandOutput(chat_id, Notice(mark))),
          ),
        ),
      );
    HazelDB.kv_journal(() => Page.Store.save(m.current));
    Page.Store.save(m.current);
    check(
      bool,
      "the conversation is exported",
      true,
      marked(exported(all => all.scratch)),
    );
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

let code_exercise_stored = () =>
  List.nth_exn(ExerciseSettings.exercises, index_of_kind(`Code))
  |> ExercisesMode.Model.id_of_spec
  |> (id => Store.key_to_string(Exercise(id)))
  |> HazelDB.kv_get
  |> Option.value(~default="");

/* Passing through an exercise with instructor mode off keeps the instructor's
   edits to it, which a student's export does not hold. */
let instructor_edits_survive_student_mode =
  with_clean_store(() => {
    let i = index_of_kind(`Code);
    let cells: list(CodeExercise.pos) = [Prelude, CorrectImpl, HiddenTests];
    List.iter(
      cells,
      ~f=pos => {
        HazelDB.kv_clear();
        let m =
          run_all(
            open_in(Exercises) |> instructor_mode(true),
            [
              exercise(i),
              MakeActive(Exercises(Code(Cell(pos, MainEditor)))),
              paste,
              exercise(i + 1),
            ],
          );
        let _: History.Model.t =
          run_all(
            m |> instructor_mode(false),
            [exercise(i), exercise(i + 1)],
          );
        check(bool, "stored", true, marked(code_exercise_stored()));
        let exported_to_student =
          ExercisesMode.Store.export(
            ~settings=Language.CoreSettings.on,
            ~instructor_mode=false,
          );
        check(bool, "not exported", false, marked(exported_to_student));
        /* and after a reload, instructor mode shows it */
        let m = History.Model.load() |> instructor_mode(true);
        let _: History.Model.t =
          run_all(m, [exercise(i), exercise(i + 1)]);
        check(bool, "still stored", true, marked(code_exercise_stored()));
      },
    );
  });

/* Cells left as the exercise has them are left to the exercise. */
let untouched_instructor_cells_are_not_stored =
  with_clean_store(() => {
    let spec =
      List.nth_exn(ExerciseSettings.exercises, index_of_kind(`Code));
    switch (
      ExercisesMode.Model.exercise_of_spec(
        ~settings=Language.CoreSettings.on,
        ~instructor_mode=true,
        spec,
      )
      |> ExercisesMode.Model.persist_exercise
    ) {
    | PCode({ editors, _ }) =>
      check(
        bool,
        "only the cells a student can edit",
        true,
        List.for_all(editors, ~f=((pos, _)) =>
          CodeExercise.is_editable(pos, ~instructor_mode=false)
        ),
      )
    | PDerivation(_)
    | PTheorem(_) => fail("not a code exercise")
    };
  });

/* A file holding everything stored, but no documentation. */
let file_without_documentation = () => {
  let file =
    {
      ...
        Export.mk_all(
          ~core_settings=Language.CoreSettings.on,
          ~instructor_mode=false,
          ~log="",
        ),
      documentation: "",
      configuration: "",
    }
    |> Export.yojson_of_all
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
            {
              zipper: "",
              backup_text: "1",
            },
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
          Globals(FinishImportAll(Some(Keyless.File.of_string(file)))),
        ],
      );
    check(
      string,
      "mode",
      "Documentation",
      Editors.Model.mode_string(m.current.editors),
    );
    check(
      bool,
      "the edit is stored",
      true,
      marked(exported(all => all.documentation)),
    );
  });

/* Undoing an import brings back what it wrote over, also in the modes and
   slides that were not open, and redoing it brings back the file's. */
let undo_of_import_all_restores_the_store =
  with_clean_store(() => {
    let scratch = () => marked(exported(all => all.scratch));
    let _: History.Model.t =
      run_all(open_in(Scratch), [paste, switch_mode(Documentation)]);
    let file = file_without_documentation();
    HazelDB.kv_clear();
    let m = run_all(open_in(Scratch), [switch_mode(Documentation), paste]);
    check(bool, "not there before", false, scratch());
    let imported =
      run(
        m,
        Globals(FinishImportAll(Some(Keyless.File.of_string(file)))),
      );
    check(bool, "the file's scratchpad is stored", true, scratch());
    let undone = run(imported, undo);
    check(bool, "undo brings back the one before", false, scratch());
    check(
      bool,
      "and keeps the edit made just before",
      true,
      marked(exported(all => all.documentation)),
    );
    let _: History.Model.t = run(undone, redo);
    check(bool, "redo brings back the file's", true, scratch());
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
        |> ScratchMode.open_shared(
             ~settings,
             "scratch",
             ShareLink.{
               name: mine,
               text,
             },
           );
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
    check(string, "a name of its own", mine ++ " (2)", first);
    check(bool, "mine is kept", true, marked(stored(mine)));
    let (again, names_again) = follow("1 + 2");
    check(string, "the reload opens it", first, again);
    check(list(string), "the reload adds nothing", names, names_again);
    let (other, _) = follow("3 + 4");
    check(string, "another text", mine ++ " (3)", other);
    let conversation = mine ++ ":agent";
    let loaded =
      Editors.Store.load_scratch(~settings)
      |> ScratchMode.open_shared(
           ~settings,
           "scratch",
           ShareLink.{
             name: conversation,
             text: "5",
           },
         );
    check(
      string,
      "not the key of a conversation",
      conversation ++ " (2)",
      List.nth_exn(loaded.scratchpads, loaded.current).name,
    );
    let loaded =
      Editors.Store.load_scratch(~settings)
      |> ScratchMode.open_shared(
           ~settings,
           "scratch",
           ShareLink.{
             name: "_meta",
             text: "5",
           },
         );
    check(
      string,
      "not the key of the slide list",
      "_meta (2)",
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
      ScratchMode.open_shared(
        ~settings,
        "scratch",
        ShareLink.{
          name: "B",
          text: "1 + 2",
        },
        scratch,
      )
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
      |> ScratchMode.open_shared(
           ~settings,
           "scratch",
           ShareLink.{
             name,
             text: "3 + 4",
           },
         );
    ScratchMode.Persist.save_current(~autosave=false, "scratch", loaded);
    check(option(string), "the text is kept", before, stored());
    check(
      string,
      "another name",
      name ++ " (2)",
      List.nth_exn(loaded.scratchpads, loaded.current).name,
    );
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

let quick = (name, f) => test_case(name, `Quick, f);

let tests = (
  "SaveLeft",
  [
    quick("leaving a code exercise", leaving_an_exercise(`Code)),
    quick("leaving a derivation exercise", leaving_an_exercise(`Derivation)),
    quick("leaving a theorem exercise", leaving_an_exercise(`Theorem)),
    quick(
      "leaving a lesson by the menu",
      leaving_saves(~mode=Tutorial, ~leave=lesson(3), all => all.tutorial),
    ),
    quick(
      "leaving a lesson by its arrow",
      leaving_saves(
        ~mode=Tutorial,
        ~leave=Editors(Tutorial(Tutorial(MoveToNextExercise))),
        all =>
        all.tutorial
      ),
    ),
    quick(
      "leaving a documentation slide",
      leaving_saves(~mode=Documentation, ~leave=slide(1), all =>
        all.documentation
      ),
    ),
    quick(
      "leaving a scratchpad by adding one",
      leaving_saves(~mode=Scratch, ~leave=Editors(Scratch(AddSlide)), all =>
        all.scratch
      ),
    ),
    quick(
      "leaving Scratch",
      leaving_saves(~mode=Scratch, ~leave=switch_mode(Documentation), all =>
        all.scratch
      ),
    ),
    quick(
      "leaving Documentation for a config slide",
      leaving_saves(
        ~mode=Documentation, ~leave=Editors(ShowConfig(Shortcuts)), all =>
        all.documentation
      ),
    ),
    quick(
      "leaving Tutorial",
      leaving_saves(~mode=Tutorial, ~leave=switch_mode(Scratch), all =>
        all.tutorial
      ),
    ),
    quick(
      "leaving Exercises",
      leaving_saves(
        ~mode=Exercises,
        ~enter=[exercise(index_of_kind(`Code)), answer(`Code)],
        ~leave=switch_mode(Scratch),
        all =>
        all.exercise
      ),
    ),
    quick(
      "leaving Configuration",
      leaving_saves(
        ~mode=Config,
        ~enter=[Editors(ShowConfig(Shortcuts)), config_cell],
        ~leave=switch_mode(Scratch),
        all =>
        all.configuration
      ),
    ),
    quick("redo elsewhere saves what it redoes", redo_elsewhere),
    quick("undo past a slide's first opening", undo_past_opening),
    quick("undo of a mode switch", undo_of_a_mode_switch),
    quick("an edit alone does not save", editing_does_not_save),
    quick("an export saves the page first", export_saves_the_page),
    quick(
      "a hidden tab leaves the conversation unsaved",
      hidden_tab_then_export,
    ),
    quick("undo of the instructor toggle", undo_of_instructor_toggle),
    quick(
      "Import All saves the page first",
      import_all_keeps_what_the_file_lacks,
    ),
    quick(
      "instructor edits survive student mode",
      instructor_edits_survive_student_mode,
    ),
    quick(
      "untouched instructor cells are not stored",
      untouched_instructor_cells_are_not_stored,
    ),
    quick(
      "undo of Import All restores the store",
      undo_of_import_all_restores_the_store,
    ),
    quick(
      "a share link keeps the scratchpad",
      share_link_keeps_the_scratchpad,
    ),
    quick(
      "a share link keeps the text at its conversation's key",
      share_link_keeps_the_text_at_its_conversation_key,
    ),
    quick("the mode menu shows the mode after undo", mode_menu_follows_undo),
  ],
);
