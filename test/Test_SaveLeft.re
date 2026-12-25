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

let exercise_after = i =>
  exercise((i + 1) % List.length(ExerciseSettings.exercises));

let leaving_an_exercise = kind => {
  let i = index_of_kind(kind);
  leaving_saves(
    ~mode=Exercises,
    ~enter=[exercise(i), answer(kind)],
    ~leave=exercise_after(i),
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

let scratchpads = (m: History.Model.t): ScratchMode.Model.t =>
  switch (m.current.editors) {
  | Scratch(m) => m
  | Documentation(_)
  | Tutorial(_)
  | Exercises(_)
  | Config(_) => fail("not in Scratch")
  };

let conversation = (m: History.Model.t): Agent.Model.t => {
  let { scratchpads, current }: ScratchMode.Model.t = scratchpads(m);
  switch (List.nth_exn(scratchpads, current).kind) {
  | Code({ agent, _ }) => agent
  | Drv(_) => fail("a derivation slide has no conversation")
  };
};

/* The mark, added to the conversation on screen */
let say = (m: History.Model.t): History.Model.t => {
  let chat_id = conversation(m).chat_system.current;
  run(
    m,
    Editors(
      Scratch(
        AgentAction(AppendSlashCommandOutput(chat_id, Notice(mark))),
      ),
    ),
  );
};

/* Hiding the tab journals the page, but what is read back later (by an export,
   or on returning to a mode) is the store. */
let hidden_tab_then_export =
  with_clean_store(() => {
    let m = say(open_in(Scratch));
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
  [
    ("prelude", `Code, in_code(Prelude)),
    ("solution", `Code, in_code(CorrectImpl)),
    ("hidden tests", `Code, in_code(HiddenTests)),
    ("mutant", `Code, in_code(HiddenBugs(0))),
    ("title", `Code, code(UpdateTitle(mark))),
    ("prompt", `Code, code(UpdatePrompt(mark))),
    ("module name", `Code, code(UpdateModuleName(mark))),
    ("mutant's hint", `Code, code(UpdateMutTestRep(1, [mark]))),
    ("hidden tests' hint", `Code, code(UpdateImplGrdRep(1, [mark]))),
    ("derivation's prelude", `Derivation, in_derivation(Prelude)),
    ("derivation's goal", `Derivation, in_derivation(goal)),
    ("derivation's title", `Derivation, derivation(UpdateTitle(mark))),
    ("derivation's prompt", `Derivation, derivation(UpdatePrompt(mark))),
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
      | PTheorem(_) => e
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
  });

/* A student has answered an exercise and left it. Then the course staff correct
   it, which is made here of an instructor's edit. */
let corrections_are_seen =
  with_clean_store(() => {
    let kept = "kept";
    let answered = kind =>
      entry_after(
        kind,
        ~edit=[answer(kind), Globals(ActiveEditor(Paste(kept)))],
      );
    let answers = [
      (`Code, answered(`Code)),
      (`Derivation, answered(`Derivation)),
    ];
    HazelDB.kv_clear();
    let page = open_in(Exercises) |> instructor_mode(true);
    List.iter(
      instructor_edits(),
      ~f=((name, kind, edit)) => {
        let corrected: Exercise.t =
          switch (
            run_all(page, [exercise(index_of_kind(kind))] @ edit).current.
              editors
          ) {
          | Exercises(m) =>
            let zipper = (e: Haz3lcore.Editor.t) => e.state.zipper;
            switch (ExercisesMode.Model.get_current(m)) {
            | Code(e) => Code(CodeExercise.map(e.editors, zipper, zipper))
            | Derivation(e) =>
              Derivation(DerivationExercise.map(e.editors, zipper))
            | Theorem(_) => fail("no instructor's edits to it are saved")
            };
          | Scratch(_)
          | Documentation(_)
          | Tutorial(_)
          | Config(_) => fail("not in Exercises")
          };
        let seen =
          List.Assoc.find_exn(answers, kind, ~equal=Poly.equal)
          |> ExercisesMode.Model.unpersist_exercise(
               ~settings=Language.CoreSettings.on,
               ~instructor_mode=false,
               corrected,
             )
          |> ExercisesMode.Model.export_transitionary_module;
        check(bool, name ++ " is corrected", true, marked(seen));
        check(
          bool,
          name ++ ": the answer is kept",
          true,
          String.is_substring(seen, ~substring=kept),
        );
      },
    );
  });

/* Entries used to hold all of an exercise. */
let entries_of_before_are_read = () => {
  let field = (name, value) => Sexplib.Sexp.List([Atom(name), value]);
  let atom = s => Sexplib.Sexp.Atom(s);
  switch (spec_of(`Code), spec_of(`Derivation)) {
  | (Code(_), Derivation(spec)) =>
    let old =
      Sexplib.Sexp.List([
        field("editors", List([])),
        field("title", atom("T")),
        field("hidden_bugs", List([])),
        field("prompt", atom("P")),
        field(
          "point_distribution",
          List([
            field("test_validation", atom("1")),
            field("mutation_testing", atom("1")),
            field("impl_grading", atom("1")),
          ]),
        ),
        field("required", atom("1")),
        field("module_name", atom("M")),
        field("syntax_tests", List([])),
        field("hidden_test_hints", List([])),
      ])
      |> CodeExercise.persistent_state_of_sexp;
    check(option(string), "code", Some("P"), old.prompt);
    let old =
      DerivationExercise.map(spec, Haz3lcore.PersistentZipper.persist)
      |> DerivationExercise.sexp_of_persistent_state
      |> DerivationExercise.Saved.t_of_sexp;
    check(option(string), "derivation", Some(spec.prompt), old.prompt);
    check(
      int,
      "with its trees",
      List.length(spec.trees),
      List.length(old.trees),
    );
  | (
      Code(_) | Derivation(_) | Theorem(_),
      Code(_) | Derivation(_) | Theorem(_),
    ) =>
    fail("other kinds of exercises")
  };
};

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
          Globals(FinishImportAll(Some(file))),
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

/* An undo entry does not hold what the store had, so an import cannot be
   undone in part: there is nothing left to undo or redo. */
let import_all_ends_the_undo_history =
  with_clean_store(() => {
    let file = file_without_documentation();
    let m =
      run_all(open_in(Documentation), [paste, slide(1), paste, undo]);
    check(bool, "something to undo", false, List.is_empty(m.undo_stack));
    check(bool, "something to redo", false, List.is_empty(m.redo_stack));
    let m = run(m, Globals(FinishImportAll(Some(file))));
    check(int, "undo", 0, List.length(m.undo_stack));
    check(int, "redo", 0, List.length(m.redo_stack));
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

/* A tab at `href`: `go` opens another address in it. */
let with_tab = (href: string, f: (~go: string => unit) => unit) => {
  open Js_of_ocaml;
  let location = Js.Unsafe.obj([||]);
  let history = Js.Unsafe.obj([||]);
  let move = (state, _, href) => {
    Js.Unsafe.set(history, "state", state);
    Js.Unsafe.set(location, "href", href);
  };
  let go = href => move(Js.Unsafe.inject(Js.null), (), Js.string(href));
  go(href);
  Js.Unsafe.set(history, "pushState", Js.wrap_callback(move));
  Js.Unsafe.set(history, "replaceState", Js.wrap_callback(move));
  FakePage.with_props(
    FakePage.window, [("location", location), ("history", history)], () =>
    f(~go)
  );
};

let address = () =>
  Util.JsUtil.QueryParams.current() |> Option.value(~default="");

/* A link is followed once: a reload, or a return to Scratch, shows what was
   there. */
let share_link_is_followed_once =
  with_clean_store(() => {
    let page = "https://hazel.org/build/a-branch/index.html?flag&x=a+b";
    let link = (name, text) =>
      page
      ++ "&name="
      ++ name
      ++ "&share="
      ++ Js_of_ocaml.Url.urlencode(Util.StringUtil.compress(text));
    /* The page is loaded, drawn, and left after `actions`. */
    let visit = (actions): History.Model.t => {
      let m = History.Model.load();
      Editors.Store.link_followed(m.current.editors);
      let m = run_all(m, actions);
      Page.Store.save(m.current);
      m;
    };
    let shown = (m: History.Model.t) => {
      let { scratchpads, current }: ScratchMode.Model.t = scratchpads(m);
      let slide = List.nth_exn(scratchpads, current);
      switch (slide.kind) {
      | Code({ editor, _ }) => (
          slide.name,
          CellEditor.Model.to_string(editor),
        )
      | Drv(_) => fail("a derivation")
      };
    };
    let names = m => ScratchMode.Model.scratchpad_names(scratchpads(m));
    let check_shown = check(pair(string, string));
    Editors.StoreMode.save(Documentation);
    with_tab(
      link("Other", "1 + 2"),
      (~go) => {
        /* A page that crashes keeps its link and stores nothing. */
        let _: History.Model.t = History.Model.load();
        check(string, "not yet", link("Other", "1 + 2"), address());
        check(
          bool,
          "nor stored",
          true,
          Option.is_none(
            HazelDB.kv_get(
              ScratchMode.Persist.slide_key("scratch", "Other"),
            ),
          ),
        );
        let m = visit([]);
        check_shown("the link", ("Other", "1 + 2"), shown(m));
        check(string, "only the link is taken out", page, address());
        check_shown(
          "a reload at once",
          ("Other", "1 + 2"),
          shown(visit([])),
        );
        let edited = visit([paste]);
        check(bool, "edited", true, marked(snd(shown(edited))));
        check_shown("a reload", shown(edited), shown(visit([])));
        let m = visit([switch_mode(Documentation), switch_mode(Scratch)]);
        check_shown("on returning to Scratch", shown(edited), shown(m));
        check(list(string), "nothing is added", names(edited), names(m));
        /* Share puts a link to what is here already in the address. */
        let m = visit([Editors(Scratch(Encode)), paste]);
        check(
          bool,
          "a new link",
          true,
          String.is_substring(address(), ~substring="share="),
        );
        check_shown("a reload after Share", shown(m), shown(visit([])));
        let made = address();
        go(link("Second", "3 + 4"));
        check_shown(
          "a second link",
          ("Second", "3 + 4"),
          shown(visit([])),
        );
        /* What Share made, opened as a link: another text by now */
        go(made);
        check(
          string,
          "a link opened again goes beside the edited one",
          "Other (shared)",
          fst(shown(visit([]))),
        );
      },
    );
  });

let link_params_are_taken_out = () =>
  List.iter(
    [
      ("https://h.org/a/b/?share=1&name=2", "https://h.org/a/b/"),
      ("https://h.org/a?x&share=1=&y=%20+", "https://h.org/a?x&y=%20+"),
      ("https://h.org/a?name=2#f?share=1", "https://h.org/a#f?share=1"),
      (
        "https://h.org/a?shared=1&rename=2",
        "https://h.org/a?shared=1&rename=2",
      ),
      ("file:///a%20b/index.html?share=1", "file:///a%20b/index.html"),
    ],
    ~f=((href, expected)) =>
    check(
      string,
      href,
      expected,
      Util.JsUtil.QueryParams.without(["name", "share"], href),
    )
  );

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

/* A new name must not only differ from the others: the slide list, and each
   conversation, is stored under a key that a slide could be called. */
let slide_names_keep_the_keys_apart =
  with_clean_store(() => {
    let rename: Page.Update.t = Editors(Scratch(RenameSlide));
    let add: Page.Update.t = Editors(Scratch(AddSlide));
    let m = run_all(open_in(Scratch), [add]);
    let m =
      answering(["_meta", "Scratchpad 1:agent", "Mine"], () =>
        run(m, rename)
      );
    Page.Store.save(m.current);
    check(
      list(string),
      "the names asked for again, and all slides after a reload",
      ["Scratchpad 1", "Mine"],
      ScratchMode.Model.scratchpad_names(scratchpads(History.Model.load())),
    );
    /* A name given by number is new in the same way. */
    let m = answering(["Scratchpad 2:agent"], () => run(m, rename));
    check(
      list(string),
      "the number whose conversation has a slide's key is passed over",
      ["Scratchpad 1", "Scratchpad 2:agent", "Scratchpad 3"],
      ScratchMode.Model.scratchpad_names(scratchpads(run(m, add))),
    );
  });

/* As while the model speaks. */
let busy = (m: History.Model.t): History.Model.t => {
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

/* The law: whatever one does, a slide, lesson or exercise that is off screen is
   stored with the text last seen in it, as of the point in the undo history
   that one is at. */
module Law = {
  type place =
    | Slide(string, string) // by key prefix and name
    | Lesson(int)
    | Exercise(int);

  /* `GoTo` stays in the mode. What does not apply is passed over: undo with
     nothing to undo, or going to where one is. */
  [@deriving show({ with_path: false })]
  type step =
    | Edit
    | GoTo(int)
    | Undo
    | Redo
    | Save
    | Add(ScratchMode.Update.new_slide_kind)
    | GoToMode(EditorMode.t);

  /* Often enough an edit, a move, undo, another move and redo, which needs the
     slides to be few. */
  let steps = {
    open QCheck.Gen;
    let step =
      oneof_weighted([
        (6, return(Edit)),
        (6, map(i => GoTo(i), int_bound(2))),
        (6, return(Undo)),
        (4, return(Redo)),
        (1, return(Save)),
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
    QCheck.make(
      ~print=QCheck.Print.list(show_step),
      ~shrink=QCheck.Shrink.list,
      list_size(int_range(1, 25), step),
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
  let exercise_text = (e: ExercisesMode.Model.persistent_exercise) =>
    switch (e) {
    | PCode({ editors, _ }) =>
      List.Assoc.find_exn(editors, CodeExercise.YourImpl, ~equal=Poly.equal).
        backup_text
    | PDerivation({ setup, _ }) => setup.backup_text
    | PTheorem({ lemmas, _ }) => lemmas.editor.zipper.backup_text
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
        ExercisesMode.Model.(get_current(m) |> persist_exercise)
        |> exercise_text,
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

  /* The page, with the text last seen in each place: now, and at each entry of
     the page's undo and redo stacks. */
  type seen = list((place, string));
  type t = {
    page: History.Model.t,
    seen,
    undo: list(seen),
    redo: list(seen),
  };

  let start = () => {
    HazelDB.kv_clear();
    let places =
      [Slide("scratch", "Scratchpad 1")]
      @ List.map(List.take(snd(Editors.Store.doc_defaults()), 3), ~f=name =>
          Slide("doc", name)
        )
      @ List.init(3, ~f=i => Lesson(i))
      @ List.map(Lazy.force(exercises), ~f=i => Exercise(i));
    let seen = List.map(places, ~f=place => (place, stored(place)));
    {
      page: open_in(Documentation),
      seen,
      undo: [],
      redo: [],
    };
  };

  let act = (t: t, action): t => {
    let page = run(t.page, action);
    let (place, text) = on_screen(page);
    let seen = List.Assoc.add(t.seen, place, text, ~equal=Poly.equal);
    let historic = !phys_equal(page.undo_stack, t.page.undo_stack);
    {
      page,
      seen,
      undo: historic ? [t.seen, ...t.undo] : t.undo,
      redo: historic ? [] : t.redo,
    };
  };

  let take = (t: t, step): t =>
    switch (step) {
    | Edit => act(act(t, cell(t.page)), paste)
    | Undo =>
      switch (t.undo) {
      | [] => t
      | [seen, ...rest] => {
          page: run(t.page, undo),
          seen,
          undo: rest,
          redo: [t.seen, ...t.redo],
        }
      }
    | Redo =>
      switch (t.redo) {
      | [] => t
      | [seen, ...rest] => {
          page: run(t.page, redo),
          seen,
          undo: [t.seen, ...t.undo],
          redo: rest,
        }
      }
    | Save => act(t, Save)
    | GoTo(i) =>
      switch (t.page.current.editors) {
      | Scratch({ scratchpads, _ }) =>
        act(t, slide(i % List.length(scratchpads)))
      | Documentation(_) => act(t, slide(i))
      | Tutorial(_) => act(t, lesson(i))
      | Exercises(_) =>
        act(t, exercise(List.nth_exn(Lazy.force(exercises), i)))
      | Config(_) => t
      }
    | Add(kind) =>
      switch (t.page.current.editors) {
      | Scratch(_) =>
        act(
          t,
          Editors(
            Scratch(
              switch (kind) {
              | NewCode => AddSlide
              | NewDrv => AddDrvSlide
              },
            ),
          ),
        )
      /* there a prompt asks for the name */
      | Documentation(_)
      | Tutorial(_)
      | Exercises(_)
      | Config(_) => t
      }
    | GoToMode(mode) =>
      String.equal(
        Editors.Model.mode_string(t.page.current.editors),
        EditorMode.show(mode),
      )
        ? t : act(t, switch_mode(mode))
    };

  let check = ({ page, seen, _ }: t) => {
    let (here, text) = on_screen(page);
    List.iter(
      seen,
      ~f=((place, last_seen)) => {
        let found = Poly.equal(place, here) ? text : stored(place);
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

  let holds = steps => {
    let _: t =
      List.fold(
        steps,
        ~init=start(),
        ~f=(t, step) => {
          let t = take(t, step);
          check(t);
          t;
        },
      );
    HazelDB.kv_clear();
    true;
  };

  let tests =
    QuickAndSlow.law(
      ~quick=10,
      ~count=200,
      "what is off screen is stored as last seen",
      steps,
      holds,
    );
};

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
      "an entry holds only an instructor's changes",
      entries_hold_only_changes,
    ),
    quick("corrections of an exercise are seen", corrections_are_seen),
    quick(
      "entries that hold all of an exercise are read",
      entries_of_before_are_read,
    ),
    quick(
      "Import All ends the undo history",
      import_all_ends_the_undo_history,
    ),
    quick(
      "a share link keeps the scratchpad",
      share_link_keeps_the_scratchpad,
    ),
    quick(
      "a share link keeps the text at its conversation's key",
      share_link_keeps_the_text_at_its_conversation_key,
    ),
    quick("a share link is followed once", share_link_is_followed_once),
    quick("only the link leaves the address", link_params_are_taken_out),
    quick(
      "slide names keep the store's keys apart",
      slide_names_keep_the_keys_apart,
    ),
    quick("leaving a busy conversation", leaving_a_busy_conversation),
    quick("the mode menu shows the mode after undo", mode_menu_follows_undo),
  ]
  @ Law.tests,
);
