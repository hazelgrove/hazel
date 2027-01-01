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

let stored_exercise = kind =>
  List.nth_exn(ExerciseSettings.exercises, index_of_kind(kind))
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
    switch (
      List.nth_exn(ExerciseSettings.exercises, index_of_kind(`Derivation))
    ) {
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
    ("derivation's prelude", `Derivation, in_derivation(Prelude)),
    ("derivation's goal", `Derivation, in_derivation(goal)),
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

/* Not a color scheme, so the import applies no theme: that needs a
   document, which Node has not. */
let prepare_import = () =>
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
/* A file of a small saved state, but no documentation. */
let file_without_documentation = () => {
  let file =
    {
      ...Test_LivePage.small_export(Off),
      documentation: "",
    }
    |> Export.yojson_of_all
    |> Yojson.Safe.to_string;
  prepare_import();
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

  /* The slides are few, so that steps often come back to one. */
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
    /* What the law is most about, which few steps drawn one by one have: a redo
       elsewhere than the undo, of an edit to a third place. */
    let redo_elsewhere = {
      let* i = int_bound(2);
      let* before = list_size(int_bound(3), step);
      let+ after = list_size(int_bound(3), step);
      before
      @ [
        GoTo(i),
        Edit,
        GoTo((i + 1) mod 3),
        Undo,
        GoTo((i + 2) mod 3),
        Redo,
      ]
      @ after;
    };
    QCheck.make(
      ~print=QCheck.Print.list(show_step),
      ~shrink=QCheck.Shrink.list,
      oneof_weighted([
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
    let docs = List.take(snd(Editors.Store.doc_defaults()), 3);
    /* Each save can make stored read the slide afresh. Keep the three
       texts distinct, and use the full documentation in the long run. */
    if (QuickAndSlow.is_quick_run) {
      List.iteri(docs, ~f=(i, name) =>
        TestStore.save_code_slide("doc", name, Int.to_string(i))
      );
    };
    let places =
      [Slide("scratch", "Scratchpad 1")]
      @ List.map(docs, ~f=name => Slide("doc", name))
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
      ~quick=4,
      ~count=200,
      ~parts=16,
      "what is off screen is stored as last seen",
      steps,
      holds,
    );
};

/* After each save, the scratch deck and its conversations agree with the page. */
module ConversationLaw = {
  module Share = Test_ExportAll;
  module Persist = ScratchMode.Persist;

  let imported_link =
    QuickAndSlow.aim(~minimum=10, "imports with a link in the address");
  let deleted_chat =
    QuickAndSlow.aim(~minimum=10, "deletions with another chat left");

  [@deriving show({ with_path: false })]
  type step =
    | Type(string)
    | Erase
    | Reset
    | Delete
    | Toggle
    | ImportSlide(string)
    | NewChat
    | DeleteChat
    | Reload
    | OpenLink(string, string)
    | OwnLink
    | BadLink
    | Export
    | Import
    | Say
    | Rename(string)
    | Add
    | GoTo(int)
    | Undo
    | Redo;

  /* Reuse names so links, renames and undo compete for the same keys. */
  let gen_step = {
    open QCheck.Gen;
    let name =
      oneof_list(["Mine", "Scratchpad 1", "Scratchpad 1:agent", "_meta"]);
    let text =
      oneof_weighted([
        (4, int_bound(9) >|= Int.to_string),
        (1, Share.programs.gen),
      ]);
    let link = map2((n, t) => OpenLink(n, t), name, text);
    let step =
      oneof_weighted([
        (6, map(name => Rename(name), name)),
        (6, return(Undo)),
        (1, return(Redo)),
        (3, return(Say)),
        (3, map(s => Type(s), oneof_list(["a", "1"]))),
        (1, return(Erase)),
        (1, return(Reset)),
        (1, return(Delete)),
        (1, return(Toggle)),
        (1, map(s => ImportSlide(s), text)),
        (1, return(NewChat)),
        (1, return(DeleteChat)),
        (1, return(Reload)),
        (2, link),
        (1, return(OwnLink)),
        (1, return(BadLink)),
        (1, return(Export)),
        (1, return(Import)),
        (1, return(Add)),
        (1, map(i => GoTo(i), int_bound(1))),
      ]);
    (step, link);
  };

  /* Put the four short sessions from #3732 among arbitrary preceding and
     following steps. Shrinking can drop any of the steps. */
  let steps = {
    open QCheck.Gen;
    let (step, link) = gen_step;
    QCheck.make(
      ~print=QCheck.Print.list(show_step),
      ~shrink=QCheck.Shrink.list,
      {
        let* before = list_size(int_bound(4), step);
        let* middle =
          oneof([
            return([OwnLink, Say]),
            map(l => [l, Toggle], link),
            return([Say, Rename("Scratchpad 1:agent"), Undo]),
            map(l => [Export, l, Import], link),
            return([NewChat, Say, DeleteChat]),
            list_size(int_range(1, 10), step),
          ]);
        let+ after = list_size(int_bound(4), step);
        before @ middle @ after;
      },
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

  let current = m => Share.current(scratchpads(m));
  let icons = (m: History.Model.t) =>
    m.current.globals.settings.secondary_icons;

  /* Compare the chats themselves. Counting replies misses a change of chat. */
  let contents = (sp: ScratchMode.Scratchpad.t) =>
    switch (sp.kind) {
    | Code({ agent, _ }) => (
        Law.slide_text(sp),
        Agent.Persistent.sexp_of_t(Agent.Persistent.persist(agent)),
      )
    | Drv(_) => fail("expected a code slide")
    };

  let hydrate = (pad: ScratchMode.Scratchpad.t) =>
    pad.dormant
      ? Persist.load_scratchpad(
          ~settings=Share.settings,
          "scratch",
          pad.name,
        )
      : pad;

  /* Read dormant slides before import can overwrite their keys. */
  let snapshot = m => {
    let deck = scratchpads(m);
    {
      ...deck,
      scratchpads: List.map(deck.scratchpads, ~f=hydrate),
    };
  };

  /* A saved slide has the same text and every chat, including the current one. */
  let same_slide = (before: ScratchMode.Scratchpad.t, after) => {
    let (text, chats) = contents(before);
    let (restored, saved) = contents(hydrate(after));
    check(string, "saved text of " ++ before.name, text, restored);
    check(
      bool,
      "saved chats of " ++ before.name,
      true,
      Sexplib.Sexp.equal(chats, saved),
    );
  };

  /* The names keep their order. Only a link may open a different slide. */
  let same_slides =
      (
        ~current=true,
        expected: ScratchMode.Model.t,
        actual: ScratchMode.Model.t,
      ) => {
    let names = ScratchMode.Model.scratchpad_names;
    check(list(string), "saved names", names(expected), names(actual));
    if (current) {
      check(int, "saved index", expected.current, actual.current);
    };
    List.iter2_exn(
      expected.scratchpads, actual.scratchpads, ~f=(before, after)
      /* A placeholder has no independent text to compare with the store. */
      =>
        if (!before.dormant) {
          same_slide(before, after);
        }
      );
  };

  /* Saving also keeps the setting last seen on the page. */
  let saved = m => {
    same_slides(scratchpads(m), Share.load());
    check(
      bool,
      "saved icons",
      icons(m),
      Settings.Store.load().secondary_icons,
    );
  };

  let import_slide = (m, text) => {
    let data =
      switch (Share.selected_pad(text).kind) {
      | Code({ editor, _ }) =>
        CellEditor.Model.persist(editor)
        |> CellEditor.Model.sexp_of_persistent
        |> Sexplib.Sexp.to_string
      | Drv(_) => fail("expected code for import")
      };
    let m = run(m, Editors(Scratch(FinishImportScratchpad(Some(data)))));
    check(string, "imported text", text, Law.slide_text(current(m)));
    m;
  };

  let chat = (m, action) =>
    run(m, Editors(Scratch(AgentAction(ChatSystemAction(action)))));
  let remove_slide = m =>
    List.length(scratchpads(m).scratchpads) == 1
      ? m
      : FakePage.with_props(
          FakePage.window,
          FakePage.Js.[
            ("confirm", Unsafe.inject(wrap_callback(_ => _true))),
          ],
          () =>
          run(m, Editors(Scratch(DeleteSlide)))
        );

  let archive = (template: Export.all) => {
    let (default_current, default_names) = Editors.Store.scratch_defaults();
    {
      ...template,
      settings: Settings.Store.export(),
      scratch:
        Persist.export_all("scratch", ~default_current, ~default_names),
    }
    |> Export.yojson_of_all
    |> Yojson.Safe.to_string;
  };

  /* A link opens the sent program without changing any slide already there. */
  let opened = (before: ScratchMode.Model.t, pad, m) => {
    let deck = scratchpads(m);
    check(
      string,
      "linked program",
      Law.slide_text(pad),
      Law.slide_text(current(m)),
    );
    let n = List.length(before.scratchpads);
    check(
      bool,
      "at most the linked slide added",
      true,
      List.length(deck.scratchpads) <= n + 1,
    );
    same_slides(
      ~current=false,
      before,
      {
        ...deck,
        scratchpads: List.take(deck.scratchpads, n),
      },
    );
  };

  let open_link = (m, pad) => {
    let before = snapshot(m);
    let loaded = Share.with_share(pad, History.Model.load);
    opened(before, pad, loaded);
    loaded;
  };

  /* Import clears history and reopens the link if it is still in the address. */
  let restore = (m, (file, deck, setting), link) => {
    let load = () => run(m, Globals(FinishImportAll(Some(file))));
    let restored =
      switch (link) {
      | None => load()
      | Some(pad) => Share.with_share(pad, load)
      };
    check(
      bool,
      "import clears undo and redo",
      true,
      List.is_empty(restored.undo_stack)
      && List.is_empty(restored.redo_stack),
    );
    check(bool, "imported icons", setting, icons(restored));
    switch (link) {
    | None => same_slides(deck, scratchpads(restored))
    | Some(pad) =>
      opened(deck, pad, restored);
      QuickAndSlow.reach(imported_link);
    };
    restored;
  };

  let chat_count = m =>
    List.length(
      Haz3lcore.Id.Map.to_alist(conversation(m).chat_system.chat_map),
    );

  /* Delete the selected chat only when another can take its place. */
  let delete_chat = m => {
    let n = chat_count(m);
    if (n < 2) {
      m;
    } else {
      let next = chat(m, DeleteChat(conversation(m).chat_system.current));
      check(int, "one chat removed", n - 1, chat_count(next));
      QuickAndSlow.reach(deleted_chat);
      next;
    };
  };

  let reload = (m, load) => {
    let before = snapshot(m);
    let restored = load();
    same_slides(before, scratchpads(restored));
    check(bool, "reloaded icons", icons(m), icons(restored));
    restored;
  };

  /* The file survives a page load. Opening a new address replaces the link. */
  let session = template => {
    let file = ref(None);
    let link = ref(None);
    let follow = (m, pad) => {
      link := Some(pad);
      open_link(m, pad);
    };
    let take = (m: History.Model.t, step) =>
      switch (step) {
      | Say => say(m)
      | Rename(name) => renaming(m, name)
      | Add => run(m, Editors(Scratch(AddSlide)))
      | GoTo(i) =>
        run(m, slide(i % List.length(scratchpads(m).scratchpads)))
      | Undo => List.is_empty(m.undo_stack) ? m : run(m, undo)
      | Redo => List.is_empty(m.redo_stack) ? m : run(m, redo)
      | Type(s) => run(m, Test_Undo.insert(s))
      | Erase =>
        /* At the start of the line the editor may decline this key. */
        Test_EditSequence.step(ref(""), m, Edit(Destruct(Line(Left))))
      | Delete => remove_slide(m)
      | Reset => run(m, Editors(Scratch(ResetCurrent)))
      | Toggle => run(m, Globals(Set(SecondaryIcons)))
      | ImportSlide(text) => import_slide(m, text)
      | NewChat => chat(m, NewChat("", ""))
      | DeleteChat => delete_chat(m)
      | Reload =>
        link := None;
        reload(m, History.Model.load);
      | BadLink =>
        link := None;
        reload(m, () =>
          Share.with_query("name=Bad&share=100%25", History.Model.load)
        );
      | OpenLink(name, text) => follow(m, Share.selected_pad(~name, text))
      | OwnLink => follow(m, current(m))
      | Export =>
        file := Some((archive(template), snapshot(m), icons(m)));
        m;
      | Import =>
        Option.value_map(file^, ~default=m, ~f=f => restore(m, f, link^))
      };
    (m, step) => {
      let m = take(m, step);
      Page.Store.save(m.current);
      saved(m);
      m;
    };
  };

  let holds = steps =>
    TestStore.with_clean_store(
      () => {
        let template = Test_LivePage.small_export(Off);
        prepare_import();
        let start = say(open_in(Scratch));
        Page.Store.save(start.current);
        saved(start);
        ignore(List.fold(steps, ~init=start, ~f=session(template)));
        true;
      },
      (),
    );

  let tests =
    QuickAndSlow.law(
      ~quick=2,
      ~count=300,
      ~aims=[imported_link, deleted_chat],
      "saving keeps the slides and conversations through edits, links and imports",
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
    quick(
      "instructor edits survive student mode",
      instructor_edits_survive_student_mode,
    ),
    quick(
      "untouched instructor cells are not stored",
      untouched_instructor_cells_are_not_stored,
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
    quick(
      "slide names keep the store's keys apart",
      slide_names_keep_the_keys_apart,
    ),
    quick("leaving a busy conversation", leaving_a_busy_conversation),
    quick("the mode menu shows the mode after undo", mode_menu_follows_undo),
  ]
  @ Law.tests
  @ ConversationLaw.tests,
);
