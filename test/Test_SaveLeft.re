open Alcotest;
open Web;
module H = Virtual_dom_test_helpers.Node_helpers;

/* What leaves the screen is saved. Autosave saves only what is on screen, a
   second after the last edit, so nothing here waits for it (or runs it, but
   where a test says so): each test makes an edit and leaves at once. */

let with_clean_store = TestStore.with_clean_store;

let run =
    (~schedule_action=ignore, m: History.Model.t, action: Page.Update.t)
    : History.Model.t =>
  History.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action,
    action,
    m,
  ).
    model;
let run_all = (~schedule_action=ignore, m, actions) =>
  List.fold(actions, ~init=m, ~f=run(~schedule_action));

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

/* A file of a small saved state, but no documentation. */
let file_without_documentation = () => {
  let file =
    {
      ...Test_LivePage.small_export(Off),
      documentation: "",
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
let busy = (~seq=0, m: History.Model.t): History.Model.t => {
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
              main_llm_seq: seq,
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
      | Code({ agent, _ }) when !sp.dormant =>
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
      | Code(_)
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

let quick = (name, f) => test_case(name, `Quick, f);

let agent_action = (a): Page.Update.t => Editors(Scratch(AgentAction(a)));

/* A request sent from the conversation on screen, and its server's answer.
   What either one schedules is added to `queue`. */
let send = (~queue, m: History.Model.t): (History.Model.t, string => unit) => {
  module J = Js_of_ocaml.Js;
  let seq = AgentFlight.fresh();
  let request =
    J.Unsafe.eval_string(
      {|({open(){}, setRequestHeader(){}, send(){}, abort(){},
          answer(text){
            this.status = 200;
            this.readyState = 4;
            this.responseText = text;
            this.onreadystatechange();
          }})|},
    );
  let m = busy(~seq, m);
  let settings = m.current.globals.settings;
  let m = {
    ...m,
    current: {
      ...m.current,
      globals: {
        ...m.current.globals,
        settings: {
          ...settings,
          agent_globals: Test_AgentControlFlow.stream_settings.agent_globals,
        },
      },
    },
  };
  let m =
    FakePage.with_props(
      FakePage.window,
      [("XMLHttpRequest", J.Unsafe.inject(J.wrap_callback(() => request)))],
      () =>
      run(
        ~schedule_action=Queue.enqueue(queue),
        m,
        agent_action(
          DoRetryApiSend(conversation(m).chat_system.current, 0, seq),
        ),
      )
    );
  let answer = content => {
    let chunk =
      {|data: {"choices": [{"delta": {"content": "|} ++ content ++ {|"}}]}|};
    J.Unsafe.meth_call(
      request,
      "answer",
      [|J.Unsafe.inject(J.string(chunk ++ "\n"))|],
    );
  };
  (m, answer);
};

/* Undo may return to an outstanding request, but never to a consumed or
   cancelled one. The reply joins the queue after `before` has run and
   `ahead` is waiting. */
let undo_reply = (~before, ~ahead, ~accepted) =>
  with_clean_store(() => {
    let queue = Queue.create();
    let (m, answer) = send(~queue, open_in(Scratch));
    let m = run_all(m, [paste, switch_mode(Tutorial), ...before]);
    Queue.clear(queue);
    Queue.enqueue_all(queue, ahead);
    answer("after Undo");
    /* As in the app, a page refuses the actions of another mode. */
    let m =
      Queue.fold(queue, ~init=m, ~f=(m, action) =>
        try(run(m, action)) {
        | Updated.InvalidAction => m
        }
      );
    let m =
      switch (m.current.editors) {
      | Tutorial(_) => run(m, undo)
      | Scratch(_)
      | Documentation(_)
      | Exercises(_)
      | Config(_) => m
      };
    let agent = conversation(m);
    let chat =
      ChatSystem.Utils.find_chat(
        agent.chat_system.current,
        agent.chat_system,
      );
    check(
      bool,
      "reply accepted",
      accepted,
      String.equal(Chat.Utils.current_tail(chat).content, "after Undo"),
    );
    let waiting = m => Option.is_some(conversation(m).awaiting_response);
    check(bool, "request settled", false, waiting(m));
    check(bool, "request stays settled", false, waiting(run(m, undo)));
  });

/* Adding a slide retains the original slide in the page. Its copy of
   the request cannot tell us whether the reply has already been dropped. */
let undo_slide_reply =
  with_clean_store(() => {
    let queue = Queue.create();
    let (m, answer) = send(~queue, open_in(Scratch));
    let original = conversation(m).chat_system.current;
    let away = run(m, Editors(Scratch(AddSlide)));
    answer("while on slide two");
    let delivered = Queue.fold(queue, ~init=away, ~f=(m, a) => run(m, a));
    let restored = conversation(run(delivered, undo));
    check(
      bool,
      "original slide restored",
      true,
      Util.Id.equal(original, restored.chat_system.current),
    );
    check(
      bool,
      "discarded reply is settled",
      false,
      AgentSend.busy_for_send(restored),
    );
  });

let undo_pending_dispatch = (~queued) =>
  with_clean_store(() => {
    let start = open_in(Scratch);
    let id = conversation(start).chat_system.current;
    let defer = Agent.Update.defer_dispatch_send;
    let saved = defer^;
    let callback = ref(() => ());
    let scheduled = Queue.create();
    let schedule_action = Queue.enqueue(scheduled);
    defer := (f => callback := f);
    let sent =
      Exn.protect(
        ~finally=() => defer := saved,
        ~f=
          () =>
            run_all(
              ~schedule_action,
              start,
              [
                agent_action(
                  SendMessage(Message.Utils.mk_user_message("hi"), id),
                ),
                switch_mode(Tutorial),
              ],
            ),
      );

    let fire = () => {
      check(bool, "no early dispatch", true, Queue.is_empty(scheduled));
      callback^();
    };
    if (queued) {
      fire();
    };
    let restored = run(~schedule_action, sent, undo);
    let seq = conversation(restored).main_llm_seq;
    check(
      bool,
      "dispatch still pending",
      true,
      Option.equal(
        Util.Id.equal,
        Some(id),
        conversation(restored).pending_dispatch_send,
      ),
    );
    if (!queued) {
      fire();
    };
    check(
      bool,
      "callback schedules one dispatch for the restored chat",
      true,
      Poly.equal(
        Queue.to_list(scheduled),
        [agent_action(DispatchSend(id, seq))],
      ),
    );
    let delivered = run(restored, Queue.dequeue_exn(scheduled));
    check(
      bool,
      "dispatch consumed",
      true,
      Option.is_none(conversation(delivered).pending_dispatch_send),
    );
    check(bool, "dispatch retired", false, AgentFlight.live(seq));
  });

/* A server backoff has no open stream, but its timer still owns the send. */
let undo_retry = (~queued) =>
  with_clean_store(() => {
    module J = Js_of_ocaml.Js;
    let seq = AgentFlight.fresh();
    let start = open_in(Scratch) |> busy(~seq);
    let id = conversation(start).chat_system.current;
    let callback = ref(() => ());
    let timer =
      J.Unsafe.inject(
        J.wrap_callback((f, _) => {
          callback := (() => J.Unsafe.fun_call(f, [||]));
          0;
        }),
      );
    let queue = Queue.create();
    let waiting =
      FakePage.with_props(FakePage.window, [("setTimeout", timer)], () =>
        run(
          ~schedule_action=Queue.enqueue(queue),
          start,
          agent_action(RetryApiError(id, 0, seq)),
        )
      );
    let away = run(waiting, switch_mode(Documentation));
    if (queued) {
      callback^();
    };
    let restored = run(away, undo);
    let stopped = run(restored, agent_action(StopAgenticLoop));
    check(
      int,
      "retry sequence restored",
      seq,
      conversation(restored).main_llm_seq,
    );
    check(
      bool,
      "waiting for retry",
      true,
      Option.equal(
        Util.Id.equal,
        Some(id),
        conversation(restored).awaiting_response,
      ),
    );
    if (!queued) {
      callback^();
    };
    check(
      bool,
      "only a fired retry was queued",
      true,
      Poly.equal(
        Queue.to_list(queue),
        queued ? [agent_action(DoRetryApiSend(id, 0, seq))] : [],
      ),
    );
    let again = run(stopped, undo);
    check(
      bool,
      "cancelled retry stays cancelled",
      true,
      Option.is_none(conversation(again).awaiting_response),
    );
  });

let undo_delete =
  with_clean_store(() => {
    let start = open_in(Scratch);
    let id = conversation(start).chat_system.current;
    let sent =
      run(
        start,
        agent_action(
          SendMessage(Message.Utils.mk_user_message("before_delete"), id),
        ),
      );
    let m =
      run_all(
        sent,
        [
          agent_action(ChatSystemAction(DeleteChat(id))),
          agent_action(DispatchSend(id, conversation(sent).main_llm_seq)),
          undo,
        ],
      );
    let agent = conversation(m);
    let chat = ChatSystem.Utils.find_chat(id, agent.chat_system);
    check(
      string,
      "transcript restored",
      "before_delete",
      Chat.Utils.current_tail(chat).content,
    );
    check(
      bool,
      "dispatch not revived",
      true,
      Option.is_none(agent.pending_dispatch_send),
    );
  });

/* Queued retries (server backoff and empty-response retry) stay live until
   History takes their action from the queue, whether on the original slide
   or discarded elsewhere. */
module RetryUndoLaw = {
  type kind =
    | ServerError
    | EmptyReply;

  type leave =
    | NextSlide
    | OtherMode;

  let kind_gen = QCheck.Gen.oneof_list([ServerError, EmptyReply]);
  let leave_gen = QCheck.Gen.oneof_list([NextSlide, OtherMode]);

  let cases =
    QCheck.make(
      ~print=
        ((kind, leave, undo_before, extra_bounce)) =>
          Printf.sprintf(
            "(%s, %s, undo_before=%b, bounce=%b)",
            switch (kind) {
            | ServerError => "ServerError"
            | EmptyReply => "EmptyReply"
            },
            switch (leave) {
            | NextSlide => "AddSlide"
            | OtherMode => "SwitchMode"
            },
            undo_before,
            extra_bounce,
          ),
      QCheck.Gen.(quad(kind_gen, leave_gen, bool, bool)),
    );

  /* Queue one retry from an in-flight request on Scratch slide 1. */
  let queue_retry = (kind: kind) => {
    module J = Js_of_ocaml.Js;
    let seq = AgentFlight.fresh();
    let start = open_in(Scratch) |> busy(~seq);
    let id = conversation(start).chat_system.current;
    let queue = Queue.create();
    let waiting =
      switch (kind) {
      | ServerError =>
        let callback = ref(() => ());
        let timer =
          J.Unsafe.inject(
            J.wrap_callback((f, _) => {
              callback := (() => J.Unsafe.fun_call(f, [||]));
              0;
            }),
          );
        let m =
          FakePage.with_props(FakePage.window, [("setTimeout", timer)], () =>
            run(
              ~schedule_action=Queue.enqueue(queue),
              start,
              agent_action(RetryApiError(id, 0, seq)),
            )
          );
        callback^();
        m;
      | EmptyReply =>
        let empty = Test_AgentControlFlow.mk_reply(~content="", []);
        run(
          ~schedule_action=Queue.enqueue(queue),
          start,
          agent_action(HandleLLMResponse(empty, id, seq, 1)),
        );
      };
    (waiting, id, seq, Queue.dequeue_exn(queue));
  };

  /* Undo before the queued retry leaves the queue preserves the pending retry. */
  let pending_retry_survives_undo = (~id, ~seq, restored: History.Model.t) =>
    if (!
          Option.equal(
            Util.Id.equal,
            Some(id),
            conversation(restored).awaiting_response,
          )) {
      QCheck.Test.fail_report(
        "pending_retry_survives_undo: awaiting_response was cleared early",
      );
    } else if (!AgentFlight.live(seq)) {
      QCheck.Test.fail_report(
        "pending_retry_survives_undo: queued retry flight was retired early",
      );
    };

  /* Delivering a queued retry on the restored slide consumes and retires it. */
  let delivered_retry_retires_flight = (~seq, delivered: History.Model.t) =>
    if (AgentFlight.live(seq)) {
      QCheck.Test.fail_report(
        "delivered_retry_retires_flight: flight remained live after delivery",
      );
    } else if (AgentSend.busy_for_send(conversation(delivered))) {
      QCheck.Test.fail_report(
        "delivered_retry_retires_flight: chat stayed busy after unconfigured retry",
      );
    };

  /* A retry discarded on another slide or mode retires its flight so Undo
     restores an idle chat instead of waiting forever. */
  let discarded_retry_leaves_restored_chat_idle =
      (~seq, restored: History.Model.t) =>
    if (AgentFlight.live(seq)) {
      QCheck.Test.fail_report(
        "discarded_retry_leaves_restored_chat_idle: discarded retry stayed live",
      );
    } else if (AgentSend.busy_for_send(conversation(restored))) {
      QCheck.Test.fail_report(
        "discarded_retry_leaves_restored_chat_idle: restored chat stayed busy after discarded retry",
      );
    };

  let holds = ((kind, leave, undo_before, extra_bounce)) => {
    with_clean_store(
      () => {
        let (waiting, id, seq, queued_action) = queue_retry(kind);
        let leave_action: Page.Update.t =
          switch (leave) {
          | NextSlide => Editors(Scratch(AddSlide))
          | OtherMode => switch_mode(Documentation)
          };
        let away = run(waiting, leave_action);
        let away = extra_bounce ? run_all(away, [undo, redo]) : away;
        if (undo_before) {
          let restored = run(away, undo);
          pending_retry_survives_undo(~id, ~seq, restored);
          let delivered = run(restored, queued_action);
          delivered_retry_retires_flight(~seq, delivered);
        } else {
          let after_discard = run(away, queued_action);
          let restored = run(after_discard, undo);
          discarded_retry_leaves_restored_chat_idle(~seq, restored);
        };
      },
      (),
    );
    true;
  };

  let tests =
    QuickAndSlow.law(
      ~quick=16,
      ~count=80,
      "Undo preserves queued retries until taken or discarded",
      cases,
      holds,
    );
};

let tests = (
  "SaveLeft",
  [
    quick(
      "undo mode switch before reply",
      undo_reply(~before=[undo, redo, undo], ~ahead=[], ~accepted=true),
    ),
    quick(
      "undo mode switch queued ahead of reply",
      undo_reply(~before=[], ~ahead=[undo], ~accepted=true),
    ),
    quick(
      "undo mode switch after reply",
      undo_reply(~before=[], ~ahead=[], ~accepted=false),
    ),
    quick(
      "undo mode switch and stop queued ahead of reply",
      undo_reply(
        ~before=[],
        ~ahead=[undo, agent_action(StopAgenticLoop)],
        ~accepted=false,
      ),
    ),
    quick(
      "undo mode switch before dispatch",
      undo_pending_dispatch(~queued=false),
    ),
    quick(
      "undo queued ahead of dispatch",
      undo_pending_dispatch(~queued=true),
    ),
    quick("undo mode switch during retry", undo_retry(~queued=false)),
    quick("undo queued ahead of retry", undo_retry(~queued=true)),
    quick("undo chat deletion", undo_delete),
    quick("undo adding a slide after a discarded reply", undo_slide_reply),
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
  @ ConversationLaw.tests
  @ RetryUndoLaw.tests,
);
