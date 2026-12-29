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

let update = (m: History.Model.t, action: Page.Update.t) =>
  History.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action=_ => (),
    action,
    m,
  );
let run = (m, action) => update(m, action).model;
let run_all = (m, actions) => List.fold(actions, ~init=m, ~f=run);

/* As on a page load: the slide each mode opens at first, unless stored. */
let open_in = (mode: Editors.Model.mode): History.Model.t => {
  Editors.StoreMode.save(mode);
  History.Model.load();
};

let mark = "zq";
let marked = String.is_substring(~substring=mark);

let stored_code = (mode, name) =>
  switch (
    SlideStore.load_slide(~settings=Language.CoreSettings.on, mode, name).kind
  ) {
  | Code({ editor, _ }) => CellEditor.Model.to_string(editor)
  | Drv(_) => fail("expected code")
  };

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
    let stored = () => marked(stored_code(Documentation, name));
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

/* Undo rebuilds the page around the present conversations, but a slide that it
   does not change is not saved again. */
let undo_saves_only_what_changed =
  with_clean_store(() => {
    let key = SlideStore.slide_key(Scratch, "Scratchpad 1");
    let m =
      run_all(open_in(Scratch), [Editors(Scratch(AddSlide)), paste]);
    HazelDB.kv_save(key, mark);
    let _: History.Model.t = run(m, undo);
    check(option(string), "as it was", Some(mark), HazelDB.kv_get(key));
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

let deck = (m: History.Model.t): SlideDeck.t =>
  switch (m.current.editors) {
  | Scratch(m)
  | Documentation(m) => m
  | Tutorial(_)
  | Exercises(_)
  | Config(_) => fail("not on a slide")
  };

let slide_on_page = m => SlideDeck.current(deck(m));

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
        |> SlideActions.add_shared(~settings, ~name=mine, ~text);
      SlideStore.save_current(~autosave=false, Scratch, loaded);
      (SlideDeck.current(loaded).name, SlideDeck.names(loaded));
    };
    let stored = stored_code(Scratch);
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
      |> SlideActions.add_shared(~settings, ~name=conversation, ~text="5");
    check(
      string,
      "not the key of a conversation",
      conversation ++ " (shared)",
      SlideDeck.current(loaded).name,
    );
    let loaded =
      Editors.Store.load_scratch(~settings)
      |> SlideActions.add_shared(~settings, ~name="_meta", ~text="5");
    check(
      string,
      "not the key of the slide list",
      "_meta (shared)",
      SlideDeck.current(loaded).name,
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
      SlideActions.add_shared(~settings, ~name="B", ~text="1 + 2", scratch)
      |> (
        m => {
          /* as renamed by hand */
          let renamed: ScratchMode.Model.t = {
            ...m,
            slides:
              List.map(m.slides, ~f=sp =>
                String.equal(sp.name, "B")
                  ? {
                    ...sp,
                    name: other,
                  }
                  : sp
              ),
          };
          SlideStore.save_current(~autosave=false, Scratch, renamed);
          renamed;
        }
      );
    let stored = () => HazelDB.kv_get(SlideStore.slide_key(Scratch, other));
    let before = stored();
    check(bool, "stored", true, Option.is_some(before));
    let loaded =
      Editors.Store.load_scratch(~settings)
      |> SlideActions.add_shared(~settings, ~name, ~text="3 + 4");
    SlideStore.save_current(~autosave=false, Scratch, loaded);
    check(option(string), "the text is kept", before, stored());
    check(
      string,
      "another name",
      name ++ " (shared)",
      SlideDeck.current(loaded).name,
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

/* Says yes to every question, but gives no name when asked for one. */
let cancelling = f => {
  let returning = (value): Js_of_ocaml.Js.Unsafe.any =>
    Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.wrap_callback(_ => value));
  FakePage.with_props(
    FakePage.window,
    [
      (
        "confirm",
        returning(Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js._true)),
      ),
      (
        "prompt",
        returning(Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.null)),
      ),
    ],
    f,
  );
};

/* Deleting the only slide of Documentation asks for the name of a new one. */
let last_slide_stays_without_a_new_name =
  with_clean_store(() => {
    let name = List.hd_exn(snd(Editors.Store.doc_defaults()));
    SlideStore.save_meta(
      Documentation,
      {
        current: 0,
        names: [name],
      },
    );
    let m = open_in(Documentation);
    let m = cancelling(() => run(m, Editors(Scratch(DeleteSlide))));
    check(
      list(string),
      "the slide stays",
      [name],
      SlideDeck.names(deck(m)),
    );
    check(int, "nothing to undo", 0, List.length(m.undo_stack));
  });

/* A prompt for a name that is cancelled, or answered with the name the slide
   has, changes nothing. */
let no_step_for_an_unchanged_deck =
  with_clean_store(() => {
    let m = run_all(open_in(Documentation), [paste, undo]);
    let added =
      cancelling(() =>
        run_all(
          m,
          [Editors(Scratch(AddSlide)), Editors(Scratch(AddDrvSlide))],
        )
      );
    let same_name =
      answering([slide_on_page(m).name], () =>
        run(m, Editors(Scratch(RenameSlide)))
      );
    List.iter(
      [added, same_name],
      ~f=(after: History.Model.t) => {
        check(int, "undo", 0, List.length(after.undo_stack));
        check(int, "redo", 1, List.length(after.redo_stack));
      },
    );
  });

/* Neither text of another kind nor a value of another type is a slide. */
let import_of_another_file_changes_nothing =
  with_clean_store(() => {
    let m = run_all(open_in(Scratch), [paste, undo]);
    let said = ref([]);
    let alert = message =>
      said := [Js_of_ocaml.Js.to_string(message), ...said^];
    let import = (file): History.Model.t =>
      FakePage.with_props(
        FakePage.window,
        [
          (
            "alert",
            Js_of_ocaml.Js.Unsafe.inject(
              Js_of_ocaml.Js.wrap_callback(alert),
            ),
          ),
        ],
        () =>
        run(m, Editors(Scratch(FinishImportScratchpad(Some(file)))))
      );
    let files = ["", "let x = (1 in x", "((editor 1))"];
    List.iter(
      files,
      ~f=file => {
        let after = import(file);
        check(bool, "same slide", true, phys_equal(deck(after), deck(m)));
        check(int, "undo", 0, List.length(after.undo_stack));
        check(int, "redo", 1, List.length(after.redo_stack));
      },
    );
    check(
      int,
      "told once for each",
      List.length(files),
      List.length(said^),
    );
    let slide_file =
      Slide.blank_editor()
      |> CellEditor.Model.persist
      |> CellEditor.Model.sexp_of_persistent
      |> Sexplib.Sexp.to_string;
    check(
      int,
      "a slide is imported",
      1,
      List.length(import(slide_file).undo_stack),
    );
    check(int, "without a word", List.length(files), List.length(said^));
  });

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

/* Slide `i` under another name, with no check of it */
let named = (m: History.Model.t, i: int, name: string): History.Model.t => {
  let d: SlideDeck.t = deck(m);
  let { SlideDeck.slides, current } = d;
  let renamed = {
    ...List.nth_exn(slides, i),
    name,
  };
  {
    ...m,
    current: {
      ...m.current,
      editors:
        Scratch({
          current,
          slides: Util.ListUtil.put_nth(i, renamed, slides),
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
      SlideDeck.names(deck(History.Model.load())),
    );
    /* A name given by number is new in the same way. A slide can have such a
       name from before it was refused. */
    let m = named(m, 1, "Scratchpad 2:agent");
    check(
      list(string),
      "the number whose conversation has a slide's key is passed over",
      ["Scratchpad 1", "Scratchpad 2:agent", "Scratchpad 3"],
      SlideDeck.names(deck(run(m, add))),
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
    SlideDeck.names(deck(m)),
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
  let { slides, current }: ScratchMode.Model.t = deck(m);
  let on_screen = List.nth_exn(slides, current);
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
          slides: Util.ListUtil.put_nth(current, on_screen, slides),
        }),
    },
  };
};

/* While a conversation goes on, autosave stores it only every 10 s; leaving
   the slide, after which autosave no longer sees it, stores all of it. */
let leaving_a_busy_conversation =
  with_clean_store(() => {
    let stored = () =>
      HazelDB.kv_get(SlideStore.agent_key(Scratch, "Scratchpad 1"))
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
    | Slide(SlideStore.mode, string) // by mode and name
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
    | Rename(string)
    | Delete
    | Reply
    | Panel(Settings.Update.t)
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
    | Slide(mode, name) => SlideStore.slide_key(mode, name)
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

  let slide_text = (slide: Slide.t) =>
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
    | Slide(mode, name) =>
      SlideStore.load_slide(~settings, mode, name) |> slide_text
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

  let slide_on_screen = (mode, { slides, current }: ScratchMode.Model.t) => {
    let slide = List.nth_exn(slides, current);
    (Slide(mode, slide.name), slide_text(slide));
  };
  let on_screen = (m: History.Model.t): (place, string) =>
    switch (m.current.editors) {
    | Scratch(m) => slide_on_screen(Scratch, m)
    | Documentation(m) => slide_on_screen(Documentation, m)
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
    let of_slide = ({ slides, current }: ScratchMode.Model.t): Page.Update.t =>
      switch (List.nth_exn(slides, current).kind) {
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

  let start = () => {
    HazelDB.kv_clear();
    let documentation = List.take(snd(Editors.Store.doc_defaults()), 3);
    SlideStore.save_meta(
      Documentation,
      {
        current: 0,
        names: documentation,
      },
    );
    let places =
      [Slide(Scratch, "Scratchpad 1")]
      @ List.map(documentation, ~f=name => Slide(Documentation, name))
      @ List.init(3, ~f=i => Lesson(i))
      @ List.map(Lazy.force(exercises), ~f=i => Exercise(i));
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
  let act = (~known=Fn.id, t: t, action): t => {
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

  let take = (t: t, step): t =>
    switch (step) {
    | Edit => act(act(t, cell(t.page)), paste)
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
    | Panel(action) => act(t, Globals(Set(action)))
    | GoTo(i) =>
      switch (t.page.current.editors) {
      | Scratch({ slides, _ })
      | Documentation({ slides, _ }) =>
        act(t, slide(i % List.length(slides)))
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
    | Rename(name) =>
      switch (t.now.here) {
      | Slide(mode, _)
          when !List.exists(t.now.seen, ~f=is_at(Slide(mode, name))) =>
        let known =
          List.map(~f=s =>
            is_at(t.now.here, s)
              ? {
                ...s,
                place: Slide(mode, name),
              }
              : s
          );
        answering([name], () =>
          act(~known, t, Editors(Scratch(RenameSlide)))
        );
      | Slide(_)
      | Lesson(_)
      | Exercise(_) => t
      }
    | Delete =>
      switch (t.now.here) {
      | Slide(_) =>
        let known = List.filter(~f=s => !is_at(t.now.here, s));
        /* asked for if the only documentation slide goes */
        answering(["A"], () =>
          act(~known, t, Editors(Scratch(DeleteSlide)))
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
          ...act(t, saying(t.page, reply)),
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
  let chat = (page, ~is_here, mode, name): string =>
    (
      is_here
        ? Some(Agent.Persistent.persist(conversation(page)))
        : SlideStore.load_agent(mode, name)
    )
    |> Option.value_map(~default="", ~f=conversation_text);

  let slides_seen = (mode, seen) =>
    List.filter_map(seen, ~f=({ place, _ }) =>
      switch (place) {
      | Slide(p, name) when Poly.equal(p, mode) => Some(name)
      | Slide(_)
      | Lesson(_)
      | Exercise(_) => None
      }
    );

  let check = ({ page, now: { seen, here }, replies, _ }: t) => {
    let (on_page, text) = on_screen(page);
    if (!Poly.equal(on_page, here)) {
      QCheck.Test.fail_reportf("at %s and not %s", key(on_page), key(here));
    };
    switch (here) {
    | Slide(mode, _) =>
      let sorted = List.sort(~compare=String.compare);
      let names = SlideDeck.names(deck(page));
      if (!
            List.equal(
              String.equal,
              sorted(names),
              sorted(slides_seen(mode, seen)),
            )) {
        QCheck.Test.fail_reportf(
          "the slides are %s",
          String.concat(~sep=", ", names),
        );
      };
    | Lesson(_)
    | Exercise(_) => ()
    };
    List.iter(
      seen,
      ~f=({ number, place, text: last_seen }) => {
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
        let replies =
          List.filter_map(replies, ~f=((slide, reply)) =>
            slide == number ? Some(reply) : None
          );
        switch (place) {
        | Slide(mode, name) when !List.is_empty(replies) =>
          let chat = chat(page, ~is_here, mode, name);
          List.iter(replies, ~f=substring =>
            if (!String.is_substring(chat, ~substring)) {
              QCheck.Test.fail_reportf("%s lost %s", key(place), substring);
            }
          );
        | Slide(_)
        | Lesson(_)
        | Exercise(_) => ()
        };
      },
    );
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
            ~init=start(),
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
      ~quick=10,
      ~count=200,
      ~parts=16,
      "the page and the store hold what was last seen",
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
    | GoTo(i) => run(m, slide(i % List.length(deck(m).slides)))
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
    List.iter(deck(m).slides, ~f=sp =>
      switch (sp.kind) {
      | Code({ agent, _ }) when !sp.dormant =>
        let held = said(Agent.Persistent.persist(agent));
        let stored =
          SlideStore.load_agent(Scratch, sp.name)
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
    quick(
      "undo of a rename after a mode switch",
      undo_of_a_rename_after_a_mode_switch,
    ),
    quick(
      "the last slide stays without a new name",
      last_slide_stays_without_a_new_name,
    ),
    quick(
      "no undo step for a prompt that changes nothing",
      no_step_for_an_unchanged_deck,
    ),
    quick(
      "importing a file that is not a slide changes nothing",
      import_of_another_file_changes_nothing,
    ),
    quick("undo saves only what it changes", undo_saves_only_what_changed),
    quick("an edit alone does not save", editing_does_not_save),
    quick("an export saves the page first", export_saves_the_page),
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
    quick("redo keeps a reply after reopening a dormant slide", () =>
      ignore(
        Law.holds([Edit, GoTo(2), Undo, GoTo(1), GoTo(2), Reply, Redo]),
      )
    ),
  ]
  @ Law.tests
  @ ConversationLaw.tests,
);
