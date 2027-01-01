open Alcotest;
open Web;
module H = Virtual_dom_test_helpers.Node_helpers;

/* What leaves the screen is saved. Autosave saves only what is on screen, a
   second after the last edit, so nothing here waits for it (or runs it, but
   where a test says so): each test makes an edit and leaves at once. */

let with_clean_store = TestStore.with_clean_store;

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
    switch (spec, kind) {
    | (Exercise.Code(_), `Code)
    | (Derivation(_), `Derivation)
    | (Theorem(_), `Theorem) => true
    | _ => false
    }
  )
  |> fst;

let first_spec = kind =>
  List.nth_exn(ExerciseSettings.exercises, index_of_kind(kind));

/* The editor of the answer to an exercise. */
let answer_editor = (kind): Editors.Selection.t =>
  Exercises(
    switch (kind) {
    | `Code => Code(Cell(YourImpl, MainEditor))
    | `Derivation => Derivation(InCell(Setup, MainEditor))
    | `Theorem => TheoremExercise(Lemmas(MainEditor))
    },
  );
let answer = (kind): Page.Update.t => MakeActive(answer_editor(kind));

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

/* Redo in another exercise leaves the first exercise undone and saved. */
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
          exercise(i),
          undo,
          exercise(i + 2),
        ],
      );
    check(bool, "undone", false, in_store(Exercises));
    let m = run(m, redo);
    check(bool, "redo in a third exercise", false, in_store(Exercises));
    let _: History.Model.t =
      run_all(m, [exercise(i), redo, exercise(i + 1)]);
    check(bool, "redone", true, in_store(Exercises));
  });

/* Undo on the first slide must leave the second as it was saved on departure. */
let undo_after_leaving =
  with_clean_store(() => {
    let name = List.nth_exn(snd(Editors.Store.doc_defaults()), 1);
    let stored = () =>
      ScratchMode.Persist.slide_key("doc", name)
      |> HazelDB.kv_get
      |> Option.exists(~f=marked);
    let m =
      run_all(open_in(Documentation), [paste, slide(1), paste, Save]);
    check(bool, "saved", true, stored());
    let _: History.Model.t = run_all(m, [undo, slide(0), undo]);
    check(bool, "the undone edit is gone from the store", false, stored());
  });

/* After undo, the next mode switch saves the restored lesson. */
let switch_after_undo =
  with_clean_store(() => {
    let m =
      run_all(
        open_in(Documentation),
        [switch_mode(Tutorial), lesson_cell, paste, Save],
      );
    check(bool, "saved", true, in_store(Lessons));
    let _: History.Model.t = run_all(m, [undo, switch_mode(Documentation)]);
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

/* Toggling instructor mode neither edits nor undoes the hidden tests. */
let live_instructor_toggle =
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
    let m = run_all(m, [lesson(1), undo]);
    check(
      bool,
      "instructor mode stays off",
      false,
      m.current.globals.settings.instructor_mode,
    );
    check(bool, "the hidden tests stay saved", true, stored());
  });

let stored_exercise = kind =>
  first_spec(kind)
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
    switch (first_spec(`Derivation)) {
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
    let spec = first_spec(`Code);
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

/* An incompatible file is refused before even the pre-import save. */
let incompatible_import =
  with_clean_store(() => {
    let all = Test_LivePage.small_export(Off);
    let m = run(open_in(Scratch), paste);
    check(int, "one edit", 1, List.length(m.undo_stack));
    let stored = HazelDB.cache^;
    let refuse = json => {
      let file = Yojson.Safe.to_string(json);
      check_raises("import refused", ExportFormat.Refused, () =>
        ignore(run(m, Globals(FinishImportAll(Some(file)))))
      );
      check(
        bool,
        "store unchanged",
        true,
        phys_equal(stored, HazelDB.cache^),
      );
    };
    switch (Export.to_json(all)) {
    | `Assoc(fields) =>
      let payload = List.Assoc.find_exn(fields, "data", ~equal=String.equal);
      refuse(payload);
      refuse(`Assoc([("format", `Int(999)), ("data", payload)]));
    | _ => fail("expected a versioned export")
    };
    refuse(
      Export.to_json({
        ...all,
        settings: "(999 ())",
      }),
    );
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
        /* The log and ordinary imports share the refusal handler. */
        =>
          Logged.Update.update(
            ~import_log=_ => (),
            ~get_log_and=_ => (),
            ~schedule_action=_ => (),
            Globals(FinishImportAll(Some(file))),
            {
              ...Logged.Model.load(),
              current: before,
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

let confirming = f => {
  let yes = Js_of_ocaml.Js.(wrap_callback(_ => _true));
  FakePage.with_props(
    FakePage.window,
    [("confirm", Js_of_ocaml.Js.Unsafe.inject(yes))],
    f,
  );
};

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
let rename_after_a_mode_switch =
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
    let back =
      run_all(m, [switch_mode(Documentation), undo, switch_mode(Scratch)]);
    check("return to Scratch", "Renamed", back);
    check("undo leaves the new name", "Renamed", run(back, undo));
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
let renamed_and_undone = (~renames: list(string), ~expected, ()) => {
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
    "only the last rename is undone",
    [expected],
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
      Some("Documentation"),
      mode_menu_value(run(m, undo)),
    );
  });

/* The page and store agree on the last text of each slide at its own
   point in history. Replies and panel changes stay current throughout. */
module Law = {
  type place =
    | Slide(string, string) // by key prefix and name
    | Lesson(int)
    | Exercise(int);

  /* GoTo stays in the mode. Undo and redo also run on empty histories. */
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
  let editing = last => {
    QCheck.Gen.[
      (6, map(n => Edit(n), int_bound(99))),
      (6, map(i => GoTo(i), int_bound(last))),
      (6, return(Undo)),
      (4, return(Redo)),
    ];
  };
  let steps = (~quick) => {
    open QCheck.Gen;
    let edit = map(n => Edit(n), int_bound(99));
    let step =
      oneof_weighted(
        editing(2)
        @ [
          (1, return(Save)),
          (3, return(Reply)),
          (2, return(Delete)),
          /* few names, so that one takes a name that another had */
          (
            2,
            map(
              name => Rename(name),
              oneof_list(["A", "B", "Scratchpad 1"]),
            ),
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
        ],
      );
    /* Redo is available only on returning to the edited slide. */
    let redo_elsewhere = {
      let* i = int_bound(2);
      let* change = edit;
      let* before = list_size(int_bound(3), step);
      let+ after = list_size(int_bound(3), step);
      before
      @ [
        GoTo(i),
        change,
        Undo,
        GoTo((i + 1) mod 3),
        change,
        GoTo((i + 2) mod 3),
        Redo,
        GoTo(i),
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
        change,
        GoTo(i),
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
    /* A newer edit on this slide goes first. An addition still expires. */
    let interrupted = {
      let* change = edit;
      let+ other = edit;
      [
        GoTo(1),
        change,
        Delete,
        other,
        Undo,
        Undo,
        GoTo(0),
        Undo,
        Add(NewCode),
        GoTo(0),
        change,
        Undo,
        GoTo(3),
        Undo,
      ];
    };
    /* Edits and undos on another slide cannot delay this slide's turn. */
    let elsewhere = {
      let* change = edit;
      let+ other = edit;
      [
        change,
        GoTo(1),
        Delete,
        GoTo(1),
        other,
        GoTo(0),
        Undo,
        GoTo(2),
        Undo,
        GoTo(1),
        Redo,
        GoTo(1),
        Redo,
      ];
    };
    /* Redo deletions in either order, including a last-slide replacement
       whose default name is now in use. */
    let restored = {
      let* change = edit;
      let+ first = int_bound(2);
      let last = first == 2 ? [Delete, Undo] : [];
      [Rename("A"), GoTo(1), change, GoTo(0), Delete, Delete]
      @ last
      @ [Undo, Undo, GoTo(first), Redo, GoTo(0), Redo, Undo, Undo];
    };
    /* Restore from a different position, with the old name already in use. */
    let reused = {
      let* change = edit;
      let+ other = edit;
      [
        GoTo(1),
        change,
        Delete,
        GoTo(1),
        Rename("Two"),
        other,
        Undo,
        Undo,
        Redo,
        Undo,
        Undo,
        GoTo(2),
        Undo,
        Redo,
      ];
    };
    /* Switching away ends an addition or rename, even on returning. */
    let visit = {
      let+ change = oneof_list([Add(NewCode), Add(NewDrv), Rename("New")]);
      [
        GoTo(1),
        change,
        Undo,
        Redo,
        GoTo(0),
        GoTo(1),
        Undo,
        GoTo(3),
        Undo,
      ];
    };
    /* Restore an edit through deletion, then visit a new derivation. */
    let layout = {
      let* change = edit;
      let+ other = edit;
      [
        GoTo(1),
        change,
        Reply,
        GoTo(0),
        Delete,
        Undo,
        GoTo(1),
        Undo,
        Redo,
        GoTo(0),
        Redo,
        Add(NewDrv),
        GoTo(0),
        other,
        GoTo(2),
        Undo,
        GoTo(0),
        Undo,
        GoTo(2),
        change,
        Undo,
        Undo,
        Redo,
        Redo,
        GoTo(0),
        Redo,
      ];
    };
    QCheck.make(
      ~print=QCheck.Print.list(show_step),
      ~shrink=QCheck.Shrink.list,
      quick
        ? oneof([interrupted, across_reply, replace_only])
        : oneof_weighted([
            (1, interrupted),
            (1, elsewhere),
            (1, restored),
            (1, reused),
            (1, visit),
            (1, layout),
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
  /* The reference history uses the stable numbers from the reply check,
     independent of names, shifting positions and the page's history. */
  type subject =
    | Program(int)
    | Names(string)
    | Removal(string)
    | Replacement(string);
  type revision = {
    subject,
    destination: int,
    previous: view,
  };

  /* The page, with what was last seen: now, and at each entry of the page's undo
     and redo stacks. A reply, with the number of its slide, is in no history. */
  type t = {
    page: History.Model.t,
    now: view,
    undo: list(revision),
    redo: list(revision),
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

  let current = v => List.find_exn(v.seen, ~f=is_at(v.here));

  let belongs = (prefix, s) =>
    switch (s.place) {
    | Slide(p, _) => String.equal(prefix, p)
    | Lesson(_)
    | Exercise(_) => false
    };

  /* An addition or rename lives for one turn. A replacement that has
     since been used is a slide in its own right. */
  let advance = t => {
    let keep = r =>
      switch (r.subject) {
      | Names(_) => false
      | _ => true
      };
    let remember = r =>
      switch (r.subject) {
      | Replacement(p) => {
          ...r,
          subject: Removal(p),
        }
      | _ => r
      };
    {
      ...t,
      undo: List.filter(t.undo, ~f=keep) |> List.map(~f=remember),
      redo: List.filter(t.redo, ~f=keep),
    };
  };

  let record = (t, subject, now) => {
    let revision = {
      subject,
      destination: current(now).number,
      previous: t.now,
    };
    let branches = r =>
      switch (subject, r.subject) {
      | (Program(i), Program(j)) => i == j
      | (
          Names(p) | Removal(p) | Replacement(p),
          Names(q) | Removal(q) | Replacement(q),
        ) =>
        String.equal(p, q)
      | _ => false
      };
    ([revision, ...t.undo], List.filter(t.redo, ~f=r => !branches(r)));
  };

  /* `known` tells what becomes of what was seen before by the action itself. */
  let act = (~known=Fn.id, ~step=?, t: t, action): t => {
    let result = update(t.page, action);
    let page = result.model;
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
    let historic = result.historic;
    let t = historic || !Poly.equal(here, t.now.here) ? advance(t) : t;
    if (Option.exists(step, ~f=expected => !Bool.equal(expected, historic))) {
      QCheck.Test.fail_reportf(
        "wrong history step for %s",
        Page.Update.show(action),
      );
    };
    let now = {
      seen,
      here,
    };
    let (undo, redo) =
      if (historic) {
        let subject =
          switch (action, here) {
          | (
              Editors(Scratch(AddSlide | AddDrvSlide | RenameSlide)),
              Slide(prefix, _),
            ) =>
            Names(prefix)
          | (Editors(Scratch(DeleteSlide)), Slide(prefix, _)) =>
            List.count(t.now.seen, ~f=belongs(prefix)) == 1
              ? Replacement(prefix) : Removal(prefix)
          | _ => Program(current(now).number)
          };
        record(t, subject, now);
      } else {
        (t.undo, t.redo);
      };
    {
      ...t,
      page,
      now,
      undo,
      redo,
      next: t.next + 1,
    };
  };

  /* An edit restores text by number. A layout step restores names and
     membership, with today's programs for every surviving slide. */
  let restore = (~back, ~on_page, now, { subject, previous, _ }) => {
    let by_number = (seen, s) =>
      List.find(seen, ~f=x => x.number == s.number);
    switch (subject) {
    | Program(n) =>
      let text = current(previous).text;
      {
        ...now,
        seen:
          List.map(now.seen, ~f=s =>
            s.number == n
              ? {
                ...s,
                text,
              }
              : s
          ),
      };
    | Removal(prefix) when !back =>
      let seen = List.filter(now.seen, ~f=s => !is_at(now.here, s));
      /* Return to the same slide by number. If it is gone, choose the
         previous neighbor, or the first survivor when there is none. */
      let here =
        switch (by_number(seen, current(previous))) {
        | Some(s) => s.place
        | None =>
          let slides = List.filter(now.seen, ~f=belongs(prefix));
          let (left, _) =
            List.split_while(slides, ~f=s => !is_at(now.here, s));
          let first = List.find_exn(seen, ~f=belongs(prefix));
          Option.value(List.last(left), ~default=first).place;
        };
      {
        seen,
        here,
      };
    | Removal(prefix)
    | Replacement(prefix) =>
      let removed = current(previous);
      let swap = Poly.equal(subject, Replacement(prefix));
      let source = swap ? now : previous;
      let old = List.filter(source.seen, ~f=belongs(prefix));
      let i = List.findi_exn(old, ~f=(_, s) => is_at(source.here, s)) |> fst;
      let others =
        List.filter(now.seen, ~f=s =>
          belongs(prefix, s) && !(swap && is_at(now.here, s))
        );
      /* Only a collision permits a new name. Its spelling is immaterial,
         but the survivor and the restored slide must be distinct. */
      let here =
        if (List.exists(others, ~f=is_at(removed.place))) {
          if (List.exists(others, ~f=is_at(on_page))) {
            QCheck.Test.fail_report("restored slide reused a live name");
          };
          on_page;
        } else {
          removed.place;
        };
      let (left, right) = List.split_n(others, i);
      {
        here,
        seen:
          left
          @ [
            {
              ...removed,
              place: here,
            },
            ...right,
          ]
          @ List.filter(now.seen, ~f=s => !belongs(prefix, s)),
      };
    | Names(prefix) =>
      let slides =
        List.filter(previous.seen, ~f=belongs(prefix))
        |> List.map(~f=s =>
             switch (by_number(now.seen, s)) {
             | Some(live) => {
                 ...s,
                 text: live.text,
               }
             | None => s
             }
           );
      {
        here: previous.here,
        seen: slides @ List.filter(now.seen, ~f=s => !belongs(prefix, s)),
      };
    };
  };

  /* Take the newest step for this slide, including a deletion in its
     mode. Redo belongs to the slide that undo brought back. */
  let choice = (~back, v, stack) => {
    let here = current(v);
    List.find(stack, ~f=r =>
      switch (r.subject) {
      | Program(n) => n == here.number
      | Names(prefix)
      | Removal(prefix)
      | Replacement(prefix) =>
        back ? belongs(prefix, here) : r.destination == here.number
      }
    );
  };

  let travel = (t, ~back) => {
    let page = run(t.page, back ? undo : redo);
    let settings = (m: History.Model.t) =>
      Settings.Store.serialize(m.current.globals.settings);
    if (!String.equal(settings(page), settings(t.page))) {
      QCheck.Test.fail_report("a panel changed");
    };
    let source = back ? t.undo : t.redo;
    switch (choice(~back, t.now, source)) {
    | None => {
        ...t,
        page,
      }
    | Some(r) =>
      let expired = advance(t);
      let target = back ? expired.redo : expired.undo;
      let now = restore(~back, ~on_page=fst(on_screen(page)), t.now, r);
      let rest = List.filter(source, ~f=e => !phys_equal(e, r));
      let moved = [
        {
          subject: r.subject,
          previous: t.now,
          destination: current(now).number,
        },
        ...target,
      ];
      {
        ...t,
        page,
        now,
        undo: back ? rest : moved,
        redo: back ? moved : rest,
      };
    };
  };

  /* Panels leave both histories untouched. */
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

  let go_to = (page: History.Model.t, i) =>
    switch (page.current.editors) {
    | Scratch({ scratchpads, _ })
    | Documentation({ scratchpads, _ }) =>
      slide(i % List.length(scratchpads))
    | Tutorial(_) => lesson(i)
    | Exercises(_) => exercise(List.nth_exn(Lazy.force(exercises), i))
    | Config(m) =>
      Editors(Configuration(SwitchConfig(i % List.length(m.configs))))
    };

  let take = (t: t, step): t =>
    switch (step) {
    | Edit(n) =>
      act(
        ~step=true,
        act(t, cell(t.page)),
        Globals(ActiveEditor(Paste(Int.to_string(n)))),
      )
    | Undo => travel(t, ~back=true)
    | Redo => travel(t, ~back=false)
    | Save => act(t, Save)
    | Panel(action) => outside_history(t, Globals(Set(action)))
    | GoTo(i) => act(t, go_to(t.page, i))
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
          act(
            ~known,
            ~step=!String.equal(name, current),
            t,
            Editors(Scratch(RenameSlide)),
          )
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
          ...act(~step=false, advance(t), saying(t.page, reply)),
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
    if (List.length(t.page.undo_stack) != List.length(t.undo)
        || List.length(t.page.redo_stack) != List.length(t.redo)) {
      QCheck.Test.fail_report("wrong number of remaining undo or redo steps");
    };
    same_place(t, place);
    same_text(t, text);
    same_replies(t);
  };

  let holds = steps => {
    confirming(() => {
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
    });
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

let quick = (name, f) => test_case(name, `Quick, f);

let tests = (
  "SaveLeft",
  [
    quick(
      "incompatible imports leave history and storage alone",
      incompatible_import,
    ),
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
    quick("undo leaves the previous slide saved", undo_after_leaving),
    quick("mode switch after undo", switch_after_undo),
    quick(
      "a rename survives undo after a mode switch",
      rename_after_a_mode_switch,
    ),
    quick("an edit alone does not save", editing_does_not_save),
    quick("an export saves the page first", export_saves_the_page),
    quick("an export takes what is stored", export_takes_what_is_stored),
    quick(
      "a slide renamed to its conversation's key, and back",
      with_clean_store(
        renamed_and_undone(
          ~renames=["Scratchpad 1:agent"],
          ~expected="Scratchpad 1",
        ),
      ),
    ),
    quick(
      "the same by way of another name",
      with_clean_store(
        renamed_and_undone(
          ~renames=["Mine", "Scratchpad 1:agent"],
          ~expected="Mine",
        ),
      ),
    ),
    quick(
      "a hidden tab leaves the conversation unsaved",
      hidden_tab_then_export,
    ),
    quick("instructor mode is outside history", live_instructor_toggle),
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
  ]
  @ Law.tests
  @ ConversationLaw.tests,
);
