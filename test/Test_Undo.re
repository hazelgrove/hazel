open Alcotest;
open Web;

/* Integration tests for the page-level undo/redo mechanics in History.re.
 * These drive History.Update.update with real page actions, the same code
 * path the UI uses (Globals(ActiveEditor(_)) for edits, Globals(Undo/Redo)
 * for history navigation). */

let mk_model = (): History.Model.t => {
  let globals = Globals.Model.init();
  let (default_current, slides) = Lazy.force(Init.startup).scratch;
  let default_names = List.map(~f=fst, slides);
  let scratch =
    ScratchMode.Persist.load_all(
      "scratch",
      ~settings=globals.settings.core,
      ~default_names,
      ~default_current,
    );
  let editors: Editors.Model.t = Scratch(scratch);
  let page: Page.Model.t = {
    globals,
    editors,
    explain_this: ExplainThisModel.init,
    selection: Editors.Selection.default_selection(editors),
  };
  {
    current: page,
    undo_stack: [],
    redo_stack: [],
  };
};

let apply = (model: History.Model.t, action: Page.Update.t): History.Model.t =>
  History.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action=_ => (),
    action,
    model,
  ).
    model;

let insert = (s: string): Page.Update.t =>
  Globals(ActiveEditor(Insert(s)));
let move_right: Page.Update.t =
  Globals(ActiveEditor(Move(Local(Right, ByChar))));
let undo: Page.Update.t = Globals(Undo);
let redo: Page.Update.t = Globals(Redo);

let text_of = (model: History.Model.t): string =>
  Page.Update.get_editor(model.current).editor.state.zipper
  |> Haz3lcore.Zipper.zip
  |> Haz3lcore.Printer.of_segment(~holes="?", ~refractors=[]);

let undo_len = (model: History.Model.t) => List.length(model.undo_stack);
let redo_len = (model: History.Model.t) => List.length(model.redo_stack);

let rejected = (label, model, action) => {
  let updated =
    History.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action=_ => (),
      action,
      model,
    );
  check(
    bool,
    label ++ " leaves model unchanged",
    true,
    phys_equal(updated.model, model),
  );
  check(bool, label ++ " is not an edit", false, updated.is_edit);
  check(bool, label ++ " does not recalculate", false, updated.recalculate);
  check(bool, label ++ " is not logged", false, updated.logged);
  check(bool, label ++ " is not historic", false, updated.historic);
  check(
    bool,
    label ++ " does not scroll",
    true,
    switch (updated.scroll) {
    | Updated.Never => true
    | Updated.Always
    | Updated.IfCaretVisible => false
    },
  );
};

/* Slides: a tutorial of two Probes lessons, applying what each action
   schedules (a slide's defaults on arrival) as the app does. */

let lesson = title =>
  List.find_exn(TutorialSettings.lessons, ~f=(s: Tutorial.spec) =>
    String.equal(s.title, "Probes / " ++ title)
  );

let mk_tutorial = (): History.Model.t => {
  let globals = Globals.Model.init();
  let exercises =
    List.map(["Environment Explorer", "Case Expressions"], ~f=title =>
      TutorialMode.Model.of_spec(
        ~settings=globals.settings.core,
        ~instructor_mode=false,
        lesson(title),
      )
    );
  let editors: Editors.Model.t =
    Tutorial({
      current: 0,
      exercises,
    });
  {
    current: {
      globals,
      editors,
      explain_this: ExplainThisModel.init,
      selection: Editors.Selection.default_selection(editors),
    },
    undo_stack: [],
    redo_stack: [],
  };
};

/* Entering a Probes lesson sets the probe settings, which are global. */
let restoring_probe_settings = f => {
  let saved = Haz3lcore.ProbeProj.Settings.s^;
  Fun.protect(
    ~finally=
      () => {
        TutorialSlideInit.maybe_apply_on_change(
          ~autoprobe=Haz3lcore.AutoProbe.Off,
          ~set_autoprobe=_ => (),
          None,
        );
        Haz3lcore.ProbeProj.Settings.s := saved;
      },
    f,
  );
};

let step = (model: History.Model.t, action: Page.Update.t): History.Model.t => {
  let scheduled = ref([]);
  let model =
    History.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action=a => scheduled := scheduled^ @ [a],
      action,
      model,
    ).
      model;
  List.fold(scheduled^, ~init=model, ~f=apply);
};

let go_to = (slide: int): Page.Update.t =>
  Editors(Tutorial(SwitchExercise(slide)));
let slide_of = (model: History.Model.t) =>
  switch (model.current.editors) {
  | Tutorial(m) => m.current
  | _ => fail("not in the tutorial")
  };
let exercise = (model: History.Model.t, slide: int) =>
  switch (model.current.editors) {
  | Tutorial(m) => List.nth_exn(m.exercises, slide)
  | _ => fail("not in the tutorial")
  };

/* Exercises: the first two code exercises. */
let mk_exercises = (): History.Model.t => {
  let globals = Globals.Model.init();
  let specs =
    ExerciseSettings.exercises
    |> List.filter(~f=(s: ExercisesMode.Model.exercise_spec) =>
         switch (s) {
         | Code(_) => true
         | Derivation(_)
         | Theorem(_) => false
         }
       )
    |> (l => List.take(l, 2));
  let exercises =
    List.map(
      specs,
      ~f=
        ExercisesMode.Model.exercise_of_spec(
          ~settings=globals.settings,
          ~instructor_mode=false,
        ),
    );
  let editors: Editors.Model.t =
    Exercises({
      current: 0,
      exercises,
    });
  {
    current: {
      globals,
      editors,
      explain_this: ExplainThisModel.init,
      selection: Exercises(Code(Cell(CodeExercise.YourImpl, MainEditor))),
    },
    undo_stack: [],
    redo_stack: [],
  };
};

/* Pins */

let focus_action = (a: Haz3lcore.Action.sample_focus): Page.Update.t =>
  Globals(ActiveEditor(Project(SampleFocus(a))));
/* The stack is never checked against samples during update. */
let call_stack: Language.CallStack.t = [
  {
    id: Haz3lcore.Id.mk(),
    name: Some("f"),
    fn_def_id: None,
  },
];
let pin: Page.Update.t = focus_action(TogglePin(call_stack, None));
let focus_of = (model: History.Model.t): Language.Sample.Focus.t =>
  Page.Update.get_editor(model.current).editor.state.zipper.refractors.
    sample_focus;
let pinned = (model: History.Model.t) =>
  Option.is_some(focus_of(model).pinned_stack);

/* Probe UI actions */

/* "1" with a manual probe on it; placing one needs statics. */
let with_probe = (): History.Model.t => {
  CodeWithStatics.StaticsDebounce.force_on_next := true;
  let m =
    apply(mk_model(), insert("1"))
    |> History.Update.calculate(
         ~schedule_action=_ => (),
         ~is_edited=true,
         ~dynamics=false,
       );
  apply(m, Globals(ActiveEditor(Probe(ToggleManual))));
};
let probe_model = (model: History.Model.t): string => {
  let z = Page.Update.get_editor(model.current).editor.state.zipper;
  snd(List.hd_exn(z.refractors.manuals)).model;
};
/* The first manual probe's model after a probe-local action, as
 * ProjectorView computes it. */
let probe_updated =
    (model: History.Model.t, a: Haz3lcore.ProbeProj.action): string => {
  let z = Page.Update.get_editor(model.current).editor.state.zipper;
  let (id, entry: Haz3lcore.Refractors.entry) =
    List.hd_exn(z.refractors.manuals);
  let (module P) = Haz3lcore.ProjectorInit.to_module(Probe);
  let syntax: Haz3lcore.Base.piece =
    Secondary({
      id: Haz3lcore.Id.mk(),
      content: Whitespace(" "),
    });
  let info =
    Haz3lcore.ProjectorInfo.mk_info(
      Haz3lcore.ProjectorCore.mk(~id, Probe, syntax, entry.model),
      ~sample_focus=z.refractors.sample_focus,
      ~statics=Language.Statics.Map.empty,
      ~dynamics=Language.Dynamics.Map.empty,
      ~elaborated=None,
    );
  let action =
    Haz3lcore.ProbeProj.sexp_of_action(a) |> Sexplib.Sexp.to_string;
  P.update(entry.model, info, action);
};
/* A probe-local action on the first manual probe, as ProjectorView sends it. */
let probe_local =
    (model: History.Model.t, a: Haz3lcore.ProbeProj.action): Page.Update.t =>
  Globals(
    ActiveEditor(Project(SetModel(0, Probe, probe_updated(model, a)))),
  );
/* Whether model_step keeps SetModel(0, kind, new_model) an undo step. */
let model_step_historic =
    (
      before: CodeEditable.Model.t,
      kind: Haz3lcore.ProjectorCore.Kind.t,
      new_model: string,
    )
    : bool =>
  CodeEditable.Update.model_step(
    Project(SetModel(0, kind, new_model)),
    before,
    Updated.return(before),
  ).
    historic;

let tests = (
  "Undo",
  [
    test_case(
      "edit then undo restores the original state",
      `Quick,
      () => {
        let m0 = mk_model();
        let t0 = text_of(m0);
        let m1 = apply(m0, insert("1"));
        check(
          bool,
          "insert changed the program",
          true,
          !String.equal(text_of(m1), t0),
        );
        check(int, "edit pushed one undo entry", 1, undo_len(m1));
        let m2 = apply(m1, undo);
        check(string, "undo restores original text", t0, text_of(m2));
        check(
          bool,
          "undo restores the exact pre-edit model",
          true,
          phys_equal(m2.current, m0.current),
        );
        check(int, "undo stack is empty again", 0, undo_len(m2));
        check(int, "undone edit moved to redo stack", 1, redo_len(m2));
      },
    ),
    test_case(
      "undo does not undo the undo",
      `Quick,
      () => {
        let m0 = mk_model();
        let t0 = text_of(m0);
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, insert("2"));
        check(int, "two edits pushed two undo entries", 2, undo_len(m2));
        let m3 = apply(m2, undo);
        check(
          string,
          "first undo returns to the intermediate state",
          t1,
          text_of(m3),
        );
        /* If undo were itself historic, this second undo would bounce
         * forward to the post-"2" state instead of walking further back. */
        let m4 = apply(m3, undo);
        check(
          string,
          "second undo keeps walking back to the original",
          t0,
          text_of(m4),
        );
        check(int, "undo stack is empty", 0, undo_len(m4));
        check(int, "both edits are on the redo stack", 2, redo_len(m4));
      },
    ),
    test_case(
      "undo with no history is rejected and changes nothing",
      `Quick,
      () => {
        let m0 = mk_model();
        rejected("undo on an empty stack", m0, undo);
      },
    ),
    test_case(
      "redo restores the undone edit",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, undo);
        let m3 = apply(m2, redo);
        check(string, "redo restores the edited text", t1, text_of(m3));
        check(
          bool,
          "redo restores the exact post-edit model",
          true,
          phys_equal(m3.current, m1.current),
        );
        check(int, "redo moved the entry back to undo", 1, undo_len(m3));
        check(int, "redo stack is empty again", 0, redo_len(m3));
        rejected("redo with nothing to redo", m3, redo);
      },
    ),
    test_case(
      "a new edit clears the redo stack",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let m2 = apply(m1, undo);
        check(int, "undo left a redo entry", 1, redo_len(m2));
        let m3 = apply(m2, insert("2"));
        check(int, "new edit cleared the redo stack", 0, redo_len(m3));
        check(int, "new edit pushed an undo entry", 1, undo_len(m3));
      },
    ),
    test_case(
      "non-historic actions leave both stacks untouched",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, undo);
        /* Caret movement is not historic (Action.is_historic) */
        let m3 = apply(m2, move_right);
        check(int, "move did not push an undo entry", 0, undo_len(m3));
        check(int, "move preserved the redo stack", 1, redo_len(m3));
        let m4 = apply(m3, redo);
        check(
          string,
          "redo still works after a non-historic action",
          t1,
          text_of(m4),
        );
      },
    ),
    test_case(
      "adding a scratch slide stays undoable",
      `Quick,
      () => {
        let m = mk_model();
        let n = (m: History.Model.t) =>
          switch (m.current.editors) {
          | Scratch(s) => List.length(s.scratchpads)
          | _ => (-1)
          };
        let added = apply(m, Editors(Scratch(AddSlide)));
        check(int, "one more slide", n(m) + 1, n(added));
        check(int, "undo removes it", n(m), n(apply(added, undo)));
      },
    ),
    test_case("undo and redo never leave the slide", `Quick, () =>
      restoring_probe_settings(() => {
        let m1 = step(mk_tutorial(), insert("1"));
        check(int, "arriving pushed no entry", 1, undo_len(m1));
        let m2 = step(m1, go_to(1));
        rejected("undo of the previous slide's edit", m2, undo);
        let t2 = text_of(m2);
        let m3 = step(m2, insert("2"));
        let t3 = text_of(m3);
        let m4 = apply(m3, undo);
        check(string, "undo reverts this slide's edit", t2, text_of(m4));
        rejected("undo past this slide's first entry", m4, undo);
        let m5 = apply(m4, redo);
        check(string, "redo restores it", t3, text_of(m5));
        check(int, "still on the slide", 1, slide_of(m5));
        rejected("redo on another slide", step(m4, go_to(0)), redo);
      })
    ),
    test_case("redo survives a visit to another slide", `Quick, () =>
      restoring_probe_settings(() => {
        let m1 = step(mk_tutorial(), insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, undo);
        let m3 = step(step(m2, go_to(1)), go_to(0));
        check(int, "arrivals kept the redo stack", 1, redo_len(m3));
        let m4 = apply(m3, redo);
        check(string, "redo restores the edit", t1, text_of(m4));
      })
    ),
    test_case("undo on one slide leaves the others as they are", `Quick, () =>
      restoring_probe_settings(() => {
        let m1 = step(mk_tutorial(), insert("1"));
        let m2 = step(step(m1, go_to(1)), move_right);
        let m3 = step(m2, go_to(0));
        let m4 = apply(m3, undo);
        check(int, "on the edited slide", 0, slide_of(m4));
        check(
          bool,
          "the other slide is the one left behind, not the one in the entry",
          true,
          phys_equal(exercise(m4, 1), exercise(m3, 1)),
        );
      })
    ),
    test_case(
      "an edit stays undoable after visiting another mode and coming back",
      `Quick,
      () => {
        let m0 = mk_model();
        let t0 = text_of(m0);
        let m1 = apply(m0, insert("1"));
        let m2 = apply(m1, Editors(SwitchMode(Documentation)));
        let m3 = apply(m2, Editors(SwitchMode(Scratch)));
        check(int, "mode switches pushed no entries", 1, undo_len(m3));
        let m4 = apply(m3, undo);
        check(int, "undo reached the edit", 0, undo_len(m4));
        check(string, "undo reaches the earlier edit", t0, text_of(m4));
        let m5 = apply(m4, Editors(ShowConfig(ColorScheme)));
        check(int, "ShowConfig kept the redo stack", 1, redo_len(m5));
        check(int, "ShowConfig pushed no entry", 0, undo_len(m5));
      },
    ),
    test_case(
      "an edit stays undoable after a Tutorial visit from the mode menu",
      `Quick,
      () =>
      restoring_probe_settings(() => {
        /* the menu's Tutorial item also switches the sidebar panel */
        let m1 = apply(mk_model(), insert("1"));
        let m2 = apply(m1, Editors(SwitchMode(Tutorial)));
        let m3 =
          apply(m2, Globals(Set(Sidebar(SwitchPanel(TaskReference)))));
        let m4 = apply(m3, Editors(SwitchMode(Scratch)));
        check(int, "the visit pushed no entries", 1, undo_len(m4));
        let m5 = apply(m4, undo);
        check(int, "undo reached the edit", 0, undo_len(m5));
        check(int, "and it can be redone", 1, redo_len(m5));
      })
    ),
    test_case(
      "the sidebar and its filter are not undo steps and undo leaves them",
      `Quick,
      () => {
        let sidebar = (m: History.Model.t) =>
          m.current.globals.settings.sidebar;
        let m1 = apply(mk_model(), insert("1"));
        let panel: SidebarModel.Settings.panel =
          Poly.equal(sidebar(m1).panel, Probes) ? Problems : Probes;
        let m2 = apply(m1, Globals(Set(Sidebar(SwitchPanel(panel)))));
        let m2 = apply(m2, Globals(SetSettingsFilter("line")));
        check(int, "no entry for the sidebar", 1, undo_len(m2));
        let m3 = apply(m2, undo);
        check(int, "undo reverted the edit", 0, undo_len(m3));
        check(
          bool,
          "the sidebar stays as it was before undo",
          true,
          phys_equal(sidebar(m3), sidebar(m2)),
        );
        check(
          string,
          "the filter stays as it was before undo",
          "line",
          m3.current.globals.settings_filter,
        );
      },
    ),
    test_case(
      "undo after Probes, other lesson, Probes keeps the lesson's autoprobe",
      `Quick,
      () =>
      restoring_probe_settings(() => {
        let autoprobe = (m: History.Model.t) =>
          m.current.globals.settings.autoprobe_mode;
        let other =
          List.find_exn(TutorialSettings.lessons, ~f=s =>
            !Tutorial.is_probes_lesson(s)
          );
        let globals = Globals.Model.init();
        let exercises =
          List.map(
            [lesson("Mapping over a List"), other],
            ~f=
              TutorialMode.Model.of_spec(
                ~settings=globals.settings.core,
                ~instructor_mode=false,
              ),
          );
        let editors: Editors.Model.t =
          Tutorial({
            current: 0,
            exercises,
          });
        let m0: History.Model.t = {
          current: {
            globals,
            editors,
            explain_this: ExplainThisModel.init,
            selection: Editors.Selection.default_selection(editors),
          },
          undo_stack: [],
          redo_stack: [],
        };
        let user = autoprobe(m0);
        /* arriving applies the lesson's default */
        let m1 = step(m0, move_right);
        let lesson_default = autoprobe(m1);
        check(
          bool,
          "the lesson's default differs from the user's setting",
          false,
          Poly.equal(lesson_default, user),
        );
        let m2 = step(m1, insert("1"));
        let m3 = step(m2, go_to(1));
        check(
          bool,
          "leaving restores the user's",
          true,
          Poly.equal(autoprobe(m3), user),
        );
        let m4 = step(m3, go_to(0));
        let n = undo_len(m4);
        let m5 = step(m4, undo);
        check(int, "undo reverted the edit", n - 1, undo_len(m5));
        check(
          bool,
          "undo kept the lesson's default",
          true,
          Poly.equal(autoprobe(m5), lesson_default),
        );
        let m6 = step(m5, go_to(1));
        check(
          bool,
          "leaving again restores the user's",
          true,
          Poly.equal(autoprobe(m6), user),
        );
      })
    ),
    test_case(
      "settings toggles are not undo steps and undo keeps them",
      `Quick,
      () => {
        let line_numbers = (m: History.Model.t) =>
          m.current.globals.settings.line_numbers;
        let m0 = apply(mk_model(), Editors(SwitchMode(Config)));
        let m1 = apply(m0, Globals(Set(ToggleLineNumbers)));
        check(bool, "toggle changed the setting", true, line_numbers(m1));
        check(int, "toggle pushed no entry", 0, undo_len(m1));
        rejected("undo after only a settings toggle", m1, undo);
        let s0 = mk_model();
        let t0 = text_of(s0);
        let s1 = apply(s0, insert("1"));
        let s2 = apply(s1, Globals(Set(ToggleLineNumbers)));
        check(int, "toggle pushed no entry after edit", 1, undo_len(s2));
        let s3 = apply(s2, undo);
        check(string, "undo reverted the edit", t0, text_of(s3));
        check(bool, "undo kept the toggle", true, line_numbers(s3));
        let s4 = apply(s3, Globals(Set(ToggleLineNumbers)));
        let s5 = apply(s4, redo);
        check(string, "redo restored the edit", text_of(s1), text_of(s5));
        check(bool, "redo kept the toggle", false, line_numbers(s5));
      },
    ),
    test_case(
      "undo/redo trigger recalculation when settings changed since the snapshot",
      `Quick,
      () => {
        /* Pinning is historic with is_edit = false; changing a setting before
           undo must still mark the restored state for recalculation so statics
           are not left computed under the snapshot's old settings. */
        let m1 = apply(mk_model(), insert("1"));
        let m2 = apply(m1, pin);
        let m3 = apply(m2, Globals(Set(Statics)));
        let u =
          History.Update.update(
            ~import_log=_ => (),
            ~get_log_and=_ => (),
            ~schedule_action=_ => (),
            undo,
            m3,
          );
        check(bool, "undo triggers edit/recalc", true, u.is_edit);
        check(bool, "undo sets recalculate", true, u.recalculate);
        let m4 = apply(u.model, Globals(Set(Statics)));
        let r =
          History.Update.update(
            ~import_log=_ => (),
            ~get_log_and=_ => (),
            ~schedule_action=_ => (),
            redo,
            m4,
          );
        check(bool, "redo triggers edit/recalc", true, r.is_edit);
        check(bool, "redo sets recalculate", true, r.recalculate);
      },
    ),
    test_case("undo on A reaches A's edit past B's", `Quick, () =>
      restoring_probe_settings(() => {
        let m0 = mk_tutorial();
        let ta0 = text_of(m0);
        let m1 = step(m0, insert("1"));
        let ta1 = text_of(m1);
        let m2 = step(m1, go_to(1));
        let tb0 = text_of(m2);
        let m3 = step(m2, insert("2"));
        let tb1 = text_of(m3);
        let m4 = step(m3, go_to(0));
        check(int, "both slides' edits are on the stack", 2, undo_len(m4));
        let m5 = apply(m4, undo);
        check(string, "undo reverts A's edit", ta0, text_of(m5));
        check(int, "B's entry stays on the stack", 1, undo_len(m5));
        check(int, "A's edit moved to redo", 1, redo_len(m5));
        let m6 = step(m5, go_to(1));
        check(string, "B's text is untouched", tb1, text_of(m6));
        let m7 = apply(m6, undo);
        check(string, "B's edit is still undoable", tb0, text_of(m7));
        check(int, "undo stack is now empty", 0, undo_len(m7));
        check(int, "both edits are on redo", 2, redo_len(m7));
        let m8 = step(m7, go_to(0));
        let m9 = apply(m8, redo);
        check(
          string,
          "redo on A reaches A's edit past B's",
          ta1,
          text_of(m9),
        );
        check(int, "B's redo entry stays on redo", 1, redo_len(m9));
      })
    ),
    test_case(
      "undo on exercise A reaches A's edit past B's",
      `Quick,
      () => {
        let m0 = mk_exercises();
        let ta0 = text_of(m0);
        let m1 = apply(m0, insert("1"));
        let ta1 = text_of(m1);
        let m2 = apply(m1, Editors(Exercises(SwitchExercise(1))));
        let tb0 = text_of(m2);
        let m3 = apply(m2, insert("2"));
        let tb1 = text_of(m3);
        let m4 = apply(m3, Editors(Exercises(SwitchExercise(0))));
        check(
          int,
          "both exercises' edits are on the stack",
          2,
          undo_len(m4),
        );
        let m5 = apply(m4, undo);
        check(string, "undo reverts A's edit", ta0, text_of(m5));
        check(int, "B's entry stays on the stack", 1, undo_len(m5));
        check(int, "A's edit moved to redo", 1, redo_len(m5));
        let m6 = apply(m5, Editors(Exercises(SwitchExercise(1))));
        check(string, "B's text is untouched", tb1, text_of(m6));
        let m7 = apply(m6, undo);
        check(string, "B's edit is still undoable", tb0, text_of(m7));
        check(int, "undo stack is now empty", 0, undo_len(m7));
        let m8 = apply(m7, Editors(Exercises(SwitchExercise(0))));
        let m9 = apply(m8, redo);
        check(
          string,
          "redo on exercise A reaches A's edit past B's",
          ta1,
          text_of(m9),
        );
        check(int, "B's redo entry stays on redo", 1, redo_len(m9));
      },
    ),
    test_case(
      "undo and redo stay on the current exercise",
      `Quick,
      () => {
        let m0 = mk_exercises();
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, Editors(Exercises(SwitchExercise(1))));
        rejected("undo of the other exercise's edit", m2, undo);
        let m3 = apply(m2, Editors(Exercises(SwitchExercise(0))));
        let m4 = apply(m3, undo);
        check(
          bool,
          "undo changed the text",
          false,
          String.equal(text_of(m4), t1),
        );
        rejected(
          "redo on another exercise",
          apply(m4, Editors(Exercises(SwitchExercise(1)))),
          redo,
        );
      },
    ),
    test_case(
      "undo in Exercises keeps the other exercises as they are",
      `Quick,
      () => {
        let nth = (m: History.Model.t, i) =>
          switch (m.current.editors) {
          | Exercises(e) => List.nth_exn(e.exercises, i)
          | _ => fail("not in exercises")
          };
        let m1 = apply(mk_exercises(), insert("1"));
        let m2 = apply(m1, Editors(Exercises(SwitchExercise(1))));
        let m3 = apply(m2, move_right);
        let m4 = apply(m3, Editors(Exercises(SwitchExercise(0))));
        let m5 = apply(m4, undo);
        check(
          bool,
          "the other exercise is the one left behind, not the one in the entry",
          true,
          phys_equal(nth(m5, 1), nth(m4, 1)),
        );
      },
    ),
    test_case(
      "undo after pasting over part of a word restores the word",
      `Quick,
      () => {
        let act = (a: Haz3lcore.Action.t): Page.Update.t =>
          Globals(ActiveEditor(a));
        let m0 = mk_model();
        let m1 = apply(m0, act(Select(All)));
        let m2 = apply(m1, act(Paste("let foobar = 1 in foobar")));
        let t2 = text_of(m2);
        check(string, "program pasted", "let foobar = 1 in foobar", t2);
        let n2 = undo_len(m2);
        /* caret after `foo`, then Shift+Right three times selects `bar` */
        let left = act(Move(Local(Left, ByChar)));
        let sel_right = act(Select(Resize(Local(Right, ByChar))));
        let m3 =
          List.fold(
            [left, left, left, sel_right, sel_right, sel_right],
            ~init=m2,
            ~f=apply,
          );
        let m4 = apply(m3, act(Paste("baz")));
        check(
          string,
          "only the selected characters are replaced",
          "let foobar = 1 in foobaz",
          text_of(m4),
        );
        check(int, "the paste is one undo entry", n2 + 1, undo_len(m4));
        let m5 = apply(m4, undo);
        check(string, "undo restores the word", t2, text_of(m5));
        let m6 = apply(m5, redo);
        check(
          string,
          "redo pastes again",
          "let foobar = 1 in foobaz",
          text_of(m6),
        );
      },
    ),
    test_case(
      "undo keeps the current font metrics",
      `Quick,
      () => {
        /* On load a slide's default is applied (historic) before the font
           is first measured, so the undo entry holds placeholder metrics */
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let fm: FontMetrics.t = {
          row_height: 25.,
          col_width: 10.4,
        };
        let m2 = apply(m1, Globals(SetFontMetrics(fm)));
        let m3 = apply(m2, undo);
        check(
          bool,
          "undo kept the measured font",
          true,
          FontMetrics.equal(m3.current.globals.font_metrics, fm),
        );
        /* Re-measure (e.g. zoom) while undone: redo keeps the new metrics,
           not the ones the redo entry was taken with */
        let fm2: FontMetrics.t = {
          row_height: 30.,
          col_width: 12.,
        };
        let m4 = apply(m3, Globals(SetFontMetrics(fm2)));
        let m5 = apply(m4, redo);
        check(
          bool,
          "redo kept the re-measured font",
          true,
          FontMetrics.equal(m5.current.globals.font_metrics, fm2),
        );
      },
    ),
    test_case(
      "undo and redo keep the held modifier keys",
      `Quick,
      () => {
        /* Cmd+Z runs with Cmd held; the snapshot was taken with it up */
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let m2 = apply(m1, Globals(SetMetaDown(true)));
        let m3 = apply(m2, undo);
        check(bool, "undo kept Cmd held", true, m3.current.globals.meta_down);
        /* Redo from the command palette, with Cmd released; the redo entry
           was taken with it held */
        let m4 = apply(m3, Globals(SetMetaDown(false)));
        let m5 = apply(m4, redo);
        check(
          bool,
          "redo kept Cmd released",
          false,
          m5.current.globals.meta_down,
        );
      },
    ),
    test_case(
      "undo keeps the visible rows within the same editor",
      `Quick,
      () => {
        let rows = (first, last): Globals.VisibleRows.t => {
          first,
          last,
        };
        let m0 =
          apply(mk_model(), Globals(UpdateVisibleRows(rows(0, 40))));
        let m1 = apply(m0, insert("1"));
        /* Scroll down: the snapshot still holds the old range */
        let m2 = apply(m1, Globals(UpdateVisibleRows(rows(30, 70))));
        let m3 = apply(m2, undo);
        check(
          bool,
          "undo kept the scrolled range",
          true,
          Option.equal(
            Globals.VisibleRows.equal,
            m3.current.globals.visible_rows,
            Some(rows(30, 70)),
          ),
        );
      },
    ),
    test_case(
      "undo into another editor resets the visible rows",
      `Quick,
      () => {
        /* The live range belongs to the current slide; a restored state
           showing a different slide has it re-measured */
        let rows = (first, last): Globals.VisibleRows.t => {
          first,
          last,
        };
        let key = (m: History.Model.t) =>
          Editors.Model.editor_key(m.current.editors);
        let m0 =
          apply(mk_model(), Globals(UpdateVisibleRows(rows(0, 40))));
        /* Adding a slide is undoable and switches to the new slide */
        let m1 = apply(m0, Editors(Scratch(AddSlide)));
        check(
          bool,
          "switched to another slide",
          true,
          !String.equal(key(m1), key(m0)),
        );
        let m2 = apply(m1, Globals(UpdateVisibleRows(rows(30, 70))));
        let m3 = apply(m2, undo);
        check(
          string,
          "undo went back to the first slide",
          key(m0),
          key(m3),
        );
        check(
          bool,
          "undo reset the range",
          true,
          Option.is_none(m3.current.globals.visible_rows),
        );
      },
    ),
    test_case(
      "unpinning is an undo step, and undoing it re-pins without touching the code",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, pin);
        check(bool, "pinned", true, pinned(m2));
        check(int, "pinning pushed an entry", 2, undo_len(m2));
        let m3 = apply(m2, focus_action(Reset));
        check(bool, "unpinned", false, pinned(m3));
        check(int, "unpinning pushed an entry", 3, undo_len(m3));
        let m4 = apply(m3, undo);
        check(
          bool,
          "undo restores the pin and the focus that came with it",
          true,
          Language.Sample.Focus.equal(focus_of(m4), focus_of(m2)),
        );
        check(string, "and leaves the code alone", t1, text_of(m4));
        let m5 = apply(m4, redo);
        check(bool, "redo unpins again", false, pinned(m5));
        check(string, "still leaving the code alone", t1, text_of(m5));
      },
    ),
    test_case(
      "re-pinning to a different call is an undo step; undo restores the first pin",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let other: Language.CallStack.t = [
          {
            id: Haz3lcore.Id.mk(),
            name: Some("g"),
            fn_def_id: None,
          },
        ];
        let m2 = apply(m1, pin);
        let m3 = apply(m2, focus_action(TogglePin(other, None)));
        check(int, "re-pin pushed an entry", 3, undo_len(m3));
        check(
          bool,
          "pin changed",
          false,
          Language.Sample.Focus.equal(focus_of(m3), focus_of(m2)),
        );
        let m4 = apply(m3, undo);
        check(
          bool,
          "undo restores the first pin",
          true,
          Language.Sample.Focus.equal(focus_of(m4), focus_of(m2)),
        );
        check(
          string,
          "and leaves the code alone",
          text_of(m1),
          text_of(m4),
        );
      },
    ),
    test_case(
      "Capture while pinned is a real focus move but not an undo step",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let m2 = apply(m1, pin);
        let capture: Language.Sample.Capture.t = {
          probe_id: Haz3lcore.Id.mk(),
          time: 1.0,
          seq: 7,
          call_stack,
          step_start: 0,
          step_end: 1,
        };
        let m3 = apply(m2, focus_action(Capture(capture, None)));
        check(
          bool,
          "focus changed",
          false,
          Language.Sample.Focus.equal(focus_of(m3), focus_of(m2)),
        );
        check(bool, "still pinned", true, pinned(m3));
        check(int, "pushed nothing", undo_len(m2), undo_len(m3));
      },
    ),
    test_case(
      "pin via Probe(Pin) then Reset: undo twice unpins and leaves the code alone",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let m2 =
          apply(
            m1,
            Globals(
              ActiveEditor(Probe(Pin(call_stack, Haz3lcore.Id.mk()))),
            ),
          );
        check(bool, "pinned", true, pinned(m2));
        let m3 = apply(m2, focus_action(Reset));
        check(bool, "unpinned", false, pinned(m3));
        let m4 = apply(m3, undo);
        check(bool, "first undo re-pins", true, pinned(m4));
        let m5 = apply(m4, undo);
        check(bool, "second undo unpins", false, pinned(m5));
        check(string, "code untouched", text_of(m1), text_of(m5));
      },
    ),
    test_case(
      "undo after pinning unpins; focus moves are not undo steps",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, focus_action(SetIndex(0)));
        let m3 = apply(m2, focus_action(Reset));
        check(int, "focus moves pushed nothing", 1, undo_len(m3));
        let m4 = apply(m3, pin);
        let m5 = apply(m4, undo);
        check(bool, "undo unpins", false, pinned(m5));
        check(string, "and leaves the code alone", t1, text_of(m5));
      },
    ),
    test_case(
      "probe actions that only change global settings are not undo steps",
      `Quick,
      () => {
        let m1 = with_probe();
        let n = undo_len(m1);
        let m2 = apply(m1, probe_local(m1, ChangeLength(0, 40)));
        let m3 = apply(m2, probe_local(m2, ToggleWindowMode));
        let m4 = apply(m3, probe_local(m3, ResetSettings));
        check(int, "pushed nothing", n, undo_len(m4));
      },
    ),
    test_case(
      "Shift+Esc to unpin leaves one undo step, which re-pins",
      `Quick,
      () => {
        let m1 = with_probe();
        let m2 = apply(m1, pin);
        /* the Shift+Esc handler's two dispatches */
        let m3 = apply(m2, probe_local(m2, ResetSettings));
        let m4 = apply(m3, focus_action(Reset));
        check(bool, "unpinned", false, pinned(m4));
        check(int, "one step", undo_len(m2) + 1, undo_len(m4));
        check(bool, "one undo re-pins", true, pinned(apply(m4, undo)));
      },
    ),
    test_case(
      "opening or closing a probe dropdown is not an undo step",
      `Quick,
      () => {
        let m1 = with_probe();
        let m2 = apply(m1, probe_local(m1, ToggleDropdown("d")));
        check(
          bool,
          "the model changed (repaint counter)",
          false,
          String.equal(probe_model(m1), probe_model(m2)),
        );
        let m3 = apply(m2, probe_local(m2, SetDropdown(None)));
        check(int, "pushed nothing", undo_len(m1), undo_len(m3));
        Haz3lcore.ProbeProj.Settings.reset_mode();
      },
    ),
    test_case(
      "a probe action that changes the probe is an undo step",
      `Quick,
      () => {
        let m1 = with_probe();
        let m2 = apply(m1, probe_local(m1, ToggleAutoRich));
        check(int, "pushed an entry", undo_len(m1) + 1, undo_len(m2));
        check(
          string,
          "undo restores the probe",
          probe_model(m1),
          probe_model(apply(m2, undo)),
        );
      },
    ),
    test_case(
      "SetModel on an ephemeral probe is an undo step only if it changes the probe",
      `Quick,
      () => {
        let m1 = with_probe();
        let changed = probe_updated(m1, ToggleAutoRich);
        let before = Page.Update.get_editor(m1.current);
        let z = before.editor.state.zipper;
        /* turn the manual probe into an ephemeral (auto-probe) one */
        let (id, entry) = List.hd_exn(z.refractors.manuals);
        let zipper = {
          ...z,
          refractors: {
            ...z.refractors,
            manuals: [],
            multis: {
              ...z.refractors.multis,
              ephemerals: Haz3lcore.Id.Map.singleton(id, entry),
            },
          },
        };
        let before = {
          ...before,
          editor: {
            ...before.editor,
            state: {
              ...before.editor.state,
              zipper,
            },
          },
        };
        check(
          bool,
          "same model: no step",
          false,
          model_step_historic(before, Probe, entry.model),
        );
        check(
          bool,
          "changed model: a step",
          true,
          model_step_historic(before, Probe, changed),
        );
      },
    ),
    test_case(
      "SetModel on a syntax projector is an undo step only if it changes the model",
      `Quick,
      () => {
        /* recalculate so the syntax cache sees the new projector */
        let m1 =
          apply(
            apply(mk_model(), insert("1")),
            Globals(ActiveEditor(Project(SetIndicated(Specific(Fold))))),
          )
          |> History.Update.calculate(
               ~schedule_action=_ => (),
               ~is_edited=true,
               ~dynamics=false,
             );
        let before = Page.Update.get_editor(m1.current);
        let id = List.hd_exn(before.editor.syntax.projector_list);
        let model =
          Haz3lcore.Id.Map.find_exn(before.editor.syntax.projectors, id).
            model;
        check(
          bool,
          "same model: no step",
          false,
          model_step_historic(before, Fold, model),
        );
        check(
          bool,
          "changed model: a step",
          true,
          model_step_historic(before, Fold, model ++ " "),
        );
      },
    ),
  ],
);
