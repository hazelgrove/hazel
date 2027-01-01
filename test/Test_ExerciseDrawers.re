open Alcotest;
open Haz3lcore;
open Web;
module Cell = CellEditor;

/* These modes store an editor apart from the cell that shows it. A drawer
   is the cell's: its opening and its measured height have to outlast every
   pass in which the editor is put back into the cell. */

/* What the worker would answer: the Worker of the tests says nothing. */
let answer = () =>
  Option.iter(
    WorkerClient.latest_request^,
    ~f=job => {
      WorkerClient.cancel();
      job.callbacks.on_result(
        List.map(job.request.batch, ~f=((key, request)) =>
          (key, WorkerServer.evaluate_sync(request))
        ),
      );
    },
  );

let keeps_drawer =
    (
      type model,
      type action,
      ~init: model,
      ~update: (action, model) => Updated.t(model),
      ~calculate:
         (
           ~settings: Language.CoreSettings.t,
           ~autoprobe_mode: AutoProbe.t,
           ~is_edited: bool,
           ~schedule_action: action => unit,
           model
         ) =>
         model,
      ~to_cell: Cell.Update.t => action,
      ~cell: model => Cell.Model.t,
    ) => {
  let scheduled = Queue.create();
  let rec settle = model => {
    answer();
    if (Queue.is_empty(scheduled)) {
      model;
    } else {
      let model =
        Queue.fold(scheduled, ~init=model, ~f=(m, a) => update(a, m).model);
      Queue.clear(scheduled);
      settle(calc(model));
    };
  }
  and calc = (~is_edited=false, model) => {
    CodeWithStatics.StaticsDebounce.force_on_next := is_edited;
    calculate(
      ~settings=Language.CoreSettings.on,
      ~autoprobe_mode=Off,
      ~is_edited,
      ~schedule_action=Queue.enqueue(scheduled),
      model,
    );
  };
  let act = (a, model) => settle(calc(update(to_cell(a), model).model));
  let syntax = model => cell(model).editor.editor.syntax;
  let drawer = model =>
    switch (syntax(model).drawers.steps) {
    | Some(d) => d
    | None => fail("no steps drawer")
    };
  let reserved = model =>
    Id.Map.data(syntax(model).refractor_rows) |> List.fold(~init=0, ~f=max);
  Exn.protect(
    ~finally=WorkerClient.cancel,
    ~f=() => {
      let start = settle(calc(~is_edited=true, init));
      let ce = cell(start);
      let id = Test_ProbeSteps.probe_id(ce.editor.editor.state.zipper);
      let sample =
        List.hd_exn(
          Id.Map.find_exn(EvalResult.Model.dynamics(ce.result), id),
        );
      let opened =
        act(
          MainEditor(
            Perform(
              Probe(ShowSteps(Language.Sample.ref_of_sample(sample))),
            ),
          ),
          start,
        );
      let { owner, _ }: CachedSyntax.drawer(_) = drawer(opened);
      let kept = (label, model) => {
        let d = drawer(model);
        check(
          bool,
          label ++ ": the same opening",
          true,
          CachedSyntax.equal_owner(owner, d.owner),
        );
        check(int, label ++ ": its height", 9, d.measured_rows);
        check(int, label ++ ": its rows in the code", 9, reserved(model));
        model;
      };
      act(DrawerRows(owner, 9), opened)
      |> kept("measured")
      |> act(ResultAction(ProbeStepperAction(StepForward(0))))
      |> kept("after a step")
      |> act(MainEditor(Perform(Move(Local(Left, ByChar)))))
      |> kept("after a caret move")
      |> ignore;
    },
  );
};

let code = () =>
  Test_TailProbe.zipper("let f = fun x -> ^^probe(x + 1) in f(1)");
let settings = {
  ...Settings.Model.init,
  instructor_mode: true,
};

let code_exercise = () => {
  let pos = CodeExercise.YourImpl;
  let blank =
    CodeExercise.blank_spec(
      ~title="",
      ~module_name="",
      ~point_distribution={
        test_validation: 1,
        mutation_testing: 1,
        impl_grading: 1,
      },
      ~required_tests=1,
      ~provided_tests=1,
      ~num_wrong_impls=0,
    );
  keeps_drawer(
    ~init=
      CodeExerciseMode.Model.of_spec(
        ~settings=settings.core,
        ~instructor_mode=true,
        CodeExercise.put_main_editor(~selection=pos, blank, code()),
      ),
    ~update=CodeExerciseMode.Update.update(~settings, ~schedule_action=()),
    ~calculate=CodeExerciseMode.Update.calculate,
    ~to_cell=a => Editor(pos, a),
    ~cell=m => CodeExercise.get_stitched(pos, m.cells),
  );
};

let tutorial = () => {
  let pos = Tutorial.YourImpl;
  let lesson = Lazy.force(List.hd_exn(TutorialSettings.lessons).spec);
  keeps_drawer(
    ~init=
      TutorialMode.Model.of_spec(
        ~settings=settings.core,
        ~instructor_mode=true,
        Tutorial.put_main_editor(~selection=pos, lesson, code()),
      ),
    ~update=TutorialMode.Update.update(~settings, ~schedule_action=()),
    ~calculate=TutorialMode.Update.calculate,
    ~to_cell=a => Editor(pos, a),
    ~cell=m => Tutorial.get_stitched(pos, m.cells),
  );
};

let derivation = () =>
  keeps_drawer(
    ~init=
      DerivationExerciseMode.Model.of_spec(
        ~settings=settings.core,
        ~instructor_mode=true,
        {
          ...DerivationExercise.blank_spec(~title="", ~module_name=""),
          prelude: code(),
        },
      ),
    ~update=
      DerivationExerciseMode.Update.update(
        ~settings,
        ~schedule_action=(),
        ~scratch_mode=false,
      ),
    ~calculate=DerivationExerciseMode.Update.calculate,
    ~to_cell=a => Editor(Prelude, a),
    ~cell=
      m =>
        Option.value_exn(
          DerivationExercise.get_stitched_opt(Prelude, m.cells),
        ),
  );

let delete_buggy_cancels_worker = () => {
  let blank =
    CodeExercise.blank_spec(
      ~title="",
      ~module_name="",
      ~point_distribution={
        test_validation: 1,
        mutation_testing: 1,
        impl_grading: 1,
      },
      ~required_tests=1,
      ~provided_tests=1,
      ~num_wrong_impls=2,
    );
  Exn.protect(
    ~finally=WorkerClient.cancel,
    ~f=() => {
      let model =
        CodeExerciseMode.Model.of_spec(
          ~settings=settings.core,
          ~instructor_mode=true,
          blank,
        );
      CodeWithStatics.StaticsDebounce.force_on_next := true;
      let model =
        CodeExerciseMode.Update.calculate(
          ~settings=Language.CoreSettings.on,
          ~autoprobe_mode=Off,
          ~is_edited=true,
          ~schedule_action=_ => (),
          model,
        );
      check(
        bool,
        "worker request in flight before delete",
        true,
        Option.is_some(WorkerClient.latest_request^),
      );
      let _ =
        CodeExerciseMode.Update.update(
          ~settings,
          ~schedule_action=(),
          Instructor(DeleteBuggyImplementation(0)),
          model,
        );
      check(
        bool,
        "worker request cancelled on delete",
        true,
        Option.is_none(WorkerClient.latest_request^),
      );
    },
  );
};

let multiline_code = () =>
  Test_TailProbe.zipper(
    "let a = ^^probe(1) in\nlet b = 2 in\nlet c = 3 in\nlet d = 4 in\nlet e = 5 in\nlet f = 6 in\nf",
  );

let student_settings = {
  ...Settings.Model.init,
  instructor_mode: false,
};

let readonly_click_below_drawer =
    (
      type model,
      type action,
      ~label,
      ~init: model,
      ~update_instructor: (action, model) => Updated.t(model),
      ~update_student: (action, model) => Updated.t(model),
      ~calculate:
         (
           ~settings: Language.CoreSettings.t,
           ~autoprobe_mode: AutoProbe.t,
           ~is_edited: bool,
           ~schedule_action: action => unit,
           model
         ) =>
         model,
      ~to_cell: Cell.Update.t => action,
      ~cell: model => Cell.Model.t,
      ~main_editor: model => Editor.t,
    ) => {
  let scheduled = Queue.create();
  let rec settle = model => {
    answer();
    if (Queue.is_empty(scheduled)) {
      model;
    } else {
      let model =
        Queue.fold(scheduled, ~init=model, ~f=(m, a) =>
          update_instructor(a, m).model
        );
      Queue.clear(scheduled);
      settle(calc(model));
    };
  }
  and calc = (~is_edited=false, model) => {
    CodeWithStatics.StaticsDebounce.force_on_next := is_edited;
    calculate(
      ~settings=Language.CoreSettings.on,
      ~autoprobe_mode=Off,
      ~is_edited,
      ~schedule_action=Queue.enqueue(scheduled),
      model,
    );
  };
  Exn.protect(
    ~finally=WorkerClient.cancel,
    ~f=() => {
      let start = settle(calc(~is_edited=true, init));
      let ce = cell(start);
      let id = Test_ProbeSteps.probe_id(ce.editor.editor.state.zipper);
      let sample =
        List.hd_exn(
          Id.Map.find_exn(EvalResult.Model.dynamics(ce.result), id),
        );
      let opened =
        settle(
          calc(
            update_instructor(
              to_cell(
                MainEditor(
                  Perform(
                    Probe(ShowSteps(Language.Sample.ref_of_sample(sample))),
                  ),
                ),
              ),
              start,
            ).
              model,
          ),
        );
      let owner =
        switch (cell(opened).editor.editor.syntax.drawers.steps) {
        | Some(d) => d.owner
        | None => fail(label ++ ": no steps drawer")
        };
      /* DrawerRows updates model.cells without recalculating model.editors. */
      let resized =
        update_student(to_cell(DrawerRows(owner, 5)), opened).model;
      /* Visual row 6 is source line 1 (`let b = 2 in`) below the 5-row drawer.
         Without drawer heights, row 6 hits source line 6 (`f`). */
      let clicked =
        update_student(
          to_cell(
            MainEditor(
              Perform(
                Move(
                  Point(
                    {
                      row: 6,
                      col: 4,
                    },
                    None,
                  ),
                ),
              ),
            ),
          ),
          resized,
        ).
          model;
      let ed = main_editor(clicked);
      let token =
        switch (Indicated.for_decoration(ed.state.zipper)) {
        | Some({ piece: Tile(t), _ }) =>
          Tile.single_token(t) |> Option.value(~default="")
        | _ => ""
        };
      check(
        string,
        label ++ ": click lands on line below drawer",
        "b",
        token,
      );
    },
  );
};

let readonly_code_exercise = () => {
  let pos = CodeExercise.Prelude;
  let blank =
    CodeExercise.blank_spec(
      ~title="",
      ~module_name="",
      ~point_distribution={
        test_validation: 1,
        mutation_testing: 1,
        impl_grading: 1,
      },
      ~required_tests=1,
      ~provided_tests=1,
      ~num_wrong_impls=0,
    );
  readonly_click_below_drawer(
    ~label="CodeExercise",
    ~init=
      CodeExerciseMode.Model.of_spec(
        ~settings=settings.core,
        ~instructor_mode=false,
        CodeExercise.put_main_editor(~selection=pos, blank, multiline_code()),
      ),
    ~update_instructor=
      CodeExerciseMode.Update.update(~settings, ~schedule_action=()),
    ~update_student=
      CodeExerciseMode.Update.update(
        ~settings=student_settings,
        ~schedule_action=(),
      ),
    ~calculate=CodeExerciseMode.Update.calculate,
    ~to_cell=a => Editor(pos, a),
    ~cell=m => CodeExercise.get_stitched(pos, m.cells),
    ~main_editor=
      m => CodeExercise.main_editor_of_state(~selection=pos, m.editors),
  );
};

let readonly_tutorial = () => {
  let pos = Tutorial.HiddenTests;
  let lesson = Lazy.force(List.hd_exn(TutorialSettings.lessons).spec);
  readonly_click_below_drawer(
    ~label="Tutorial",
    ~init=
      TutorialMode.Model.of_spec(
        ~settings=settings.core,
        ~instructor_mode=false,
        Tutorial.put_main_editor(~selection=pos, lesson, multiline_code()),
      ),
    ~update_instructor=
      TutorialMode.Update.update(~settings, ~schedule_action=()),
    ~update_student=
      TutorialMode.Update.update(
        ~settings=student_settings,
        ~schedule_action=(),
      ),
    ~calculate=TutorialMode.Update.calculate,
    ~to_cell=a => Editor(pos, a),
    ~cell=m => Tutorial.get_stitched(pos, m.cells),
    ~main_editor=
      m => Tutorial.main_editor_of_state(~selection=pos, m.editors),
  );
};

let readonly_derivation = () =>
  readonly_click_below_drawer(
    ~label="DerivationExercise",
    ~init=
      DerivationExerciseMode.Model.of_spec(
        ~settings=settings.core,
        ~instructor_mode=false,
        {
          ...DerivationExercise.blank_spec(~title="", ~module_name=""),
          prelude: multiline_code(),
        },
      ),
    ~update_instructor=
      DerivationExerciseMode.Update.update(
        ~settings,
        ~schedule_action=(),
        ~scratch_mode=false,
      ),
    ~update_student=
      DerivationExerciseMode.Update.update(
        ~settings=student_settings,
        ~schedule_action=(),
        ~scratch_mode=false,
      ),
    ~calculate=DerivationExerciseMode.Update.calculate,
    ~to_cell=a => Editor(Prelude, a),
    ~cell=
      m =>
        Option.value_exn(
          DerivationExercise.get_stitched_opt(Prelude, m.cells),
        ),
    ~main_editor=
      m =>
        DerivationExercise.main_editor_of_state(
          ~selection=Prelude,
          m.editors,
        ),
  );

let exercise_answer_tickets = () => {
  let pos = CodeExercise.YourImpl;
  let blank =
    CodeExercise.blank_spec(
      ~title="",
      ~module_name="",
      ~point_distribution={
        test_validation: 1,
        mutation_testing: 1,
        impl_grading: 1,
      },
      ~required_tests=1,
      ~provided_tests=1,
      ~num_wrong_impls=0,
    );
  Exn.protect(
    ~finally=WorkerClient.cancel,
    ~f=() => {
      let scheduled = Queue.create();
      let model =
        CodeExerciseMode.Model.of_spec(
          ~settings=settings.core,
          ~instructor_mode=true,
          CodeExercise.put_main_editor(~selection=pos, blank, code()),
        );
      CodeWithStatics.StaticsDebounce.force_on_next := true;
      let model =
        CodeExerciseMode.Update.calculate(
          ~settings=Language.CoreSettings.on,
          ~autoprobe_mode=Off,
          ~is_edited=true,
          ~schedule_action=Queue.enqueue(scheduled),
          model,
        );
      let ce = CodeExercise.get_stitched(pos, model.cells);
      let asked =
        switch (ce.result.asked) {
        | Some(id) => id
        | None => fail("CodeExercise cell should record asked ticket")
        };
      answer();
      let has_answer =
        Queue.exists(
          scheduled,
          ~f=
            fun
            | CodeExerciseMode.Update.Editor(
                YourImpl,
                ResultAction(Answer(id, UpdateResult(_))),
              )
                when id == asked =>
              true
            | _ => false,
        );
      check(
        bool,
        "worker reply wrapped in Answer(asked, _)",
        true,
        has_answer,
      );
    },
  );
};

let tests = (
  "ExerciseDrawers",
  [
    test_case("steps in a code exercise", `Quick, code_exercise),
    test_case("steps in a tutorial", `Quick, tutorial),
    test_case("steps in a derivation exercise", `Quick, derivation),
    test_case(
      "deleting a buggy implementation cancels in-flight worker",
      `Quick,
      delete_buggy_cancels_worker,
    ),
    test_case(
      "read-only click below drawer in code exercise",
      `Quick,
      readonly_code_exercise,
    ),
    test_case(
      "read-only click below drawer in tutorial",
      `Quick,
      readonly_tutorial,
    ),
    test_case(
      "read-only click below drawer in derivation exercise",
      `Quick,
      readonly_derivation,
    ),
    test_case(
      "exercise worker replies carry Answer tickets",
      `Quick,
      exercise_answer_tickets,
    ),
  ],
);
