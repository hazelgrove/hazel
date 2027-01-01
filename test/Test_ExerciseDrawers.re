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

let blank_code =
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

let code_exercise = () => {
  let pos = CodeExercise.YourImpl;
  keeps_drawer(
    ~init=
      CodeExerciseMode.Model.of_spec(
        ~settings=settings.core,
        ~instructor_mode=true,
        CodeExercise.put_main_editor(~selection=pos, blank_code, code()),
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

/* As an instructor, steps are opened in cells of every kind of exercise. For a
   student they close where a step or Close would be refused, also in the
   exercises that are not on the screen, and nothing else changes. */
let role_changes = () => {
  let steps = (editor: Editor.t) => editor.state.zipper.refractors.stepping;
  let opened = zipper => {
    let editor = Editor.Model.mk(zipper, ~root=Exp);
    let span: Language.Sample.span_ref = {
      probe_id: Test_ProbeSteps.probe_id(editor.state.zipper),
      stack: [],
      opened: None,
    };
    let editor = {
      ...editor,
      state: {
        ...editor.state,
        zipper:
          Zipper.update_refractors(editor.state.zipper, r =>
            {
              ...r,
              stepping: Some(span),
            }
          ),
      },
    };
    check(bool, "steps are open", true, Option.is_some(steps(editor)));
    editor;
  };
  let code_model =
    CodeExerciseMode.Model.of_spec(
      ~settings=settings.core,
      ~instructor_mode=true,
      blank_code,
    );
  let code_model = {
    ...code_model,
    editors: {
      ...code_model.editors,
      prelude: opened(code()),
      your_impl: opened(code()),
    },
  };
  let derivation_model =
    DerivationExerciseMode.Model.of_spec(
      ~settings=settings.core,
      ~instructor_mode=true,
      DerivationExercise.blank_spec(~title="", ~module_name=""),
    );
  let derivation_model = {
    ...derivation_model,
    editors: {
      ...derivation_model.editors,
      prelude: opened(code()),
      setup: opened(code()),
    },
  };
  let m =
    Test_Undo.with_editors(
      Test_Undo.mk_model(),
      Exercises({
        current: 0,
        exercises: [Code(code_model), Derivation(derivation_model)],
      }),
    );
  let open_steps = (m: History.Model.t) =>
    switch (m.current.editors) {
    | Exercises({
        exercises: [Code({ editors: c, _ }), Derivation({ editors: d, _ })],
        _,
      }) =>
      List.map(
        [c.prelude, c.your_impl, d.prelude, d.setup],
        ~f=editor => {
          check(
            string,
            "the program",
            Editor.Model.to_string(opened(code())),
            Editor.Model.to_string(editor),
          );
          Option.is_some(steps(editor));
        },
      )
    | _ => fail("expected the two exercises")
    };
  let toggle = Test_Undo.(apply(_, set(InstructorMode)));
  let as_instructor = toggle(m);
  let check_open = (msg, expected, m) =>
    check(list(bool), msg, expected, open_steps(m));
  check_open("as an instructor", [true, true, true, true], as_instructor);
  let as_student = toggle(as_instructor);
  check_open("as a student", [false, true, false, true], as_student);
  check_open(
    "undone",
    [true, true, true, true],
    Test_Undo.(apply(as_student, undo)),
  );
};

let tests = (
  "ExerciseDrawers",
  [
    test_case(
      "open steps close for a student who could not use them",
      `Quick,
      role_changes,
    ),
    test_case("steps in a code exercise", `Quick, code_exercise),
    test_case("steps in a tutorial", `Quick, tutorial),
    test_case("steps in a derivation exercise", `Quick, derivation),
  ],
);
