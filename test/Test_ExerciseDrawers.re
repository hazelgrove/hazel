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
      let after_move =
        act(DrawerRows(owner, 9), opened)
        |> kept("measured")
        |> act(ResultAction(ProbeStepperAction(StepForward(0))))
        |> kept("after a step")
        |> act(MainEditor(Perform(Move(Local(Left, ByChar)))))
        |> kept("after a caret move");
      let span = Language.Sample.ref_of_sample(sample);
      let focused =
        Cell.Selection.Result(EvalResult.Selection.ProbeSteps(span, Here()));
      check(
        bool,
        "focused steps drawer stays selected while open",
        true,
        Poly.equal(
          focused,
          Cell.Selection.clamp(~selection=focused, cell(after_move)),
        ),
      );
      let closed = act(MainEditor(Perform(Probe(HideSteps))), after_move);
      check(
        bool,
        "closing steps drawer clamps selection back to MainEditor",
        true,
        Poly.equal(
          Cell.Selection.MainEditor,
          Cell.Selection.clamp(~selection=focused, cell(closed)),
        ),
      );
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

let scratch_code_to_drv_clamp = () => {
  let drv = ScratchMode.Scratchpad.blank_drv(~settings=settings.core, "drv");
  let model =
    ScratchMode.Model.{
      current: 0,
      scratchpads: [drv],
    };
  let span =
    Language.Sample.{
      probe_id: Id.mk(),
      stack: [],
      opened: None,
    };
  let sel =
    ScratchMode.Selection.Cell(
      Cell.Selection.Result(EvalResult.Selection.ProbeSteps(span, Here())),
    );
  switch (ScratchMode.Selection.clamp(~selection=sel, model)) {
  | Drv(InCell(_, MainEditor)) => ()
  | other =>
    failf(
      "expected Drv(InCell(_, MainEditor)), got %s",
      ScratchMode.Selection.show(other),
    )
  };
};

let tests = (
  "ExerciseDrawers",
  [
    test_case("steps in a code exercise", `Quick, code_exercise),
    test_case("steps in a tutorial", `Quick, tutorial),
    test_case("steps in a derivation exercise", `Quick, derivation),
    test_case(
      "clamping a Code drawer selection on a Drv slide moves to Drv MainEditor",
      `Quick,
      scratch_code_to_drv_clamp,
    ),
  ],
);
