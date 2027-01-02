open Alcotest;
open Haz3lcore;
open Web;
module Cell = CellEditor;

/* A drawer belongs to its cell. Even modes that store the editor
   separately must preserve its opening and height across calculations. */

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

let settings = {
  ...Settings.Model.init,
  instructor_mode: true,
};

/* The close button and Escape both send HideSteps. Turning evaluation
   off removes the same drawer during calculation alone. */
let check_focus = (~editors, ~select, ~close, span) => {
  let update = Test_DerivationSelection.page_update;
  let source = select(Cell.Selection.MainEditor);
  let focus = select(Result(ProbeSteps(span, Here())));
  let page: Page.Model.t = {
    globals: Globals.Model.init(~settings, ()),
    editors,
    explain_this: ExplainThisModel.init,
    selection: source,
  };
  let calc = (~dynamics=true, page) =>
    Page.Update.calculate(
      ~schedule_action=_ => (),
      ~is_edited=false,
      ~dynamics,
      page,
    );
  let expect = (label, expected, page: Page.Model.t) =>
    check(
      string,
      label,
      Editors.Selection.show(expected),
      Editors.Selection.show(page.selection),
    );
  let active = calc(update(MakeActive(focus), page));
  expect("open steps retain focus", focus, active);
  let closed = (label, change) =>
    expect(label, source, Test_LiveDrawers.Replay.returns_to_source(change));
  closed("steps closed", () => calc(update(Editors(close), active)));
  closed("evaluation off", () => calc(~dynamics=false, active));
};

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
      ~editors: model => Editors.Model.t,
      ~select: Cell.Selection.t => Editors.Selection.t,
      ~wrap: action => Editors.Update.t,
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
      let { owner, content, _ }: CachedSyntax.drawer(_) = drawer(opened);
      check_focus(
        ~editors=editors(opened),
        ~select,
        ~close=wrap(to_cell(MainEditor(Perform(Probe(HideSteps))))),
        content,
      );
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
    ~editors=
      m =>
        Exercises({
          current: 0,
          exercises: [Code(m)],
        }),
    ~select=s => Exercises(Code(Cell(pos, s))),
    ~wrap=a => Exercises(Exercise(a)),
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
    ~editors=
      m =>
        Tutorial({
          current: 0,
          exercises: [TutorialsMode.Exercise.of_model(m)],
        }),
    ~select=s => Tutorial(Cell(pos, s)),
    ~wrap=a => Tutorial(Tutorial(a)),
    ~cell=m => Tutorial.get_stitched(pos, m.cells),
  );
};

let derivation = (scratch, ()) => {
  /* Scratch shows the setup, but hides the prelude. */
  let pos = scratch ? DerivationExercise.Setup : DerivationExercise.Prelude;
  let blank = DerivationExercise.blank_spec(~title="", ~module_name="");
  keeps_drawer(
    ~init=
      DerivationExerciseMode.Model.of_spec(
        ~settings=settings.core,
        ~instructor_mode=true,
        DerivationExercise.put_main_editor(~selection=pos, blank, code()),
      ),
    ~update=
      DerivationExerciseMode.Update.update(
        ~settings,
        ~schedule_action=(),
        ~scratch_mode=scratch,
      ),
    ~calculate=DerivationExerciseMode.Update.calculate,
    ~to_cell=a => Editor(pos, a),
    ~editors=
      m =>
        scratch
          ? Scratch({
              current: 0,
              scratchpads: [
                {
                  name: "",
                  kind: Drv(m),
                  dormant: false,
                },
              ],
            })
          : Exercises({
              current: 0,
              exercises: [Derivation(m)],
            }),
    ~select=
      s =>
        scratch
          ? Scratch(Drv(InCell(pos, s)))
          : Exercises(Derivation(InCell(pos, s))),
    ~wrap=a => scratch ? Scratch(DrvAction(a)) : Exercises(Derivation(a)),
    ~cell=
      m =>
        Option.value_exn(DerivationExercise.get_stitched_opt(pos, m.cells)),
  );
};

let theorem = () =>
  keeps_drawer(
    ~init=
      TheoremExerciseMode.Model.of_spec({
        ...TheoremExercise.blank_spec(~title="", ~module_name=""),
        lemmas: code(),
      }),
    ~update=TheoremExerciseMode.Update.update(~settings),
    ~calculate=TheoremExerciseMode.Update.calculate,
    ~to_cell=a => Lemmas(a),
    ~editors=
      m =>
        Exercises({
          current: 0,
          exercises: [Theorem(m)],
        }),
    ~select=s => Exercises(TheoremExercise(Lemmas(s))),
    ~wrap=a => Exercises(TheoremExercise(a)),
    ~cell=m => m.cells.lemmas,
  );

let config = () => {
  let cell = Cell.Model.mk(Editor.Model.mk(code(), ~root=Exp));
  keeps_drawer(
    ~init=
      ConfigurationMode.Model.{
        current: 0,
        configs: [(Shortcuts, cell)],
      },
    ~update=
      ConfigurationMode.Update.update(
        ~settings,
        ~apply_settings=_ => (),
        ~schedule_action=(),
      ),
    ~calculate=
      (~settings, ~autoprobe_mode, ~is_edited) =>
        ConfigurationMode.Update.calculate(
          ~settings,
          ~autoprobe_mode,
          ~is_edited,
        ),
    ~to_cell=a => CellAction(a),
    ~editors=m => Config(m),
    ~select=s => Configuration(Cell(s)),
    ~wrap=a => Configuration(a),
    ~cell=m => snd(ConfigurationMode.Model.get_current_config(m)),
  );
};

let deleted_hidden_bug = () => {
  let pos = CodeExercise.HiddenBugs(0);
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
      ~num_wrong_impls=1,
    );
  let ex =
    CodeExerciseMode.Model.of_spec(
      ~settings=settings.core,
      ~instructor_mode=true,
      CodeExercise.put_main_editor(~selection=pos, blank, code()),
    );
  let page = selection =>
    Page.Model.{
      globals: Globals.Model.init(~settings, ()),
      editors:
        Exercises({
          current: 0,
          exercises: [Code(ex)],
        }),
      explain_this: ExplainThisModel.init,
      selection,
    };
  let delete =
    Page.Update.Editors(
      Exercises(Exercise(Instructor(DeleteBuggyImplementation(0)))),
    );
  let updated =
    Test_DerivationSelection.page_update(
      delete,
      page(Exercises(Code(Cell(pos, MainEditor)))),
    );
  check(
    string,
    "deleting selected hidden bug does not crash",
    Editors.Selection.show(Exercises(Code(Cell(pos, MainEditor)))),
    Editors.Selection.show(updated.selection),
  );
  let span: Language.Sample.span_ref = {
    probe_id: Id.mk(),
    stack: [],
    opened: None,
  };
  let clamped =
    Test_LiveDrawers.Replay.returns_to_source(() =>
      Test_DerivationSelection.page_update(
        delete,
        page(
          Exercises(Code(Cell(pos, Result(ProbeSteps(span, Here()))))),
        ),
      )
    );
  check(
    string,
    "deleting hidden bug with focused steps clamps to main editor",
    Editors.Selection.show(Exercises(Code(Cell(pos, MainEditor)))),
    Editors.Selection.show(clamped.selection),
  );
};

let tests = (
  "ExerciseDrawers",
  [
    test_case("steps in a code exercise", `Quick, code_exercise),
    test_case(
      "deleted hidden bug in a code exercise",
      `Quick,
      deleted_hidden_bug,
    ),
    test_case("steps in a tutorial", `Quick, tutorial),
    test_case("steps in a derivation exercise", `Quick, derivation(false)),
    test_case("steps in a scratch derivation", `Quick, derivation(true)),
    test_case("steps in a theorem exercise", `Quick, theorem),
    test_case("steps in configuration", `Quick, config),
  ],
);
