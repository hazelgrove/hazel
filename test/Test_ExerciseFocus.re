open Alcotest;
open Util;
open Web;

/* An exercise shows several cells, each with a program of its own that is made
 * of several cells' code. Whatever cell a sample is clicked or a call is pinned
 * in, it has to stay: only the runs of that cell's own program can tell whether
 * the call is still there. Here the modes are driven as the page does it, down
 * to the requests to the worker, which are answered at once. */

/* An exercise that is open on the page. */
type page = {
  act: Haz3lcore.Action.t => unit,
  /* a pass in which nothing changes */
  pass: unit => unit,
  cell: unit => CellEditor.Model.t,
};

/* What the worker would say to the request that is under way, if one is: the
   Worker of the tests (idb_stub.js) says nothing. */
let answer = () =>
  switch (WorkerClient.latest_request^) {
  | None => ()
  | Some({ request: { batch, _ }, callbacks, _ }) =>
    WorkerClient.cancel();
    callbacks.on_result(
      List.map(batch, ~f=((key, request)) =>
        (key, WorkerServer.evaluate_sync(request))
      ),
    );
  };

let settings = (~instructor_mode) => {
  ...Settings.Model.init,
  instructor_mode,
};

let open_page =
    /* done before the worker's first answer */
    (
      type model,
      type action,
      ~at_first: list(action),
      ~init: model,
      ~update: (action, model) => Updated.t(model),
      ~calculate:
         (
           ~settings: Language.CoreSettings.t,
           ~autoprobe_mode: Haz3lcore.AutoProbe.t,
           ~is_edited: bool,
           ~schedule_action: action => unit,
           model
         ) =>
         model,
      ~to_cell: CellEditor.Update.t => action,
      ~cell: model => CellEditor.Model.t,
    )
    : page => {
  WorkerClient.cancel();
  let model = ref(init);
  let scheduled = Queue.create();
  let calculate = (~is_edited) => {
    /* the statics that the page defers while one types */
    CodeWithStatics.StaticsDebounce.force_on_next := is_edited;
    model :=
      calculate(
        ~settings=Language.CoreSettings.on,
        ~autoprobe_mode=Off,
        ~is_edited,
        ~schedule_action=Queue.enqueue(scheduled),
        model^,
      );
  };
  let rec settle = () => {
    answer();
    if (!Queue.is_empty(scheduled)) {
      Queue.iter(scheduled, ~f=action =>
        model := update(action, model^).model
      );
      Queue.clear(scheduled);
      calculate(~is_edited=false);
      settle();
    };
  };
  calculate(~is_edited=true);
  List.iter(
    at_first,
    ~f=action => {
      model := update(action, model^).model;
      calculate(~is_edited=true);
    },
  );
  settle();
  {
    act: action => {
      model := update(to_cell(MainEditor(Perform(action))), model^).model;
      calculate(~is_edited=Haz3lcore.Action.is_edit(action));
      settle();
    },
    pass: () => {
      calculate(~is_edited=false);
      settle();
    },
    cell: () => cell(model^),
  };
};

/* Every cell of an exercise has this code: a call for each of two samples, and
   a value that the next cell's code can follow. */
let code = (~name="f", ()): Haz3lcore.Zipper.t =>
  AtOnce.zipper(
    Printf.sprintf(
      "let %s = fun x -> ^^probe(x) in %s(1) + %s(2)",
      name,
      name,
      name,
    ),
  );

let code_exercise = (~at_first=[], ~instructor_mode, pos): page => {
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
  open_page(
    ~at_first,
    ~init=
      CodeExerciseMode.Model.of_spec(
        ~settings=(),
        ~instructor_mode,
        CodeExercise.positioned_editors(blank)
        |> List.fold(~init=blank, ~f=(spec, (pos, _)) =>
             CodeExercise.put_main_editor(~selection=pos, spec, code())
           ),
      ),
    ~update=
      CodeExerciseMode.Update.update(
        ~settings=settings(~instructor_mode),
        ~schedule_action=(),
      ),
    ~calculate=CodeExerciseMode.Update.calculate,
    ~to_cell=action => Editor(pos, action),
    ~cell=model => CodeExercise.get_stitched(pos, model.cells),
  );
};

let tutorial = (~instructor_mode, pos): page => {
  let lesson = Lazy.force(List.hd_exn(TutorialSettings.lessons).spec);
  open_page(
    ~at_first=[],
    ~init=
      TutorialMode.Model.of_spec(
        ~settings=(),
        ~instructor_mode,
        Tutorial.positioned_editors(lesson)
        |> List.fold(~init=lesson, ~f=(spec, (pos, _)) =>
             Tutorial.put_main_editor(~selection=pos, spec, code())
           ),
      ),
    ~update=
      TutorialMode.Update.update(
        ~settings=settings(~instructor_mode),
        ~schedule_action=(),
      ),
    ~calculate=TutorialMode.Update.calculate,
    ~to_cell=action => Editor(pos, action),
    ~cell=model => Tutorial.get_stitched(pos, model.cells),
  );
};

let derivation_exercise = (pos): page =>
  open_page(
    ~at_first=[],
    ~init=
      DerivationExerciseMode.Model.of_spec(
        ~settings=(),
        ~instructor_mode=true,
        {
          ...DerivationExercise.blank_spec(~title="", ~module_name=""),
          prelude: code(),
          setup: code(),
        },
      ),
    ~update=
      DerivationExerciseMode.Update.update(
        ~settings=settings(~instructor_mode=true),
        ~schedule_action=(),
        ~scratch_mode=false,
      ),
    ~calculate=DerivationExerciseMode.Update.calculate,
    ~to_cell=action => Editor(pos, action),
    ~cell=
      model =>
        DerivationExercise.get_stitched_opt(pos, model.cells)
        |> Option.value_exn,
  );

let theorem_exercise =
    (
      ~instructor_mode=true,
      ~to_cell: CellEditor.Update.t => TheoremExerciseMode.Update.t,
      cell: TheoremExerciseMode.Model.cells => CellEditor.Model.t,
    )
    : page =>
  open_page(
    ~at_first=[],
    ~init=
      TheoremExerciseMode.Model.of_spec({
        ...TheoremExercise.blank_spec(~title="", ~module_name=""),
        prelude: code(),
        /* Redefining the prelude in a lemma suspends the goal. */
        lemmas: code(~name="lemma", ()),
        theorem: code(~name="goal", ()),
      }),
    ~update=
      TheoremExerciseMode.Update.update(
        ~settings=settings(~instructor_mode),
      ),
    ~calculate=TheoremExerciseMode.Update.calculate,
    ~to_cell,
    ~cell=model =>
    cell(model.cells)
  );

let focus = (page): Language.Sample.Focus.t =>
  page.cell().editor.editor.state.zipper.refractors.sample_focus;

let stays = (msg, page) => {
  let chosen = focus(page);
  page.pass();
  page.pass();
  check(
    Test_Evaluator_ProbeFocus.focus_testable,
    msg ++ " stays",
    chosen,
    focus(page),
  );
};

/* Click the second sample, then pin its call. */
let keeps_what_is_chosen = (page): unit => {
  let cell = page.cell();
  let id =
    switch (cell.editor.editor.state.zipper.refractors.manuals) {
    | [(id, _)] => id
    | manuals => failf("%d probes", List.length(manuals))
    };
  let sample =
    switch (Language.Dynamics.Map.lookup(id, cell.editor.dynamics)) {
    | Some([_, second]) => second
    | samples =>
      failf("%d samples", List.length(Option.value(samples, ~default=[])))
    };
  let call = Language.CallStack.ids_of_stack(sample.call_stack);
  let is_call = check(list(testable(Id.pp, Id.equal)));

  page.act(
    Project(
      SampleFocus(Capture(Language.Sample.capture_of_sample(sample))),
    ),
  );
  is_call("the clicked sample's call", call, focus(page).calls);
  stays("the clicked sample", page);

  page.act(Project(SampleFocus(TogglePin(call))));
  is_call(
    "the pinned call",
    call,
    Option.value(focus(page).pinned, ~default=[]),
  );
  stays("the pin", page);
};

let tests = (
  "ExerciseFocus",
  List.concat([
    List.map(
      ~f=
        ((name, pos)) =>
          test_case("Code exercise, " ++ name, `Quick, () =>
            keeps_what_is_chosen(code_exercise(~instructor_mode=true, pos))
          ),
      [
        ("Prelude", CodeExercise.Prelude),
        ("Correct Implementation", CorrectImpl),
        ("Student's Implementation", YourImpl),
        ("Implementation Validation", YourTestsTesting),
        ("Mutant 1", HiddenBugs(0)),
        ("Mutant 2", HiddenBugs(1)),
        ("Hidden Tests", HiddenTests),
      ],
    ),
    List.map(
      ~f=
        ((name, pos)) =>
          test_case("Code exercise for students, " ++ name, `Quick, () =>
            keeps_what_is_chosen(code_exercise(~instructor_mode=false, pos))
          ),
      [
        /* (the Prelude is read-only for them, and takes no click) */
        ("Your Implementation", CodeExercise.YourImpl),
        ("Implementation Validation", YourTestsTesting),
      ],
    ),
    [
      /* The answers that are under way are for the mutants as they were. */
      test_case("Code exercise, a mutant is deleted during a run", `Quick, () =>
        keeps_what_is_chosen(
          code_exercise(
            ~at_first=[Instructor(DeleteBuggyImplementation(0))],
            ~instructor_mode=true,
            HiddenBugs(0),
          ),
        )
      ),
      test_case("Tutorial, your code", `Quick, () =>
        keeps_what_is_chosen(tutorial(~instructor_mode=false, YourImpl))
      ),
      test_case("Tutorial, Hidden Tests", `Quick, () =>
        keeps_what_is_chosen(tutorial(~instructor_mode=true, HiddenTests))
      ),
      test_case("Derivation exercise, Prelude", `Quick, () =>
        keeps_what_is_chosen(derivation_exercise(Prelude))
      ),
      test_case("Derivation exercise, Setup", `Quick, () =>
        keeps_what_is_chosen(derivation_exercise(Setup))
      ),
      test_case("Theorem exercise, Prelude", `Quick, () =>
        keeps_what_is_chosen(
          theorem_exercise(
            ~to_cell=action => Prelude(action),
            cells => cells.prelude,
          ),
        )
      ),
      test_case(
        "Theorem exercise for students, Prelude settles",
        `Quick,
        () => {
          let page =
            theorem_exercise(
              ~instructor_mode=false,
              ~to_cell=action => Prelude(action),
              cells => cells.prelude,
            );
          check(
            bool,
            "prelude worker reply settles in student mode",
            false,
            EvalResult.Model.eval_is_pending(page.cell().result),
          );
        },
      ),
      test_case("Theorem exercise, Lemmas", `Quick, () =>
        keeps_what_is_chosen(
          theorem_exercise(
            ~to_cell=action => Lemmas(action),
            cells => cells.lemmas,
          ),
        )
      ),
      test_case("Theorem exercise, Theorem", `Quick, () =>
        keeps_what_is_chosen(
          theorem_exercise(
            ~to_cell=action => Theorem(action),
            cells => cells.theorem,
          ),
        )
      ),
    ],
  ]),
);
