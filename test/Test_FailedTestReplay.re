open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Haz3lcore;

module Cell = Web.CellEditor;
let calculate =
    (~settings=CoreSettings.on, ~edited=false, ~test_drawers=true, cell) =>
  Cell.Update.calculate(
    ~settings,
    ~queue_worker=None,
    ~is_edited=edited,
    ~test_drawers,
    ~stitch=x => x,
    cell,
  );

let run = (~settings=CoreSettings.on, ~test_drawers=true, src) =>
  switch (Parser.to_zipper(~root=Exp, src)) {
  | None => fail("Could not parse " ++ src)
  | Some(z) =>
    Editor.Model.mk(~root=Exp, z)
    |> Cell.Model.mk
    |> calculate(~settings, ~edited=true, ~test_drawers)
  };

let act = (~settings=CoreSettings.on, ~edited=false, a, cell) => {
  let web_settings = {
    ...Web.Settings.Model.init,
    core: settings,
  };
  Cell.Update.update(~settings=web_settings, a, cell).model
  |> calculate(~settings, ~edited);
};

let zipper = (cell: Cell.Model.t) => cell.editor.editor.state.zipper;
let drawers = cell => zipper(cell).refractors.multis.ephemerals;
let samples = (cell: Cell.Model.t) =>
  switch (Id.Map.to_alist(drawers(cell))) {
  | [(id, entry)] when entry.test_drawer =>
    check(
      bool,
      "the automatic drawer isn't an evaluation target",
      false,
      Id.Map.mem(CachedStatics.probe_ids_of_zipper(zipper(cell)), id),
    );
    Id.Map.find_exn(cell.editor.dynamics, id);
  | _ => fail("Expected one automatic test drawer")
  };

let show = (~settings=CoreSettings.on, sample, cell) =>
  act(
    ~settings,
    MainEditor(Perform(Probe(ShowSteps(Sample.ref_of_sample(sample))))),
    cell,
  );

let stepper = (cell: Cell.Model.t) =>
  switch (cell.result.probe_steps) {
  | Some(ps) => ps.stepper
  | None => fail("No stepper for the selected failure")
  };

let rec last = (m: Web.StepperBase.step_model) =>
  switch (m.next_step) {
  | None => Util.Calc.get_saved_exc(~print="current step", m.expr)
  | Some(next) => last(next)
  };
let expect = (source, cell) =>
  check(dhexp_typ, source, parse_exp(source), last(stepper(cell).root));

let forward = (~settings=CoreSettings.on, cell) => {
  let rec at_end =
          (m: Web.StepperBase.step_model): Web.StepperBase.step_action =>
    switch (m.next_step) {
    | None => StepForward(0)
    | Some(next) => NextStep(at_end(next))
    };
  act(
    ~settings,
    ResultAction(ProbeStepperAction(at_end(stepper(cell).root))),
    cell,
  );
};

let back = cell =>
  switch (Web.StepperView.Update.undo(stepper(cell))) {
  | Some(a) => act(ResultAction(ProbeStepperAction(a)), cell)
  | None => fail("Expected a step to undo")
  };

let replay = () => {
  let cell =
    run(
      {|let check = fun x -> test x + 1 == 3 end in
                   check(2); check(4); check(5); ()|},
    );
  switch (samples(cell)) {
  | [a, b] =>
    let first = show(a, cell);
    check(
      bool,
      "the stepper reserves space below the test",
      true,
      !Id.Map.is_empty(first.editor.editor.syntax.refractor_rows),
    );
    expect("false", first);
    let middle = back(first);
    expect("5 == 3", middle);
    expect("4 + 1 == 3", back(middle));
    expect("false", forward(middle));
    let second = show(b, middle);
    expect("false", second);
    expect("6 == 3", back(second));
    expect("5 + 1 == 3", back(back(second)));
    let closed = act(MainEditor(Perform(Probe(HideSteps))), second);
    check(
      bool,
      "close returns to samples",
      true,
      Option.is_none(closed.result.probe_steps),
    );
    check(int, "both samples remain", 2, List.length(samples(closed)));
  | _ => fail("Expected only runs two and three")
  };
};

let named_function = () => {
  let cell = run("let f = fun x -> x + 1 in test f(2) == 5 end");
  let start = show(List.hd_exn(samples(cell)), cell);
  expect("false", start);
  expect("f(2) == 5", start |> back |> back |> back |> back);
  let applied = start |> back |> back;
  expect("2 + 1 == 5", applied);
  expect("false", applied |> forward |> forward);
  let shadowed =
    run(
      {|let string_length = fun s -> 9 in test string_length("a") == 1 end|},
    );
  let start = show(List.hd_exn(samples(shadowed)), shadowed);
  expect({|string_length("a") == 1|}, start |> back |> back |> back);
  expect("9 == 1", back(start));
};

/* The call returns immediately, but expanding its captured environment
   duplicates every preceding function at each level. */
let bounded_capture = () => {
  let chain =
    List.init(25, ~f=i =>
      Printf.sprintf(
        "let f%d = fun x -> if x == 0 then 0 else f%d(x) + f%d(x) in ",
        i + 1,
        i,
        i,
      )
    )
    |> String.concat(~sep="");
  let cell =
    run("let f0 = fun x -> x in " ++ chain ++ "test f25(0) == 1 end");
  let sample = List.hd_exn(samples(cell));
  check(
    bool,
    "oversized closure is elided",
    true,
    List.exists(sample.env, ~f=(e: Sample.Env.entry) =>
      switch (e.value) {
      | Opaque => String.equal(e.binding.name, "f25")
      | Val(_) => false
      }
    ),
  );
  let opened = show(sample, cell);
  switch (opened.result.probe_steps) {
  | Some(ps) =>
    check(
      option(string),
      "explains which binding was too large",
      Some("f25"),
      ps.unavailable,
    );
    check(bool, "no unusable stepper", true, Option.is_none(ps.exp));
  | None => fail("Expected the unavailable replay drawer")
  };
};

let long_replay = () => {
  let cell =
    run(
      "let f = fun n -> if n == 0 then 0 else 1 + f(n - 1) in test f(110) == 1 end",
    );
  let opened = show(List.hd_exn(samples(cell)), cell);
  expect("f(110) == 1", opened);
  check(
    bool,
    "a long replay still supports manual steps",
    true,
    Option.is_some(Web.StepperView.Update.undo(stepper(forward(opened)))),
  );
};

let step_visibility = () => {
  let settings = CoreSettings.on;
  let count_clicks = (settings, src) => {
    let cell = run(~settings, src);
    let start = show(~settings, List.hd_exn(samples(cell)), cell);
    expect("false", start);
    let rec count = (n, cell) =>
      switch (Web.StepperView.Update.undo(stepper(cell))) {
      | None => n
      | Some(a) =>
        count(
          n + 1,
          act(~settings, ResultAction(ProbeStepperAction(a)), cell),
        )
      };
    count(0, start);
  };
  List.iter(
    [
      (
        "let f : Int -> Int = fun x -> x + 1 in test f(2) == 4 end",
        {
          ...settings.evaluation,
          show_ascription_steps: true,
        },
      ),
      (
        "let f = fun n -> if n == 0 then 0 else 1 + f(n - 1) in test f(2) == 1 end",
        {
          ...settings.evaluation,
          show_fixpoints: true,
        },
      ),
    ],
    ~f=((src, evaluation)) =>
    check(
      bool,
      "showing internal steps takes more clicks",
      true,
      count_clicks(
        {
          ...settings,
          evaluation,
        },
        src,
      )
      > count_clicks(settings, src),
    )
  );
};

let edit_to_pass = () => {
  let cell = run({|hint "Try again" test 2 + 2 == 5 end|});
  let open_cell = show(List.hd_exn(samples(cell)), cell);
  expect("false", open_cell);
  expect("2 + 2 == 5", back(back(open_cell)));
  let check_hint = () =>
    switch (Util.Calc.get_value(open_cell.result.result)) {
    | ResultOk({ state, _ }) =>
      check(
        list(option(string)),
        "the test report retains the hint",
        [Some("Try again")],
        EvaluatorState.get_tests(state) |> TestMap.to_list |> TestMap.hints,
      )
    | _ => fail("Expected completed test results")
    };
  check_hint();
  let passed =
    open_cell
    |> act(MainEditor(Perform(Select(All))))
    |> act(~edited=true, MainEditor(Perform(Paste("test 2 + 2 == 4 end"))));
  check(
    int,
    "the failed sample disappears",
    0,
    Id.Map.length(drawers(passed)),
  );
  check(
    bool,
    "the stepper closes",
    true,
    Option.is_none(passed.result.probe_steps),
  );
};

let placement = () => {
  List.iter(["test true end", "test ? end"], ~f=src =>
    check(int, src, 0, Id.Map.length(drawers(run(src))))
  );
  let example = run(~test_drawers=false, "test false end");
  check(int, "read-only example", 0, Id.Map.length(drawers(example)));
  let same_line = run("test 1 == 2 end; test 4 == 7 end; ()");
  check(
    bool,
    "recording failures does not open the stepper",
    true,
    Option.is_none(same_line.result.probe_steps),
  );
  check(
    int,
    "two independent predicates",
    2,
    Id.Map.length(drawers(same_line)),
  );
  check(
    bool,
    "failure markers do not reserve drawer rows",
    true,
    Id.Map.is_empty(same_line.editor.editor.syntax.refractor_rows),
  );
  let manual = run("test ^^probe(1 == 2) end");
  check(
    int,
    "keep the user's probe",
    1,
    List.length(zipper(manual).refractors.manuals),
  );
  check(int, "no second drawer", 0, Id.Map.length(drawers(manual)));
};

let failure_marker = () => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let actions: ref(list(Cell.Update.t)) = ref([]);
  let inject = action => {
    actions := [action, ...actions^];
    Ui_effect.Ignore;
  };
  let chip = (cell: Cell.Model.t) => {
    actions := [];
    let (id, entry) = List.hd_exn(Id.Map.to_alist(drawers(cell)));
    let refractors = zipper(cell).refractors;
    let piece =
      CachedSyntax.refractor_syntax_piece(
        id,
        cell.editor.editor.syntax.term_data,
      );
    let info =
      ProjectorInfo.mk_info(
        ~show_implicit_quantifiers=false,
        Refractors.to_projector(piece, id, entry),
        ~test_drawer=entry.test_drawer,
        ~stepping=refractors.stepping,
        ~statics=cell.editor.statics.info_map,
        ~sample_focus=refractors.sample_focus,
        ~dynamics=cell.editor.dynamics,
        ~elaborated=None,
      );
    let view =
      ProbeProj.failed_test_view(
        ~parent=
          fun
          | Probe(action) => inject(MainEditor(Perform(Probe(action))))
          | _ => fail("Expected a probe action from the failure marker"),
        ~drawers=ProjectorBase.View.no_drawers,
        info,
      );
    switch (view.offside) {
    | Some(node) => H.unsafe_convert_exn(node)
    | None => fail("Expected a failure marker")
    };
  };
  let click = node =>
    H.User_actions.click_on(
      node,
      ~extra_event_fields=[
        (
          "stopPropagation",
          Js_of_ocaml.Js.Unsafe.inject(
            Js_of_ocaml.Js.wrap_callback(() => ()),
          ),
        ),
      ],
    );
  let dispatch = cell =>
    switch (actions^) {
    | [action] => act(action, cell)
    | actions =>
      failf("Expected one replay action, got %d", List.length(actions))
    };
  let small =
    run("let check = fun x -> test x < 0 end in check(1); check(2); ()");
  check(
    string,
    "uncapped marker count",
    "✗ failed (2 runs)",
    H.inner_text(chip(small)),
  );
  let calls =
    List.init(15, ~f=i => Printf.sprintf("check(%d); ", i + 1))
    |> String.concat(~sep="");
  let capped =
    run("let check = fun x -> test x < 0 end in " ++ calls ++ "()");
  let marker = chip(capped);
  check(
    string,
    "capped marker count",
    "✗ failed (11+ runs)",
    H.inner_text(marker),
  );
  click(marker);
  let opened = dispatch(capped);
  expect("false", opened);
  expect("15 < 0", back(opened));
  let picker =
    switch (zipper(opened).refractors.stepping) {
    | Some(span) =>
      actions := [];
      Web.ProbeSteps.failed_run_picker(
        ~pick=
          s =>
            inject(
              MainEditor(
                Perform(Probe(ShowSteps(Sample.ref_of_sample(s)))),
              ),
            ),
        span,
        samples(opened),
      )
      |> List.hd_exn
      |> H.unsafe_convert_exn;
    | None => fail("Expected an open replay")
    };
  let options =
    H.select(picker, ~selector="option") |> List.map(~f=H.inner_text);
  check(
    list(string),
    "first ten failures and the latest",
    List.init(10, ~f=i => "Failure " ++ string_of_int(i + 1))
    @ ["Latest failure"],
    options,
  );
  H.User_actions.change(picker, ~value="0");
  let first = dispatch(opened);
  expect("false", first);
  expect("1 < 0", back(first));
  click(chip(first));
  let closed = dispatch(first);
  check(
    bool,
    "the marker closes the stepper",
    true,
    Option.is_none(closed.result.probe_steps),
  );
};

let stitched_replay = () => {
  let cell = run("test 4 + 1 == 3 end");
  let opened = show(List.hd_exn(samples(cell)), cell) |> back;
  let stitch = (~source_edit, editor) =>
    Cell.Model.with_stitched_editor(~clear_replay=source_edit, editor, opened)
    |> calculate(~edited=source_edit);
  let source = cell.editor.editor;
  expect("5 == 3", stitch(~source_edit=false, source));
  let closed = stitch(~source_edit=true, source);
  check(
    bool,
    "source edit closes replay",
    true,
    Option.is_none(closed.result.probe_steps),
  );
  let removed = Zipper.update_ephemerals(_ => Id.Map.empty, zipper(cell));
  let missing =
    stitch(
      ~source_edit=false,
      {
        ...source,
        state: {
          ...source.state,
          zipper: removed,
        },
      },
    );
  check(
    bool,
    "losing the probe clears selection",
    true,
    Option.is_none(zipper(missing).refractors.stepping),
  );
};

let code_exercise_spec = () =>
  Web.CodeExercise.blank_spec(
    ~title="test",
    ~module_name="Test",
    ~point_distribution={
      test_validation: 10,
      mutation_testing: 40,
      impl_grading: 50,
    },
    ~required_tests=0,
    ~provided_tests=0,
    ~num_wrong_impls=0,
  );

/* Drive each mode's real action routing. Evaluate the cell locally so the
   test doesn't need a browser worker. */
let mode_replay = () => {
  open Web;
  let settings = {
    ...Settings.Model.init,
    instructor_mode: false,
    core: CoreSettings.on,
  };
  let schedule_action = _ => ();
  let cell = run("test 4 + 1 == 3 end");
  let span = Sample.ref_of_sample(List.hd_exn(samples(cell)));
  /* Keep the caret on a separate expression in the same editable cell. */
  let source = run("test 4 + 1 == 3 end; 7");
  let replay = show(List.hd_exn(samples(source)), source) |> back;
  let check_editable = (dispatch, get, model) => {
    let stitch = (~core=settings.core, m, is_edited) => {
      let (clear_replay, editor, cell) = get(m);
      Cell.Model.with_stitched_editor(~clear_replay, editor, cell)
      |> calculate(~settings=core, ~edited=is_edited);
    };
    List.iter(
      [Settings.Update.Evaluation(ShowSettings), Evaluation(ShowRecord)],
      ~f=action => {
        let changed =
          Settings.Update.update(
            ~mode=Scratch,
            ~tutorial_reference_available=false,
            ~action,
            ~settings,
          );
        check(bool, "stepper settings autosave", true, changed.is_edit);
        expect(
          "5 == 3",
          stitch(~core=changed.model.core, model, changed.is_edit),
        );
      },
    );
    let toggle: Updated.t(_) = dispatch(Action.ToggleManual, model);
    let kept = stitch(toggle.model, toggle.is_edit);
    check(
      bool,
      "a manual probe was added",
      true,
      !List.is_empty(zipper(kept).refractors.manuals),
    );
    expect("5 == 3", kept);
    let removed: Updated.t(_) = dispatch(Action.RemoveAll, toggle.model);
    let closed = stitch(removed.model, removed.is_edit);
    check(
      bool,
      "remove all closes replay",
      true,
      Option.is_none(closed.result.probe_steps),
    );
    check(
      bool,
      "failure marker remains",
      true,
      !Id.Map.is_empty(drawers(closed)),
    );
  };
  let exercise = (dispatch, get, put, model) => {
    let act = (a, model) => {
      let updated: Updated.t(_) = dispatch(a, model);
      let next = calculate(~edited=updated.is_edit, get(updated.model));
      put(next, updated.model);
    };
    let opened =
      act(
        Cell.Update.MainEditor(Perform(Probe(ShowSteps(span)))),
        put(cell, model),
      );
    expect("false", get(opened));
    let undo =
      Option.value_exn(StepperView.Update.undo(stepper(get(opened))));
    let stepped = act(ResultAction(ProbeStepperAction(undo)), opened);
    expect("5 == 3", get(stepped));
    let closed = act(MainEditor(Perform(Probe(HideSteps))), stepped);
    check(
      bool,
      "read-only replay closes",
      true,
      Option.is_none(get(closed).result.probe_steps),
    );
    stepped;
  };
  {
    module M = TutorialMode;
    let model =
      M.Model.of_spec(
        ~settings=settings.core,
        ~instructor_mode=false,
        Lazy.force(List.hd_exn(TutorialSettings.lessons).spec),
      );
    {
      let pos = Tutorial.YourImpl;
      let editor = source.editor.editor;
      check_editable(
        (probe, m) =>
          M.Update.update(
            ~settings,
            ~schedule_action,
            Editor(pos, MainEditor(Perform(Probe(probe)))),
            m,
          ),
        (m: M.Model.t) =>
          (
            m.clear_replay,
            Tutorial.main_editor_of_state(~selection=pos, m.editors),
            Tutorial.get_stitched(pos, m.cells),
          ),
        {
          ...model,
          editors:
            Tutorial.put_main_editor(~selection=pos, model.editors, editor),
          cells: Tutorial.put_stitched(pos, model.cells, replay),
        },
      );
    };
    let pos = Tutorial.HiddenTests;
    let update = M.Update.update(~settings, ~schedule_action);
    let stepped =
      exercise(
        (a, m) => update(Editor(pos, a), m),
        (m: M.Model.t) => Tutorial.get_stitched(pos, m.cells),
        (c, m: M.Model.t) =>
          {
            ...m,
            cells: Tutorial.put_stitched(pos, m.cells, c),
          },
        model,
      );
    let probe =
      update(
        Editor(YourImpl, MainEditor(Perform(Probe(ToggleManual)))),
        stepped,
      );
    check(bool, "probe action still autosaves", true, probe.is_edit);
    let restitch = (m: M.Model.t, edited) =>
      Cell.Model.with_stitched_editor(
        ~clear_replay=m.clear_replay,
        cell.editor.editor,
        Tutorial.get_stitched(pos, m.cells),
      )
      |> calculate(~edited);
    expect("5 == 3", restitch(probe.model, probe.is_edit));
    let edit =
      update(
        Editor(YourImpl, MainEditor(Perform(Insert("1")))),
        probe.model,
      );
    let after_edit = restitch(edit.model, edit.is_edit);
    check(
      bool,
      "editing another cell closes replay",
      true,
      Option.is_none(after_edit.result.probe_steps),
    );
  };
  {
    module M = CodeExerciseMode;
    let spec = code_exercise_spec();
    {
      let pos = CodeExercise.YourImpl;
      let model =
        M.Model.of_spec(
          ~settings=settings.core,
          ~instructor_mode=false,
          spec,
        );
      let editor = source.editor.editor;
      check_editable(
        (probe, m) =>
          M.Update.update(
            ~settings,
            ~schedule_action,
            Editor(pos, MainEditor(Perform(Probe(probe)))),
            m,
          ),
        (m: M.Model.t) =>
          (
            m.clear_replay,
            CodeExercise.main_editor_of_state(~selection=pos, m.editors),
            CodeExercise.get_stitched(pos, m.cells),
          ),
        {
          ...model,
          editors:
            CodeExercise.put_main_editor(
              ~selection=pos,
              model.editors,
              editor,
            ),
          cells: CodeExercise.put_stitched(pos, model.cells, replay),
        },
      );
    };
    let pos = CodeExercise.Prelude;
    ignore(
      exercise(
        (a, m) =>
          M.Update.update(~settings, ~schedule_action, Editor(pos, a), m),
        (m: M.Model.t) => CodeExercise.get_stitched(pos, m.cells),
        (c, m: M.Model.t) =>
          {
            ...m,
            cells: CodeExercise.put_stitched(pos, m.cells, c),
          },
        M.Model.of_spec(
          ~settings=settings.core,
          ~instructor_mode=false,
          spec,
        ),
      ),
    );
  };

  module M = DerivationExerciseMode;
  let spec =
    DerivationExercise.blank_spec(~title="test", ~module_name="Test");
  {
    let pos = DerivationExercise.Setup;
    let model =
      M.Model.of_spec(~settings=settings.core, ~instructor_mode=false, spec);
    let editor = source.editor.editor;
    check_editable(
      (probe, m) =>
        M.Update.update(
          ~settings,
          ~schedule_action,
          Editor(pos, MainEditor(Perform(Probe(probe)))),
          m,
        ),
      (m: M.Model.t) =>
        (
          m.clear_replay,
          DerivationExercise.main_editor_of_state(~selection=pos, m.editors),
          Option.value_exn(
            DerivationExercise.get_stitched_opt(pos, m.cells),
          ),
        ),
      {
        ...model,
        editors:
          DerivationExercise.put_main_editor(
            ~selection=pos,
            model.editors,
            editor,
          ),
        cells: DerivationExercise.put_stitched(pos, model.cells, replay),
      },
    );
  };
  let pos = DerivationExercise.Prelude;
  ignore(
    exercise(
      (a, m) =>
        M.Update.update(~settings, ~schedule_action, Editor(pos, a), m),
      (m: M.Model.t) =>
        Option.value_exn(DerivationExercise.get_stitched_opt(pos, m.cells)),
      (c, m: M.Model.t) =>
        {
          ...m,
          cells: DerivationExercise.put_stitched(pos, m.cells, c),
        },
      M.Model.of_spec(~settings=settings.core, ~instructor_mode=false, spec),
    ),
  );
};

let validation_replay = () => {
  open Web;
  module M = CodeExerciseMode;
  let spec = code_exercise_spec();
  let model =
    M.Model.of_spec(~settings=CoreSettings.on, ~instructor_mode=false, spec);
  let cell = run("let f = fun x -> x + 1 in test f(2) == 5 end");
  let span = Sample.ref_of_sample(List.hd_exn(samples(cell)));
  let open_at = (~instructor_mode, pos) => {
    let settings = {
      ...Settings.Model.init,
      core: CoreSettings.on,
      instructor_mode,
    };
    let model = {
      ...model,
      cells: CodeExercise.put_stitched(pos, model.cells, cell),
    };
    let updated =
      M.Update.update(
        ~settings,
        ~schedule_action=_ => (),
        Editor(pos, MainEditor(Perform(Probe(ShowSteps(span))))),
        model,
      );
    CodeExercise.get_stitched(pos, updated.model.cells) |> calculate;
  };
  let student = open_at(~instructor_mode=false, YourTestsValidation);
  check(
    bool,
    "student validation hides reference replay",
    true,
    Option.is_none(student.result.probe_steps),
  );
  let instructor = open_at(~instructor_mode=true, YourTestsValidation);
  expect("2 + 1 == 5", instructor |> back |> back);
  let hidden = M.Model.validation_cell(~instructor_mode=false, instructor);
  check(
    bool,
    "student view has no open drawer",
    true,
    Option.is_none(zipper(hidden).refractors.stepping),
  );
  check(
    bool,
    "student view clears instructor replay",
    true,
    Option.is_none(hidden.result.probe_steps),
  );
  check(
    bool,
    "student view omits reference samples",
    true,
    Id.Map.is_empty(hidden.editor.dynamics)
    && Id.Map.is_empty(EvalResult.Model.dynamics(hidden.result)),
  );
  check(
    bool,
    "grading retains the test report",
    true,
    Option.is_some(EvalResult.Model.test_results(hidden.result)),
  );
  expect(
    "2 + 1 == 5",
    open_at(~instructor_mode=false, YourTestsTesting) |> back |> back,
  );
};

let tests = (
  "FailedTestReplay",
  [
    test_case("Long replay falls back to manual steps", `Quick, long_replay),
    test_case("Bound failed-test capture", `Quick, bounded_capture),
    test_case(
      "Protect reference solutions during validation",
      `Quick,
      validation_replay,
    ),
    test_case("Stitched replay lifetime", `Quick, stitched_replay),
    test_case(
      "Replay routing in tutorials and exercises",
      `Quick,
      mode_replay,
    ),
    test_case("Step and undo distinct failed runs", `Quick, replay),
    test_case(
      "Resolve a named function in the drawer",
      `Quick,
      named_function,
    ),
    test_case(
      "Respect ascription and fixpoint visibility",
      `Quick,
      step_visibility,
    ),
    test_case(
      "Keep hinted-test reports and clear replay on edit",
      `Quick,
      edit_to_pass,
    ),
    test_case("Only place a drawer where needed", `Quick, placement),
    test_case("Failure marker and capped run picker", `Quick, failure_marker),
  ],
);
