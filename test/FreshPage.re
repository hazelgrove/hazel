/* Oracle for late answers. Keep the actual source, including its cursor,
   probes and tile identities. Text alone loses the sample targets. Start
   with empty statics, results and evaluation caches, and no undo entries.
   Checking, stitching, dispatch and rendering all run again. */
open Web;
open PlayedWorker;
open Language;

let fresh = (c: CellEditor.Model.t) => {
  let editor = c.editor.editor;
  Haz3lcore.Editor.Model.mk(~root=editor.root, editor.state.zipper)
  |> CellEditor.Model.mk;
};

let editors = (editors: Editors.Model.t): Editors.Model.t => {
  let derivation = (m: DerivationExerciseMode.Model.t) => {
    ...m,
    cells: DerivationExercise.map_stitched((_, c) => fresh(c), m.cells),
  };
  let scratch = (m: ScratchMode.Model.t) => {
    let pad = List.nth_exn(m.scratchpads, m.current);
    let kind: ScratchMode.Scratchpad.kind =
      switch (pad.kind) {
      | Code(c) =>
        Code({
          ...c,
          editor: fresh(c.editor),
        })
      | Drv(m) => Drv(derivation(m))
      };
    {
      ...m,
      scratchpads:
        Util.ListUtil.put_nth(
          m.current,
          {
            ...pad,
            kind,
          },
          m.scratchpads,
        ),
    };
  };
  switch (editors) {
  | Scratch(m) => Scratch(scratch(m))
  | Documentation(m) => Documentation(scratch(m))
  | Exercises(m) =>
    let exercise: ExercisesMode.Model.exercise =
      switch (ExercisesMode.Model.get_current(m)) {
      | Code(c) =>
        Code({
          ...c,
          cells: CodeExercise.map_stitched((_, c) => fresh(c), c.cells),
        })
      | Derivation(m) => Derivation(derivation(m))
      | Theorem(t) =>
        let { prelude, lemmas, theorem }: TheoremExerciseMode.Model.cells =
          t.cells;
        Theorem({
          ...t,
          cells: {
            prelude: fresh(prelude),
            lemmas: fresh(lemmas),
            theorem: fresh(theorem),
          },
        });
      };
    Exercises({
      ...m,
      exercises: Util.ListUtil.put_nth(m.current, exercise, m.exercises),
    });
  | Tutorial(m) =>
    let tutorial = TutorialsMode.Model.get_current(m);
    let { user_impl, hidden_tests }: Tutorial.stitched(CellEditor.Model.t) =
      tutorial.cells;
    Tutorial(
      TutorialsMode.Model.put_current(
        m,
        {
          ...tutorial,
          cells: {
            user_impl: fresh(user_impl),
            hidden_tests: fresh(hidden_tests),
          },
        },
      ),
    );
  | Config(m) =>
    let (ty, c) = ConfigurationMode.Model.get_current_config(m);
    Config({
      ...m,
      configs: Util.ListUtil.put_nth(m.current, (ty, fresh(c)), m.configs),
    });
  };
};

let printed = (m: EvalResult.Model.t) =>
  switch (m.display) {
  | Evaluation(Calculated(Some((value, ed)))) => (
      value,
      Haz3lcore.Printer.of_zipper(~holes="?", ed.editor.state.zipper),
    )
  | _ => failwith("no displayed value")
  };

let run = (m: EvalResult.Model.t, value): SameResults.run => {
  let { test_map, _ }: TestResults.t =
    EvalResult.Model.test_results(m) |> Option.value_exn;
  {
    result: value,
    tests:
      List.map(
        test_map,
        ~f=((id, reports)) => {
          let key = Util.Id.to_string(id);
          (
            SameResults.{
              key,
              name: () => key,
            },
            reports,
          );
        },
      ),
  };
};

let check_cell =
    (
      ~dynamics,
      (key, expected: CellEditor.Model.t),
      (name, actual: CellEditor.Model.t),
    ) => {
  if (!String.equal(key, name)) {
    failwith("different cells on the fresh page");
  };
  let fail = message => failwith("cell " ++ key ++ " " ++ message);
  let a = expected.result;
  let b = actual.result;
  if (!
        Sample.equal_targets(
          expected.editor.statics.targets,
          actual.editor.statics.targets,
        )) {
    fail("different sample targets");
  };
  if (!dynamics) {
    if (!Util.Id.Map.is_empty(EvalResult.Model.pending_eval_ids(b))) {
      fail("active worklist while evaluation is off");
    };
    if (Option.is_some(EvalResult.Model.probe_results(b))
        || Option.is_some(EvalResult.Model.test_results(b))) {
      fail("samples or tests while evaluation is off");
    };
  } else {
    switch (Util.Calc.get_value(a.result), Util.Calc.get_value(b.result)) {
    | (
        ResultOk({ result, state }),
        ResultOk({ result: other, state: current }),
      ) =>
      let same = Test_Evaluator_Incremental.same_value;
      switch (
        SameResults.difference(
          ~same,
          ~scratch=run(a, result),
          run(b, other),
        )
      ) {
      | Some({ what, detail }) => fail(what ++ " " ++ detail)
      | None => ()
      };
      let theorem_sites = state =>
        EvaluatorState.get_theorems(state)
        |> List.map(~f=((id, name, _, _)) => (id, name));
      if (!Poly.equal(theorem_sites(state), theorem_sites(current))) {
        fail("different theorem sites");
      };
      let (value, text) = printed(a);
      let (shown, rendered) = printed(b);
      if (!same(value, shown) || !String.equal(text, rendered)) {
        let (expected, shown) = SameResults.excerpts(text, rendered);
        fail("expected " ++ expected ++ ", shown " ++ shown);
      };
      let probes = r => EvalResult.Model.probe_results(r) |> Option.value_exn;
      Test_Evaluator_Prelude.check_same_samples(
        key,
        Test_Evaluator_Prelude.written_ids(actual.editor.statics.term),
        probes(a),
        probes(b),
      );
    | (ResultFail(expected), ResultFail(actual))
        when Poly.equal(expected, actual) =>
      ()
    | (_, ResultPending(_)) => fail("still running")
    | _ => fail("different outcomes on a fresh page")
    };
  };
};

/* The page must have drained before consulting the oracle. Giving a lost
   request a second chance here would mask a stuck Running state. */
let compare = (~errors, page) => {
  let current = history(page).current;
  let fresh: page = {
    ...page,
    scheduled: Queue.create(),
    model: {
      model: {
        ...page.model.model,
        current: {
          current: {
            ...current,
            editors: editors(current.editors),
          },
          undo_stack: [],
          redo_stack: [],
        },
      },
    },
  };
  refresh(fresh);
  let rec deliver = n =>
    if (Option.is_some(fresh.request^)) {
      if (n == 0) {
        failwith("fresh page keeps requesting the same result");
      };
      complete(~errors, fresh);
      settle(fresh);
      deliver(n - 1);
    };
  deliver(10);
  Test_EditSequence.view_page(history(fresh));
  List.iter2_exn(
    cells(fresh),
    cells(page),
    ~f=check_cell(~dynamics=current.globals.settings.core.dynamics),
  );
};
