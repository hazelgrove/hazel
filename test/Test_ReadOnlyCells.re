open Alcotest;
open Haz3lcore;
open Web;

/* Read-only cells (e.g. a student's view of an exercise Prelude) must
   navigate with the statics their cell has calculated, so that
   statics-driven moves like go-to-definition work in them (#3033). */

let settings = Settings.Model.init;

/* An editor on [code], with the caret at its end. */
let editor_at_end = (code: string): Editor.t =>
  switch (Parser.to_zipper(code, ~root=Exp)) {
  | Some(z) =>
    let editor = Editor.Model.mk(z, ~root=Exp);
    switch (
      Editor.Update.update(
        ~settings=settings.core,
        Move(End),
        CachedStatics.empty,
        Language.Dynamics.Map.empty,
        editor,
      )
    ) {
    | Ok(editor) => editor
    | Error(_) => failwith("could not move to end of fixture")
    };
  | None => failwith("failed to parse fixture")
  };

/* `let a = 1 in a`, with the caret on the use of `a`. */
let prelude: Editor.t = editor_at_end("let a = 1 in a");

/* The cell as a calculation would leave it: its statics computed. */
let calculated_cell = (editor: Editor.t): CellEditor.Model.t => {
  let cell = CellEditor.Model.mk(editor);
  {
    ...cell,
    editor: {
      ...cell.editor,
      statics:
        CachedStatics.init(
          ~settings=settings.core,
          ~is_dynamic_term=false,
          ~stitch=Fun.id,
          ~root=Exp,
          editor.state.zipper,
        ),
    },
  };
};

let prelude_cell: CellEditor.Model.t = calculated_cell(prelude);

let go_to_definition: CellEditor.Update.t =
  MainEditor(Perform(Move(Goal(BindingSiteOfIndicatedVar))));

/* The caret starts at the top level, after the use of `a`;
   go-to-definition moves it into the `let`, onto the binding of `a`. */
let check_jumped = (editor: Editor.t) =>
  check(
    bool,
    "caret moved into the let",
    false,
    List.is_empty(editor.state.zipper.relatives.ancestors),
  );

let insert_x: CellEditor.Update.t = MainEditor(Perform(Insert("x")));

/* An edit in a read-only cell is ignored. */
let check_unedited = (~original=prelude, editor: Editor.t) =>
  check(
    string,
    "read-only cell left unedited",
    Editor.Model.to_string(original),
    Editor.Model.to_string(editor),
  );

/* A student's code exercise, with the fixture as its prelude. */
let code_exercise = (~prelude=prelude, ()) => {
  let spec =
    CodeExercise.blank_spec(
      ~title="test",
      ~module_name="test",
      ~point_distribution={
        test_validation: 1,
        mutation_testing: 1,
        impl_grading: 1,
      },
      ~required_tests=0,
      ~provided_tests=0,
      ~num_wrong_impls=0,
    );
  let model =
    CodeExerciseMode.Model.of_spec(~settings, ~instructor_mode=false, spec);
  {
    ...model,
    editors: {
      ...model.editors,
      prelude,
    },
    cells: {
      ...model.cells,
      prelude: calculated_cell(prelude),
    },
  };
};

let update_code_exercise = (~prelude=?, pos, action) =>
  CodeExerciseMode.Update.update(
    ~settings,
    ~schedule_action=_ => (),
    Editor(pos, action),
    code_exercise(~prelude?, ()),
  ).
    model;

/* A student's derivation exercise, with the fixture as both its (read-only)
   prelude and its (editable) setup. */
let derivation_exercise = () => {
  let spec =
    DerivationExercise.blank_spec(~title="test", ~module_name="test");
  let model =
    DerivationExerciseMode.Model.of_spec(
      ~settings,
      ~instructor_mode=false,
      spec,
    );
  {
    ...model,
    editors: {
      ...model.editors,
      prelude,
      setup: prelude,
    },
    cells: {
      ...model.cells,
      prelude: prelude_cell,
      setup: prelude_cell,
    },
  };
};

let update_derivation_exercise = (pos, action) =>
  DerivationExerciseMode.Update.update(
    ~settings,
    ~schedule_action=_ => (),
    Editor(pos, action),
    derivation_exercise(),
  ).
    model;

/* A student's theorem exercise, with the fixture as both its (read-only)
   prelude and its (read-only) theorem. */
let theorem_exercise_cells = (action: TheoremExerciseMode.Update.t) => {
  let model =
    TheoremExerciseMode.Model.of_spec(
      TheoremExercise.blank_spec(~title="test", ~module_name="test"),
    );
  let model = {
    ...model,
    cells: {
      ...model.cells,
      prelude: prelude_cell,
      theorem: prelude_cell,
    },
  };
  TheoremExerciseMode.Update.update(~settings, action, model).model.cells;
};

let check_evaluation_display = (cell: CellEditor.Model.t) =>
  check(
    bool,
    "display remained Evaluation",
    true,
    switch (cell.result.display) {
    | Evaluation(_) => true
    | Stepper(_) => false
    },
  );

let tests = (
  "ReadOnlyCells",
  [
    test_case(
      "go-to-definition in a student's code exercise prelude", `Quick, () =>
      check_jumped(
        update_code_exercise(Prelude, go_to_definition).editors.prelude,
      )
    ),
    test_case(
      "edit in a student's code exercise prelude is ignored", `Quick, () =>
      check_unedited(update_code_exercise(Prelude, insert_x).editors.prelude)
    ),
    test_case(
      "Tab goes to the next problem in a student's code exercise prelude",
      `Quick,
      () => {
        let ill_typed = editor_at_end("let a = true + 1 in a");
        let editor =
          update_code_exercise(~prelude=ill_typed, Prelude, MainEditor(TAB)).
            editors.
            prelude;
        check_jumped(editor);
        check_unedited(~original=ill_typed, editor);
      },
    ),
    test_case(
      "go-to-definition in a student's derivation exercise prelude", `Quick, () =>
      check_jumped(
        update_derivation_exercise(Prelude, go_to_definition).editors.prelude,
      )
    ),
    test_case(
      "go-to-definition in a student's derivation exercise setup", `Quick, () =>
      check_jumped(
        update_derivation_exercise(Setup, go_to_definition).editors.setup,
      )
    ),
    test_case(
      "edit in a student's derivation exercise prelude is ignored", `Quick, () =>
      check_unedited(
        update_derivation_exercise(Prelude, insert_x).editors.prelude,
      )
    ),
    test_case(
      "go-to-definition in a student's theorem exercise prelude", `Quick, () =>
      check_jumped(
        theorem_exercise_cells(Prelude(go_to_definition)).prelude.editor.
          editor,
      )
    ),
    test_case(
      "edit in a student's theorem exercise prelude is ignored", `Quick, () =>
      check_unedited(
        theorem_exercise_cells(Prelude(insert_x)).prelude.editor.editor,
      )
    ),
    test_case(
      "go-to-definition in a student's theorem exercise theorem", `Quick, () =>
      check_jumped(
        theorem_exercise_cells(Theorem(go_to_definition)).theorem.editor.
          editor,
      )
    ),
    test_case(
      "edit in a student's theorem exercise theorem is ignored", `Quick, () =>
      check_unedited(
        theorem_exercise_cells(Theorem(insert_x)).theorem.editor.editor,
      )
    ),
    test_case(
      "eval result reaches a student's theorem exercise prelude",
      `Quick,
      () => {
        let cells =
          theorem_exercise_cells(
            Prelude(ResultAction(UpdateResult(ResultFail(Timeout)))),
          );
        let show_result =
          Util.Calc.show(
            Language.ProgramResult.pp(Language.ProgramResult.pp_inner),
          );
        check(
          string,
          "prelude received eval result",
          show_result(Util.Calc.NewValue(ResultFail(Timeout))),
          show_result(cells.prelude.result.result),
        );
      },
    ),
    test_case(
      "non-readonly result action in a student's theorem exercise prelude is ignored",
      `Quick,
      () => {
        let cells =
          theorem_exercise_cells(Prelude(ResultAction(ToggleStepper)));
        check_evaluation_display(cells.prelude);
      },
    ),
    test_case(
      "non-readonly result action in a student's theorem exercise theorem is ignored",
      `Quick,
      () =>
      check_evaluation_display(
        theorem_exercise_cells(Theorem(ResultAction(ToggleStepper))).
          theorem,
      )
    ),
    /* The blank theorem has nothing to prove, so a proof action that gets as
       far as the theorems is rejected there. */
    test_case(
      "proof action reaches a student's theorem exercise theorem", `Quick, () =>
      check_raises("reached the theorems", Updated.InvalidAction, () =>
        ignore(
          theorem_exercise_cells(
            Theorem(
              ResultAction(TheoremsAction(TheoremUpdate(0, RemoveStep))),
            ),
          ),
        )
      )
    ),
    test_case(
      "non-readonly result action in a student's code exercise prelude is ignored",
      `Quick,
      () =>
      check_evaluation_display(
        update_code_exercise(Prelude, ResultAction(ToggleStepper)).cells.
          prelude,
      )
    ),
  ],
);
