open Alcotest;
open Haz3lcore;
open Web;

/* Read-only cells (e.g. a student's view of an exercise Prelude) must
   navigate with the statics their cell has calculated, so that
   statics-driven moves like go-to-definition work in them (#3033). */

let settings = Settings.Model.init;

/* `let a = 1 in a`, with the caret on the use of `a`. */
let prelude: Editor.t =
  switch (Parser.to_zipper("let a = 1 in a", ~root=Exp)) {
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

/* The prelude cell as a calculation would leave it: its statics computed. */
let prelude_cell: CellEditor.Model.t = {
  let cell = CellEditor.Model.mk(prelude);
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
          prelude.state.zipper,
        ),
    },
  };
};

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

let code_exercise_prelude = () => {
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
  let model = {
    ...model,
    editors: {
      ...model.editors,
      prelude,
    },
    cells: {
      ...model.cells,
      prelude: prelude_cell,
    },
  };
  let updated =
    CodeExerciseMode.Update.update(
      ~settings,
      ~schedule_action=_ => (),
      Editor(Prelude, go_to_definition),
      model,
    );
  check_jumped(updated.model.editors.prelude);
};

let derivation_exercise_prelude = () => {
  let spec =
    DerivationExercise.blank_spec(~title="test", ~module_name="test");
  let model =
    DerivationExerciseMode.Model.of_spec(
      ~settings,
      ~instructor_mode=false,
      spec,
    );
  let model = {
    ...model,
    editors: {
      ...model.editors,
      prelude,
    },
    cells: {
      ...model.cells,
      prelude: prelude_cell,
    },
  };
  let updated =
    DerivationExerciseMode.Update.update(
      ~settings,
      ~schedule_action=_ => (),
      Editor(Prelude, go_to_definition),
      model,
    );
  check_jumped(updated.model.editors.prelude);
};

let tests = (
  "ReadOnlyCells",
  [
    test_case(
      "go-to-definition in a student's code exercise prelude",
      `Quick,
      code_exercise_prelude,
    ),
    test_case(
      "go-to-definition in a student's derivation exercise prelude",
      `Quick,
      derivation_exercise_prelude,
    ),
  ],
);
