open Alcotest;
open Web;
open Util;

/* Regression tests for #3026: File › Reset must restore the current item to
   its initial state for every exercise kind and slide kind. */

let text_of_zipper = (z: Haz3lcore.Zipper.t): string =>
  z
  |> Haz3lcore.Zipper.zip
  |> Haz3lcore.Printer.of_segment(~holes="?", ~refractors=[]);

/* Every editor's text, in the shape of the derivation, as one string. The
   id is left out: blank specs get a fresh one each time. */
let drv_text = (p: DerivationExercise.p(string)): string =>
  {
    ...p,
    id: Id.invalid,
  }
  |> DerivationExercise.sexp_of_p(String.sexp_of_t)
  |> Sexplib.Sexp.to_string;

let drv_text_of_editors = (eds: DerivationExercise.eds): string =>
  DerivationExercise.map(eds, (ed: Haz3lcore.Editor.t) =>
    text_of_zipper(ed.state.zipper)
  )
  |> drv_text;

let drv_text_of_spec = (spec: DerivationExercise.spec): string =>
  DerivationExercise.map(spec, text_of_zipper) |> drv_text;

/* Overwrite the Setup editor, standing in for a user's edits. */
let edit_setup = (eds: DerivationExercise.eds): DerivationExercise.eds => {
  ...eds,
  setup:
    Haz3lcore.Editor.Model.mk(
      Haz3lcore.Parser.to_zipper(~root=Exp, "\"edited\"") |> Option.value_exn,
      ~root=Exp,
    ),
};

let exercises_reset_test = () => {
  let globals = Globals.Model.init();
  let mk = spec =>
    ExercisesMode.Model.exercise_of_spec(
      ~settings=globals.settings.core,
      ~instructor_mode=globals.settings.instructor_mode,
      spec,
    );
  let (current, _) =
    ListUtil.findi_opt(
      (spec: Exercise.t) =>
        switch (spec) {
        | Derivation(_) => true
        | Code(_)
        | Theorem(_) => false
        },
      ExerciseSettings.exercises,
    )
    |> Option.value_exn;
  let fresh = List.map(~f=mk, ExerciseSettings.exercises);
  let text_of = (m: ExercisesMode.Model.t) =>
    switch (ExercisesMode.Model.get_current(m)) {
    | Derivation(ex) => drv_text_of_editors(ex.editors)
    | Code(_)
    | Theorem(_) => fail("expected the current exercise to be a derivation")
    };
  let initial: ExercisesMode.Model.t = {
    current,
    exercises: fresh,
  };
  let edited: ExercisesMode.Model.t = {
    current,
    exercises:
      ListUtil.put_nth(
        current,
        switch (List.nth_exn(fresh, current)) {
        | Derivation(ex) =>
          ExercisesMode.Model.Derivation({
            ...ex,
            editors: edit_setup(ex.editors),
          })
        | (Code(_) | Theorem(_)) as other => other
        },
        fresh,
      ),
  };
  check(
    bool,
    "the edit changed the exercise",
    false,
    String.equal(text_of(initial), text_of(edited)),
  );
  let reset =
    ExercisesMode.Update.update(
      ~globals,
      ~schedule_action=_ => (),
      ResetExercise,
      edited,
    ).
      model;
  check(
    string,
    "reset restores the derivation exercise",
    text_of(initial),
    text_of(reset),
  );
};

let doc_drv_reset_test = () => {
  let globals = Globals.Model.init();
  let (name, spec) = List.hd_exn(Init.documentation_drv_slides);
  let slides =
    ScratchMode.Persist.load_all(
      "doc",
      ~settings=globals.settings.core,
      ~default_names=[name],
      ~default_current=0,
    );
  let text_of = (m: ScratchMode.Model.t) =>
    switch (List.nth_exn(m.scratchpads, m.current).kind) {
    | Drv(ex) => drv_text_of_editors(ex.editors)
    | Code(_) => fail("expected the current slide to be a derivation")
    };
  let edited: ScratchMode.Model.t = {
    ...slides,
    scratchpads:
      List.map(slides.scratchpads, ~f=(sp: ScratchMode.Scratchpad.t) =>
        switch (sp.kind) {
        | Drv(ex) => {
            ...sp,
            kind:
              Drv({
                ...ex,
                editors: edit_setup(ex.editors),
              }),
          }
        | Code(_) => sp
        }
      ),
  };
  let reset = (~is_documentation) =>
    ScratchMode.Update.update(
      ~schedule_action=_ => (),
      ~settings=globals.settings,
      ~is_documentation,
      ResetCurrent,
      edited,
    ).
      model;
  check(
    string,
    "Documentation reset restores the registered slide",
    drv_text_of_spec(spec),
    text_of(reset(~is_documentation=true)),
  );
  check(
    string,
    "Scratch reset still blanks the slide",
    drv_text_of_spec(
      DerivationExercise.blank_spec(~title=name, ~module_name=name),
    ),
    text_of(reset(~is_documentation=false)),
  );
};

let tests = (
  "ResetExercise",
  [
    test_case("Exercises: reset a derivation exercise", `Quick, () =>
      exercises_reset_test()
    ),
    test_case("Documentation: reset a derivation slide", `Quick, () =>
      doc_drv_reset_test()
    ),
  ],
);
