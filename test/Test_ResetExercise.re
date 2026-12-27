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

/* An editor standing in for a user's edits. */
let edited_editor = (): Haz3lcore.Editor.t =>
  Haz3lcore.Editor.Model.mk(
    Haz3lcore.Parser.to_zipper(~root=Exp, "\"edited\"") |> Option.value_exn,
    ~root=Exp,
  );

/* Overwrite the Setup editor, standing in for a user's edits. */
let edit_setup = (eds: DerivationExercise.eds): DerivationExercise.eds => {
  ...eds,
  setup: edited_editor(),
};

let code_text_of_editors = (eds: CodeExercise.eds): string =>
  CodeExercise.map(
    eds,
    (ed: Haz3lcore.Editor.t) => text_of_zipper(ed.state.zipper),
    (ed: Haz3lcore.Editor.t) => text_of_zipper(ed.state.zipper),
  )
  |> CodeExercise.sexp_of_p(String.sexp_of_t)
  |> Sexplib.Sexp.to_string;

/* Every editor's text in the exercise, as one string. */
let exercise_text = (e: ExercisesMode.Model.exercise): string =>
  switch (e) {
  | Code(ex) => code_text_of_editors(ex.editors)
  | Derivation(ex) => drv_text_of_editors(ex.editors)
  | Theorem(ex) =>
    [ex.cells.prelude, ex.cells.lemmas, ex.cells.theorem]
    |> List.map(~f=(cell: CellEditor.Model.t) =>
         text_of_zipper(cell.editor.editor.state.zipper)
       )
    |> String.concat(~sep="\n---\n")
  };

/* Change one editor of the exercise, standing in for a user's edits. */
let edit_exercise =
    (e: ExercisesMode.Model.exercise): ExercisesMode.Model.exercise =>
  switch (e) {
  | Code(ex) =>
    Code({
      ...ex,
      editors: {
        ...ex.editors,
        your_impl: edited_editor(),
      },
    })
  | Derivation(ex) =>
    Derivation({
      ...ex,
      editors: edit_setup(ex.editors),
    })
  | Theorem(ex) =>
    Theorem({
      ...ex,
      cells: {
        ...ex.cells,
        lemmas: CellEditor.Model.mk(edited_editor()),
      },
    })
  };

/* Edit the current exercise, reset it, and check it matches a fresh one.
   Run for every registered exercise, so each kind in ExerciseSettings goes
   through the top-level ResetExercise. */
let exercises_reset_test = (current: int) => {
  let globals = Globals.Model.init();
  let fresh =
    List.map(ExerciseSettings.exercises, ~f=spec =>
      ExercisesMode.Model.exercise_of_spec(
        ~settings=globals.settings.core,
        ~instructor_mode=globals.settings.instructor_mode,
        spec,
      )
    );
  let text_of = (m: ExercisesMode.Model.t) =>
    exercise_text(ExercisesMode.Model.get_current(m));
  let initial: ExercisesMode.Model.t = {
    current,
    exercises: fresh,
  };
  let edited: ExercisesMode.Model.t = {
    current,
    exercises:
      ListUtil.put_nth(
        current,
        edit_exercise(List.nth_exn(fresh, current)),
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
    "reset restores the exercise",
    text_of(initial),
    text_of(reset),
  );
};

let kind_name = (spec: Exercise.t): string =>
  switch (spec) {
  | Code(_) => "code"
  | Derivation(_) => "derivation"
  | Theorem(_) => "theorem"
  };

/* Reset can make new editors from exactly the same saved zippers.
   A stitched item carries its editor, including that editor's syntax. */
let stitch_reset = () => {
  let (_, spec) = List.hd_exn(Init.documentation_drv_slides);
  let make = () =>
    DerivationExercise.mapi(spec, pos =>
      Haz3lcore.Editor.Model.mk(~root=DerivationExercise.root_of_pos(pos))
    );
  ignore(DerivationExercise.stitch_term(make()));
  let reset = make();
  let cells = DerivationExercise.stitch_term(reset);
  check(
    bool,
    "reset cell carries the new editor",
    true,
    phys_equal(cells.prelude.editor, reset.prelude),
  );
};

let doc_drv_reset_test = () => {
  /* Another test in this process may have stored slides of its own. */
  HazelDB.kv_clear();
  let globals = Globals.Model.init();
  let (name, spec) = List.hd_exn(Init.documentation_drv_slides);
  /* the stored slides of earlier tests would replace the registered one */
  let saved = HazelDB.cache^;
  HazelDB.cache := Util.Maps.StringMap.empty;
  let slides =
    Exn.protect(
      ~finally=() => HazelDB.cache := saved,
      ~f=
        () =>
          ScratchMode.Persist.load_all(
            "doc",
            ~settings=globals.settings.core,
            ~default_names=[name],
            ~default_current=0,
          ),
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

/* #3559 made Measured.t.chunk_of_id lazy; Memo.general's polymorphic
   comparison on DerivationExercise.stitch_term must not compare Editor.t
   structurally across derivation exercises. */
let stitch_multiple_derivations_test = () => {
  let specs =
    List.filter_map(ExerciseSettings.exercises, ~f=spec =>
      switch (spec) {
      | Exercise.Derivation(s) => Some(s)
      | Code(_)
      | Theorem(_) => None
      }
    )
    @ List.map(Init.documentation_drv_slides, ~f=snd);
  let mk = spec =>
    DerivationExercise.mapi(spec, pos =>
      Haz3lcore.Editor.Model.mk(~root=DerivationExercise.root_of_pos(pos))
    );
  List.iter(
    specs,
    ~f=spec => {
      let eds1 = mk(spec);
      let fresh_measured = (ed: Haz3lcore.Editor.t) => {
        let measured =
          Haz3lcore.Measured.Incr.of_segment(
            ~root=ed.root,
            ~cache=Haz3lcore.Measured.Incr.mk_cache(),
            ed.syntax.segment,
            ed.syntax.shape_map,
            ed.syntax.refractor_rows,
          );
        {
          ...ed,
          syntax: {
            ...ed.syntax,
            measured,
          },
        };
      };
      let eds2 =
        DerivationExercise.mapi(eds1, (_, ed) => fresh_measured(ed));
      let first = DerivationExercise.stitch_term(eds1);
      let second = DerivationExercise.stitch_term(eds1);
      check(
        bool,
        "memo hit on same editors",
        true,
        phys_equal(first, second),
      );
      ignore(DerivationExercise.stitch_term(eds2));
    },
  );
};

let tests = (
  "ResetExercise",
  [
    test_case(
      "Derivation: stitching multiple exercises with unforced measurements",
      `Quick,
      stitch_multiple_derivations_test,
    ),
    test_case(
      "Exercises: the registered exercises cover every kind",
      `Quick,
      () => {
        let kinds = List.map(ExerciseSettings.exercises, ~f=kind_name);
        check(
          bool,
          "has a code exercise",
          true,
          List.mem(kinds, "code", ~equal=String.equal),
        );
        check(
          bool,
          "has a derivation exercise",
          true,
          List.mem(kinds, "derivation", ~equal=String.equal),
        );
        check(
          bool,
          "has a theorem exercise",
          true,
          List.mem(kinds, "theorem", ~equal=String.equal),
        );
      },
    ),
  ]
  @ List.mapi(ExerciseSettings.exercises, ~f=(i, spec) =>
      test_case(
        Printf.sprintf(
          "Exercises: reset exercise %d (%s)",
          i,
          kind_name(spec),
        ),
        `Quick,
        () =>
        exercises_reset_test(i)
      )
    )
  @ [
    test_case("stitching after a reset", `Quick, stitch_reset),
    test_case("Documentation: reset a derivation slide", `Quick, () =>
      doc_drv_reset_test()
    ),
  ],
);
