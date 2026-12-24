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

/* The context menu of a cell in [mode], one string per row: its label, or
   "---" for a separator. */
let menu =
    (~mode: CellEditor.Update.mode, cell: CellEditor.Model.t)
    : list(Util.Menu.item(ContextMenu.command)) =>
  ContextMenu.get_all_items(
    ~takes=CellEditor.Update.menu_takes(mode),
    ~info_map=cell.editor.statics.info_map,
    ~elaborated=cell.editor.statics.elaborated,
    cell.editor.editor.state.zipper,
  );

let rows = (~mode, cell) =>
  menu(~mode, cell)
  |> List.map(~f=(item: Util.Menu.item(ContextMenu.command)) =>
       switch (item) {
       | Action({ label, _ }) => label
       | Submenu({ label, _ }) => label
       | Divider => "---"
       }
     );

let read_only_rows = ["Goto definition", "Select term", "---", "Copy"];

let check_rows = (name, expected, actual) =>
  check(list(string), name, expected, actual);

/* A derivation exercise whose goal (the conclusion of its last tree) is the
   fixture, with the caret at the end. */
let with_goal = (~instructor_mode) => {
  let model =
    DerivationExerciseMode.Model.of_spec(
      ~settings,
      ~instructor_mode,
      DerivationExercise.blank_spec(~title="test", ~module_name="test"),
    );
  let goal: DerivationExercise.pos =
    Trees(List.length(model.editors.trees) - 1, Value);
  let model = {
    ...model,
    editors:
      DerivationExercise.put_main_editor(
        ~selection=goal,
        model.editors,
        prelude,
      ),
    cells: DerivationExercise.put_stitched(goal, model.cells, prelude_cell),
  };
  (goal, model);
};

let goal_rows = (~instructor_mode) => {
  let (goal, model) = with_goal(~instructor_mode);
  rows(
    ~mode=
      DerivationExerciseMode.Update.cell_mode(
        ~instructor_mode,
        ~scratch_mode=false,
        goal,
        model,
      ),
    Option.value_exn(DerivationExercise.get_stitched_opt(goal, model.cells)),
  );
};

/* The instructor's menu is the unrestricted one. */
let check_whole_menu = actual => {
  check_rows("the whole menu", rows(~mode=Editable, prelude_cell), actual);
  List.iter(
    ~f=
      label =>
        check(
          bool,
          label,
          true,
          List.mem(actual, label, ~equal=String.equal),
        ),
    ["Goto definition", "Select term", "Cut", "Copy", "Paste"],
  );
};

/* A student's code exercise prelude, and its cell, after [actions]. */
let after = (model: CodeExerciseMode.Model.t, actions) =>
  List.fold(actions, ~init=model, ~f=(model, action) =>
    CodeExerciseMode.Update.update(
      ~settings,
      ~schedule_action=_ => (),
      Editor(Prelude, MainEditor(action)),
      model,
    ).
      model
  );

let student_prelude_mode =
  CodeExerciseMode.Update.cell_mode(~instructor_mode=false, Prelude);

/* The caret on a name, on a hole, and a selection, in one program. */
let caret_places: list((string, list(CodeEditable.Update.t))) = [
  ("name", []),
  /* a click just before the `?` */
  (
    "hole",
    [
      Perform(
        Move(
          Point(
            {
              row: 0,
              col: 8,
            },
            None,
          ),
        ),
      ),
    ],
  ),
  ("selection", [Perform(Select(All))]),
];

let test_entries_leave_text = () => {
  let original = editor_at_end("let a = ? in a");
  List.iter(
    ~f=
      ((place, actions)) => {
        let model = after(code_exercise(~prelude=original, ()), actions);
        let entries =
          List.filter_map(
            ~f=
              (item: Util.Menu.item(ContextMenu.command)) =>
                switch (item) {
                /* a grayed row cannot be run */
                | Action({ enabled: false, _ }) => None
                | Action({ label, action: Perform(a), _ }) =>
                  Some((label, a))
                | Action({ label, action: PasteFromClipboard, _ }) =>
                  fail(label ++ " is offered")
                | Submenu({ label, _ }) => fail(label ++ " is offered")
                | Divider => None
                },
            menu(~mode=student_prelude_mode, model.cells.prelude),
          );
        /* the place is what it says: only a name has a definition to go to,
           and only a selection can be copied */
        let has = label =>
          List.exists(entries, ~f=((l, _)) => String.equal(l, label));
        check(bool, place ++ ": Select term", true, has("Select term"));
        if (!String.equal(place, "selection")) {
          check(
            bool,
            place ++ ": Goto definition",
            String.equal(place, "name"),
            has("Goto definition"),
          );
        };
        check(
          bool,
          place ++ ": Copy",
          String.equal(place, "selection"),
          has("Copy"),
        );
        List.iter(
          ~f=
            ((label, action)) => {
              let name = place ++ ", " ++ label;
              /* An entry may refuse (Select term does, with everything
                 selected, in any cell), which changes nothing either. */
              let unless_refused = (run, ~otherwise) =>
                try(run()) {
                | Action.Failure.Exception(Cant_select) => otherwise
                };
              /* Through the read-only cell, as the menu dispatches it... */
              let through_cell =
                unless_refused(~otherwise=model, () =>
                  after(model, [Perform(action)])
                );
              check_unedited(~original, through_cell.editors.prelude);
              /* ...and by an editor that takes every action, which shows that
                 the entry itself edits nothing. */
              let unrestricted =
                unless_refused(~otherwise=model.cells.prelude.editor, () =>
                  CodeEditable.Update.update(
                    ~settings,
                    Perform(action),
                    model.cells.prelude.editor,
                  ).
                    model
                );
              check(
                string,
                name,
                Editor.Model.to_string(original),
                Editor.Model.to_string(unrestricted.editor),
              );
            },
          entries,
        );
      },
    caret_places,
  );
};

/* A key press on a PC. */
let key = (~shift=false, ~ctrl=false, name): Util.Key.t => {
  key: D(name),
  code: name,
  sys: PC,
  shift: shift ? Down : Up,
  meta: Up,
  ctrl: ctrl ? Down : Up,
  alt: Up,
};

let press = (model: CodeExerciseMode.Model.t, k) =>
  after(
    model,
    Option.to_list(
      CodeEditable.Selection.handle_key_event(
        ~selection=(),
        model.cells.prelude.editor,
        k,
      ),
    ),
  );

/* The keys the open menu takes; returns the command Enter runs after [downs]
   presses of ArrowDown. */
let enter_after = (model: CodeExerciseMode.Model.t, downs) => {
  let ran = ref(None);
  let cell = model.cells.prelude;
  let listener = (model: CodeExerciseMode.Model.t, state, name) =>
    ignore(
      ContextMenu.WithContext.handle_listener_key(
        ~takes=CellEditor.Update.menu_takes(student_prelude_mode),
        ~info_map=model.cells.prelude.editor.statics.info_map,
        ~elaborated=model.cells.prelude.editor.statics.elaborated,
        ~zipper=model.cells.prelude.editor.editor.state.zipper,
        ~dispatch_menu=
          a => {
            ran := Some(`Menu(a));
            Virtual_dom.Vdom.Effect.Ignore;
          },
        ~dispatch_action=
          c => {
            ran := Some(`Command(c));
            Virtual_dom.Vdom.Effect.Ignore;
          },
        state,
        name,
      ),
    );
  let state =
    List.fold(
      List.init(downs, ~f=Fun.id),
      ~init=cell.editor.context_menu,
      ~f=(state, _) => {
        listener(model, state, "ArrowDown");
        switch (ran^) {
        | Some(`Menu(a)) => Util.Menu.update(a, state)
        | _ => fail("ArrowDown did not move in the menu")
        };
      },
    );
  listener(model, state, "Enter");
  switch (ran^) {
  | Some(`Command(ContextMenu.Perform(a))) => a
  | _ => fail("Enter ran no entry")
  };
};

let test_keyboard_opens_menu = () =>
  List.iter(
    ~f=
      k => {
        let closed = code_exercise();
        let opened = press(closed, k);
        check(
          bool,
          "menu open",
          true,
          Util.Menu.is_open(opened.cells.prelude.editor.context_menu),
        );
        let expected: list(Action.t) = [
          Move(Goal(BindingSiteOfIndicatedVar)),
          Select(Term(Current)),
          /* Copy is grayed without a selection, so the arrows stop before it */
          Select(Term(Current)),
        ];
        List.iteri(
          ~f=
            (downs, action) =>
              check(
                string,
                "entry under the arrows",
                Action.show(action),
                Action.show(enter_after(opened, downs)),
              ),
          expected,
        );
        let done_ = after(opened, [Perform(enter_after(opened, 0))]);
        check_jumped(done_.editors.prelude);
        check(
          bool,
          "menu closed",
          false,
          Util.Menu.is_open(done_.cells.prelude.editor.context_menu),
        );
        let escaped = after(opened, [ContextMenu(Util.Menu.Close)]);
        check(
          bool,
          "menu closed by Close",
          false,
          Util.Menu.is_open(escaped.cells.prelude.editor.context_menu),
        );
      },
    [key(~ctrl=true, "."), key(~shift=true, "F10")],
  );

/* The worker's answers, which carry the number of their request, reach a cell
   whatever it takes from the user; what the user does is refused in an answer's
   wrapping too. */
let test_answers = () => {
  let asked = prelude_cell.result.asked;
  let after = (~mode, action) =>
    CellEditor.Update.update(
      ~settings,
      ~mode,
      ResultAction(action),
      prelude_cell,
    ).
      model;
  let failed = (cell: CellEditor.Model.t) =>
    switch (Util.Calc.get_value(cell.result.result)) {
    | ResultFail(Timeout) => true
    | ResultFail(_)
    | ResultOk(_)
    | ResultPending(_) => false
    };
  let timeout: EvalResult.Update.t = UpdateResult(ResultFail(Timeout));
  List.iter(
    ~f=
      ((name, mode: CellEditor.Update.mode)) => {
        let takes = (what, expected, action) =>
          check(bool, name ++ what, expected, failed(after(~mode, action)));
        takes(": its answer", true, Answer(asked, timeout));
        takes(": another's", false, Answer(asked + 1, timeout));
        check_evaluation_display(
          after(~mode, Answer(asked, ToggleStepper)),
        );
      },
    [("read-only", CellEditor.Update.ReadOnly), ("prove-only", ProveOnly)],
  );
};

let tests = (
  "ReadOnlyCells",
  [
    test_case(
      "Worker answers reach read-only and prove-only cells",
      `Quick,
      test_answers,
    ),
    test_case("menu of a student's code exercise prelude", `Quick, () =>
      check_rows(
        "rows",
        read_only_rows,
        rows(~mode=student_prelude_mode, prelude_cell),
      )
    ),
    test_case("menu of an instructor's code exercise prelude", `Quick, () =>
      check_whole_menu(
        rows(
          ~mode=
            CodeExerciseMode.Update.cell_mode(~instructor_mode=true, Prelude),
          prelude_cell,
        ),
      )
    ),
    test_case("menu of a student's derivation goal", `Quick, () =>
      check_rows("rows", read_only_rows, goal_rows(~instructor_mode=false))
    ),
    test_case("menu of an instructor's derivation goal", `Quick, () =>
      check_whole_menu(goal_rows(~instructor_mode=true))
    ),
    test_case(
      "no entry of a read-only cell's menu changes its text",
      `Quick,
      test_entries_leave_text,
    ),
    test_case(
      "the keyboard opens and drives a read-only cell's menu",
      `Quick,
      test_keyboard_opens_menu,
    ),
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
