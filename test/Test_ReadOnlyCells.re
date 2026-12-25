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
    ~scratch_mode=false,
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
    ~takes=CellEditor.Update.takes(mode),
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
        ~takes=CellEditor.Update.takes(student_prelude_mode),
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
        ~takes=CellEditor.Update.takes(student_prelude_mode),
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

/* Probes in a read-only cell show their samples, let you copy one, and take
   nothing else: nothing that changes the cell, nor the settings that every
   probe on the page shares. */
module Probes = {
  module H = Virtual_dom_test_helpers.Node_helpers;
  module Probe = Haz3lcore.ProbeProj;
  let js = Js_of_ocaml.Js.Unsafe.inject;

  /* A cell of two probes, one of them with an open drawer, evaluated. (On a
     line of their own: an edit leaves one probe to a line.) */
  let cell = () =>
    CellEditor.Update.calculate(
      ~settings=settings.core,
      ~is_edited=true,
      ~statics_mode=Force,
      ~queue_worker=None,
      ~stitch=Fun.id,
      CellEditor.Model.mk(
        editor_at_end(
          "let f = fun x -> ^^probe(x + 1) in\n^^probe_drawer([f(2), 3])",
        ),
      ),
    );

  let view =
      (
        ~mode,
        ~locked=false,
        ~selected=true,
        ~did: list(string) => unit,
        cell,
      )
      : H.t =>
    CellEditor.View.view(
      ~globals=Globals.Model.init(~settings, ()),
      ~signal=_ => Ui_effect.Ignore,
      ~inject=
        a => {
          switch (a) {
          /* making the cell's caret point here is a matter of the page's
             focus, which the cell itself ignores */
          | MainEditor(Perform(Project(Focus(_)))) => ()
          | a => did([CellEditor.Update.show(a)])
          };
          Ui_effect.Ignore;
        },
      ~selected=selected ? Some(MainEditor) : None,
      ~mode,
      ~locked,
      cell,
    )
    |> H.unsafe_convert_exn;

  /* What the page has beside the cells. */
  let shared = () => (
    Probe.Settings.s^,
    Probe.Settings.version^,
    Hashtbl.length(Probe.SampleLength.lengths),
  );

  let event = (~shift=false, ~meta=false, ~key="", name) => {
    let ignore = js(Js_of_ocaml.Js.wrap_callback(() => ()));
    let flag = b => js(Js_of_ocaml.Js.bool(b));
    (
      name,
      [
        ("key", js(Js_of_ocaml.Js.string(key))),
        ("code", js(Js_of_ocaml.Js.string(""))),
        ("shiftKey", flag(shift)),
        ("metaKey", flag(meta)),
        ("ctrlKey", flag(false)),
        ("altKey", flag(false)),
        ("button", js(0)),
        ("preventDefault", ignore),
        ("stopPropagation", ignore),
      ],
    );
  };

  /* These act on the elements with this selector that take them. */
  let gestures = [
    ("double click", ".value", event("ondblclick")),
    ("click", ".value", event("onpointerdown")),
    ("Cmd+click", ".value", event(~meta=true, "onpointerdown")),
    ("/", ".live-offside", event(~key="/", "onkeydown")),
    ("Space", ".live-offside", event(~key=" ", "onkeydown")),
    ("p", ".live-offside", event(~key="p", "onkeydown")),
    ("Cmd+E", ".live-offside", event(~meta=true, ~key="e", "onkeydown")),
    (
      "Escape",
      ".live-offside.drawer-mode",
      event(~key="Escape", "onkeydown"),
    ),
    (
      "Shift+Escape",
      ".live-offside",
      event(~shift=true, ~key="Escape", "onkeydown"),
    ),
    (
      "Shift+Right",
      ".live-offside",
      event(~shift=true, ~key="ArrowRight", "onkeydown"),
    ),
    (
      "Cmd+Down",
      ".live-offside:not(.drawer-mode)",
      event(~meta=true, ~key="ArrowDown", "onkeydown"),
    ),
  ];

  let handles = (node: H.t, event_name) =>
    switch (node) {
    | Element({ handlers, _ }) =>
      List.Assoc.mem(handlers, ~equal=String.equal, event_name)
    | Text(_)
    | Widget => false
    };

  /* The gestures that did something. */
  let working = (~mode, ~locked=?, ()): list(string) => {
    let cell = cell();
    let sticky = Probe.Settings.on_sticky_toggle^;
    let settings_before = Probe.Settings.s^;
    let done_ = ref([]);
    let did = what => done_ := what @ done_^;
    Probe.Settings.on_sticky_toggle :=
      (
        () => {
          did(["sticky"]);
          Ui_effect.Ignore;
        }
      );
    let restore = () => {
      Probe.Settings.on_sticky_toggle := sticky;
      Probe.Settings.s := settings_before;
      Probe.SampleLength.reset();
      ProjectorView.ViewCache.clear();
    };
    Fun.protect(~finally=restore, () =>
      List.filter_map(
        ~f=
          ((name, selector, (event_name, extra_fields))) => {
            ProjectorView.ViewCache.clear();
            let cell = view(~mode, ~locked?, ~did, cell);
            check(
              bool,
              "samples are shown",
              false,
              List.is_empty(H.select(cell, ~selector=".value")),
            );
            /* building the view may build effects, which haven't run */
            done_ := [];
            let before = shared();
            H.select(cell, ~selector)
            |> List.filter(~f=handles(_, event_name))
            |> List.iter(~f=H.trigger(~event_name, ~extra_fields));
            List.is_empty(done_^) && Poly.equal(before, shared())
              ? None : Some(name);
          },
        gestures,
      )
    );
  };

  let strings = Alcotest.(list(string));
  let nothing_works = () => {
    check(strings, "read-only", [], working(~mode=ReadOnly, ()));
    check(strings, "prove-only", [], working(~mode=ProveOnly, ()));
    check(strings, "locked", [], working(~mode=Editable, ~locked=true, ()));
  };
  /* The same gestures, where the cell can be edited: they do reach it. */
  let all_work = () =>
    check(
      strings,
      "editable",
      List.map(~f=((name, _, _)) => name, gestures),
      working(~mode=Editable, ()),
    );

  /* Nothing is drawn that would do nothing. */
  let count = (~mode, selector) =>
    H.select(view(~mode, ~did=ignore, cell()), ~selector) |> List.length;
  let draws_no_controls = () =>
    List.iter(
      ~f=
        selector => {
          check(
            bool,
            selector ++ " in an editable cell",
            true,
            count(~mode=Editable, selector) > 0,
          );
          check(
            int,
            selector ++ " in a read-only cell",
            0,
            count(~mode=ReadOnly, selector),
          );
        },
      [".nav-bar", ".drawer-edge"],
    );

  let eval_cell = (code: string) =>
    CellEditor.Update.calculate(
      ~settings=settings.core,
      ~is_edited=true,
      ~statics_mode=Force,
      ~queue_worker=None,
      ~stitch=Fun.id,
      CellEditor.Model.mk(editor_at_end(code)),
    );

  /* A folding drawer (records, multiline string) draws no fold buttons or
     carets in a read-only cell, while keeping its printed text. */
  let draws_no_fold_controls = () => {
    let record = i =>
      Printf.sprintf(
        "(name=\"bed%d\", water=%d, sun=true, tags=[\"herb\", \"annual\"], yield=(kg=%d, grade=\"A\"))",
        i,
        i,
        i,
      );
    let folding =
      eval_cell(
        "^^probe_drawer(["
        ++ String.concat(~sep=", ", List.init(8, ~f=record))
        ++ "])",
      );
    let multiline =
      eval_cell(
        {|^^probe_drawer([string_unescaped("first\nsecond"), string_unescaped("third\nfourth")])|},
      );
    let labeled_multiline =
      eval_cell(
        {|^^probe_drawer((msg=string_unescaped("first\nsecond"), n=1))|},
      );
    List.iter(
      ~f=
        ((label, c)) => {
          ProjectorView.ViewCache.clear();
          let ed = view(~mode=Editable, ~did=ignore, c);
          ProjectorView.ViewCache.clear();
          let ro = view(~mode=ReadOnly, ~did=ignore, c);
          List.iter(
            ~f=
              selector => {
                check(
                  bool,
                  label ++ ": " ++ selector ++ " in editable",
                  true,
                  List.length(H.select(ed, ~selector)) > 0,
                );
                check(
                  int,
                  label ++ ": " ++ selector ++ " in read-only",
                  0,
                  List.length(H.select(ro, ~selector)),
                );
              },
            [".fold-head", ".fold-caret"],
          );
          check(
            bool,
            label ++ ": read-only still renders outline text",
            true,
            !List.is_empty(H.select(ro, ~selector=".fold-outline .token")),
          );
        },
      [
        ("folded records", folding),
        ("multiline leaves", multiline),
        ("labeled multiline leaf", labeled_multiline),
      ],
    );
    ProjectorView.ViewCache.clear();
    let ro_labeled = view(~mode=ReadOnly, ~did=ignore, labeled_multiline);
    check(
      bool,
      "labeled multiline leaf keeps its field label in read-only",
      true,
      String.is_substring(H.to_string_html(ro_labeled), ~substring="msg"),
    );
  };

  /* A table probe in a read-only cell draws no column-menu triggers or
     Add Column header, while keeping its table content. */
  let draws_no_table_controls = () => {
    let table = eval_cell("^^probe_table([(a=1, b=2), (a=3, b=4)])");
    ProjectorView.ViewCache.clear();
    let ed = view(~mode=Editable, ~did=ignore, table);
    ProjectorView.ViewCache.clear();
    let ro = view(~mode=ReadOnly, ~did=ignore, table);
    List.iter(
      ~f=
        selector => {
          check(
            bool,
            "table: " ++ selector ++ " in editable",
            true,
            List.length(H.select(ed, ~selector)) > 0,
          );
          check(
            int,
            "table: " ++ selector ++ " in read-only",
            0,
            List.length(H.select(ro, ~selector)),
          );
        },
      [".menu-trigger", ".add-column-header"],
    );
    check(
      int,
      "read-only table still renders column labels",
      2,
      List.length(H.select(ro, ~selector=".column-label")),
    );
  };

  let copies = () => {
    let copied = ref([]);
    let navigator = Js_of_ocaml.Js.Unsafe.(get(global, "navigator"));
    let before = Js_of_ocaml.Js.Unsafe.get(navigator, "clipboard");
    let set = x => Js_of_ocaml.Js.Unsafe.set(navigator, "clipboard", x);
    set(
      Js_of_ocaml.Js.Unsafe.obj([|
        (
          "writeText",
          js(
            Js_of_ocaml.Js.wrap_callback(text =>
              copied := [Js_of_ocaml.Js.to_string(text), ...copied^]
            ),
          ),
        ),
      |]),
    );
    Fun.protect(
      ~finally=() => set(before),
      () => {
        let (event_name, extra_fields) =
          event(~meta=true, ~key="c", "onkeydown");
        view(~mode=ReadOnly, ~did=ignore, cell())
        |> H.select_first_exn(~selector=".live-offside:not(.drawer-mode)")
        |> H.trigger(~event_name, ~extra_fields);
      },
    );
    check(strings, "the sample's value", ["3"], copied^);
  };

  /* In a read-only cell, Cut and Paste shortcuts must not touch the system
     clipboard (writing on Cut or prompting for read permission on Paste),
     while Copy still copies the selection. */
  let clipboard_shortcuts = () => {
    let writes = ref([]);
    let reads = ref(0);
    let navigator = Js_of_ocaml.Js.Unsafe.(get(global, "navigator"));
    let before = Js_of_ocaml.Js.Unsafe.get(navigator, "clipboard");
    let set = x => Js_of_ocaml.Js.Unsafe.set(navigator, "clipboard", x);
    let then_obj =
      Js_of_ocaml.Js.Unsafe.obj([|
        ("then", js(Js_of_ocaml.Js.wrap_callback(_ => ()))),
      |]);
    set(
      Js_of_ocaml.Js.Unsafe.obj([|
        (
          "writeText",
          js(
            Js_of_ocaml.Js.wrap_callback(text =>
              writes := [Js_of_ocaml.Js.to_string(text), ...writes^]
            ),
          ),
        ),
        (
          "readText",
          js(
            Js_of_ocaml.Js.wrap_callback(() => {
              incr(reads);
              then_obj;
            }),
          ),
        ),
      |]),
    );
    let selected_cell =
      CellEditor.Update.update(
        ~settings,
        ~mode=ReadOnly,
        MainEditor(Perform(Select(All))),
        cell(),
      ).
        model;
    let press_shortcut = (~mode, k) => {
      let is_mac = Util.Os.is_mac^;
      let ignore_fn = js(Js_of_ocaml.Js.wrap_callback(() => ()));
      let flag = b => js(Js_of_ocaml.Js.bool(b));
      let extra_fields = [
        ("key", js(Js_of_ocaml.Js.string(k))),
        ("code", js(Js_of_ocaml.Js.string(""))),
        ("shiftKey", flag(false)),
        ("metaKey", flag(is_mac)),
        ("ctrlKey", flag(!is_mac)),
        ("altKey", flag(false)),
        ("preventDefault", ignore_fn),
        ("stopPropagation", ignore_fn),
      ];
      view(~mode, ~did=ignore, selected_cell)
      |> H.select_first_exn(~selector=".code-editor")
      |> H.trigger(~event_name="onkeydown", ~extra_fields);
    };
    Fun.protect(
      ~finally=() => set(before),
      () => {
        press_shortcut(~mode=ReadOnly, "x");
        press_shortcut(~mode=ReadOnly, "v");
        check(strings, "read-only Cut writes nothing", [], writes^);
        check(int, "read-only Paste reads nothing", 0, reads^);
        press_shortcut(~mode=ReadOnly, "c");
        check(
          bool,
          "read-only Copy still writes selection",
          true,
          !List.is_empty(writes^),
        );
        writes := [];
        reads := 0;
        press_shortcut(~mode=Editable, "x");
        press_shortcut(~mode=Editable, "v");
        check(
          bool,
          "editable Cut writes clipboard",
          true,
          !List.is_empty(writes^),
        );
        check(int, "editable Paste reads clipboard", 1, reads^);
      },
    );
  };

  /* An arrow key would enter this one, which a read-only cell doesn't take:
     the caret moves past it instead of staying where it is. */
  let passes_projector = () => {
    let cell = CellEditor.Model.mk(editor_at_end("^^text(\"a\")"));
    let left = (~mode) =>
      switch (
        CodeEditable.Selection.handle_key_event(
          ~selection=(),
          ~takes=CellEditor.Update.takes(mode),
          cell.editor,
          key("ArrowLeft"),
        )
      ) {
      | Some(Perform(Project(Focus(_)))) => "enters"
      | Some(Perform(Move(_))) => "passes"
      | _ => "neither"
      };
    check(string, "editable", "enters", left(~mode=Editable));
    check(string, "read-only", "passes", left(~mode=ReadOnly));
  };

  /* An open context menu must not render a full-screen backdrop inside the
     selected editor: clicks aimed at another cell would hit that backdrop and
     bubble into the old cell's pointerdown handler, re-opening the wrong cell's
     menu. Scroll-close is handled by ContextMenuListener on #main instead. */
  let context_menu_has_no_backdrop = () => {
    let base = eval_cell("let a = 1 in a");
    List.iter(
      ~f=
        ((label, mode)) => {
          let opened =
            CellEditor.Update.update(
              ~settings,
              ~mode,
              MainEditor(ContextMenu(Util.Menu.Open)),
              base,
            ).
              model;
          let node = view(~mode, ~did=ignore, opened);
          check(
            int,
            label ++ ": context menu is rendered",
            1,
            List.length(H.select(node, ~selector="#editor-context-menu")),
          );
          check(
            int,
            label ++ ": no full-screen backdrop inside selected editor",
            0,
            List.length(H.select(node, ~selector=".context-menu-backdrop")),
          );
        },
      [("editable", CellEditor.Update.Editable), ("read-only", ReadOnly)],
    );
  };

  let tests = [
    test_case("the caret passes a projector", `Quick, passes_projector),
    test_case(
      "an open context menu renders no backdrop inside the editor",
      `Quick,
      context_menu_has_no_backdrop,
    ),
    test_case(
      "a read-only cell's probes take nothing",
      `Quick,
      nothing_works,
    ),
    test_case("an editable cell's probes take it all", `Quick, all_work),
    test_case(
      "a read-only cell's probes have no controls",
      `Quick,
      draws_no_controls,
    ),
    test_case(
      "a read-only cell's open drawer draws no fold controls",
      `Quick,
      draws_no_fold_controls,
    ),
    test_case(
      "a read-only cell's table probe draws no column controls",
      `Quick,
      draws_no_table_controls,
    ),
    test_case("a read-only cell's sample can be copied", `Quick, copies),
    test_case(
      "a read-only cell's Cut and Paste shortcuts do not touch the clipboard",
      `Quick,
      clipboard_shortcuts,
    ),
  ];
};

/* What the command palette and the inspector are told of the cell. */
module CursorInfo = {
  let of_prelude = (~instructor_mode) =>
    CodeExerciseMode.Selection.get_cursor_info(
      ~settings={
        ...settings,
        instructor_mode,
      },
      ~inject=_ => Ui_effect.Ignore,
      ~selection=Cell(Prelude, MainEditor),
      code_exercise(),
    );
  let of_theorem = (~instructor_mode) =>
    TheoremExerciseMode.Selection.get_cursor_info(
      ~settings={
        ...settings,
        instructor_mode,
      },
      ~inject=_ => Ui_effect.Ignore,
      ~selection=Theorem(MainEditor),
      TheoremExerciseMode.Model.of_spec(
        TheoremExercise.blank_spec(~title="test", ~module_name="test"),
      ),
    );
  let labels = (cursor: Cursor.cursor(_)) =>
    List.map(
      ~f=(a: ContextualAction.t) => a.label,
      cursor.contextual_actions,
    );

  let check_cursor = (name, ~student, ~instructor) => {
    let said = (cursor: Cursor.cursor(_)) => (
      cursor.editor_read_only,
      Option.is_some(cursor.editor_action(Introduce)),
      Option.is_some(cursor.editor_action(Move(End))),
    );
    let told = Alcotest.(triple(bool, bool, bool));
    check(told, name ++ ": student", (true, false, true), said(student));
    check(
      told,
      name ++ ": instructor",
      (false, true, true),
      said(instructor),
    );
    /* moves and selections: three and seven */
    check(int, name ++ ": student", 10, List.length(labels(student)));
    check(int, name ++ ": instructor", 20, List.length(labels(instructor)));
  };

  let tests = [
    test_case(
      "the palette and inspector know a read-only cell",
      `Quick,
      () => {
        check_cursor(
          "prelude",
          ~student=of_prelude(~instructor_mode=false),
          ~instructor=of_prelude(~instructor_mode=true),
        );
        check_cursor(
          "theorem",
          ~student=of_theorem(~instructor_mode=false),
          ~instructor=of_theorem(~instructor_mode=true),
        );
      },
    ),
  ];
};

/* In a cell that takes no edits, no projector can be used to edit, or shows
   anything but the program. */
module Projectors = {
  module H = Virtual_dom_test_helpers.Node_helpers;
  module Kind = ProjectorCore.Kind;

  /* A projector of each kind, and a model of it as an instructor may have left
     it: open, or in the middle of something. */
  let program = (kind: Kind.t): (string, option(string)) =>
    switch (kind) {
    | Fold => (
        "^^fold(1 + 2)",
        Some("((text x)(expanded true)(always_render false))"),
      )
    | Probe => ("^^probe(1 + 2)", None)
    | Statics => ("^^statics(1 + 2)", None)
    | Checkbox => ("^^check(true)", None)
    | Slider => ("^^slider(50)", None)
    | SliderF => ("^^sliderf(0.5)", None)
    | Card => ("^^card((Spades, Jack))", Some("((mode(Choose 0)))"))
    | TextArea => ("^^text(\"hello\")", None)
    | Table => ("^^table([(a=1, b=2), (a=3, b=4)])", None)
    | Csv => (
        "^^csv([])",
        Some("(FileLoaded(filename a.csv)(content a)(with_headers true))"),
      )
    | Keybinding => (
        "^^keybinding(Unbound)",
        Some("((committed Unbound)(pending())(isRecording true))"),
      )
    | Color => (
        "^^color(Rgb(10, 20, 30))",
        Some("((open_ true)(preview())(dragging false))"),
      )
    | Livelit => ("^^livelit(^slider(50))", None)
    };

  type who =
    | Takes(CellEditor.Update.mode)
    | Locked;

  type case = {
    /* the program's projectors, each as it starts or as it was left */
    projectors: list((Kind.t, bool)),
    who,
    selected: bool,
    actions: list(Action.t),
  };

  let gen_action: QCheck.Gen.t(Action.t) = {
    open QCheck.Gen;
    let side = oneof_list([Util.Direction.Left, Right]);
    let chunk = oneof_list([Action.ByChar, ByToken, BySmart]);
    let kind = oneof_list(Kind.all);
    let idx = 0 -- 3;
    let segment =
      oneof_list(["1", "false", "\"x\"", "[]"])
      |> map(text => Parser.to_segment(text, ~root=Exp) |> Option.value_exn);
    let step: t(Action.move) =
      oneof([
        oneof_list([Action.Start, End]),
        map((d): Action.move => Line(d), side),
        map2((d, c): Action.move => Local(d, c), side, chunk),
        map(
          col =>
            Action.Point(
              {
                row: 0,
                col,
              },
              None,
            ),
          0 -- 60,
        ),
      ]);
    let goal: t(Action.goal) =
      oneof([
        return(Action.BindingSiteOfIndicatedVar),
        map(d => Action.NextProblem(d), side),
        map(d => Action.Hole(d), side),
      ]);
    let project: t(Action.project) =
      oneof([
        map(k => Action.SetIndicated(Specific(k)), kind),
        oneof_list([Action.RemoveIndicated, NewlineInString]),
        map3((i, k, s) => Action.SetSyntax(i, k, s), idx, kind, segment),
        map2(
          (i, k) => Action.SetModel(i, k, "((expanded true))", None),
          idx,
          kind,
        ),
        map2((i, k) => Action.ResetModel(i, k, "()"), idx, kind),
        map(i => Action.JoinTextLines(i, 1, 1, Left), idx),
      ]);
    oneof_weighted([
      (4, map(m => Action.Move(m), step)),
      (2, map(g => Action.Move(Goal(g)), goal)),
      (2, map(m => Action.Select(Resize(m)), step)),
      (
        2,
        oneof_list([
          Action.Select(All),
          Select(Term(Current)),
          Unselect(None),
          Copy,
        ]),
      ),
      (
        3,
        map(s => Action.Insert(s), oneof_list(["x", "1", " ", "(", "\""])),
      ),
      (2, map2((d, c): Action.t => Destruct(Local(d, c)), side, chunk)),
      (
        3,
        oneof_list([
          Action.Cut,
          Paste("2"),
          Reparse,
          Put_down,
          Introduce,
          ApplyCompletion(All),
          Format(Pretty),
          AdjustIndent(Right, Always),
          ToggleLineComment,
          Probe(ToggleManual),
          Probe(ToggleStatics),
          Probe(RemoveAll),
        ]),
      ),
      (4, map(p => Action.Project(p), project)),
    ]);
  };

  let gen_case: QCheck.Gen.t(case) = {
    open QCheck.Gen;
    let* projectors = list_size(1 -- 3, pair(oneof_list(Kind.all), bool));
    let* who = oneof_list([Takes(ReadOnly), Takes(ProveOnly), Locked]);
    let* selected = bool;
    let+ actions = list_size(0 -- 6, gen_action);
    {
      projectors,
      who,
      selected,
      actions,
    };
  };

  let source = projectors =>
    List.map(projectors, ~f=((kind, _)) => fst(program(kind)))
    |> String.concat(~sep=",\n")
    |> Printf.sprintf("(0,\n%s)");

  let show = ({ projectors, who, selected, actions }: case): string =>
    String.concat(
      ~sep="\n",
      [
        source(projectors),
        "left open: "
        ++ String.concat(
             ~sep=", ",
             List.filter_map(projectors, ~f=((kind, left)) =>
               left ? Some(Kind.name(kind)) : None
             ),
           ),
        switch (who) {
        | Takes(Editable) => "editable"
        | Takes(ReadOnly) => "read-only"
        | Takes(ProveOnly) => "prove-only"
        | Locked => "locked"
        },
        selected ? "selected" : "not selected",
        ...List.map(~f=Action.show, actions),
      ],
    );

  let shrink = (case: case) =>
    QCheck.Iter.append(
      QCheck.Iter.map(
        projectors =>
          {
            ...case,
            projectors,
          },
        QCheck.Iter.filter(
          projectors => !List.is_empty(projectors),
          QCheck.Shrink.list(case.projectors),
        ),
      ),
      QCheck.Iter.map(
        actions =>
          {
            ...case,
            actions,
          },
        QCheck.Shrink.list(case.actions),
      ),
    );

  let update = (~mode, action, cell) =>
    switch (
      CellEditor.Update.update(
        ~settings,
        ~mode,
        MainEditor(Perform(action)),
        cell,
      )
    ) {
    /* as when there is nothing to select or to go to */
    | exception (Action.Failure.Exception(_)) => cell
    | updated => updated.model
    };

  /* The projectors by kind, each with the index that actions have for it. */
  let indexed = (cell: CellEditor.Model.t): list((Kind.t, (int, string))) => {
    let { state, syntax, _ }: Editor.t = cell.editor.editor;
    List.mapi(syntax.projector_list, ~f=(i, id) =>
      Util.Id.Map.find(syntax.projectors, id)
      |> Option.map(~f=(p: Piece.projector) => (p.kind, (i, p.model)))
    )
    |> List.filter_opt
    |> List.append(
         List.mapi(state.zipper.refractors.manuals, ~f=(i, (_, entry)) =>
           (entry.kind, (i, entry.model))
         ),
       );
  };

  let cell_of = (projectors): CellEditor.Model.t => {
    let cell = Probes.eval_cell(source(projectors));
    List.fold(projectors, ~init=cell, ~f=(cell, (kind, left)) =>
      switch (program(kind)) {
      | (_, Some(model)) when left =>
        List.filter(indexed(cell), ~f=((k, _)) => Kind.equal(k, kind))
        |> List.fold(~init=cell, ~f=(cell, (_, (i, _))) =>
             update(
               ~mode=Editable,
               Project(SetModel(i, kind, model, None)),
               cell,
             )
           )
      | _ => cell
      }
    );
  };

  /* What the program and its projectors say. */
  let content = (cell: CellEditor.Model.t) => (
    Editor.Model.to_string(cell.editor.editor),
    indexed(cell),
  );

  /* The elements that a press or a key can reach: those of the projectors,
     less what is inert. */
  let reachable = (node: H.t): list(H.element) => {
    let rec go = (~inside, node: H.t) =>
      switch (node) {
      | Text(_)
      | Widget => []
      | Element({ attributes, _ })
          when List.Assoc.mem(attributes, "inert", ~equal=String.equal) =>
        []
      | Element({ children, _ } as e) =>
        let inside' = inside || H.has_class(~cls="projector", node);
        (inside ? [e] : [])
        @ List.concat_map(children, ~f=go(~inside=inside'));
      };
    go(~inside=false, node);
  };

  /* A form control that the browser changes by itself. */
  let moves_by_itself = (e: H.element): bool =>
    List.mem(
      ["input", "textarea", "select", "button"],
      e.tag_name,
      ~equal=String.equal,
    )
    && !
         List.exists(e.attributes, ~f=((name, _)) =>
           String.equal(name, "disabled") || String.equal(name, "readonly")
         );

  let view = (~who, ~selected, ~did, cell): H.t => {
    ProjectorView.ViewCache.clear();
    let (mode, locked) =
      switch (who) {
      | Takes(mode) => (mode, false)
      | Locked => (CellEditor.Update.ReadOnly, true)
      };
    Probes.view(~mode, ~locked, ~selected, ~did, cell);
  };

  /* A double click on every element, which is what folds and types take, and
     what a projector of no other kind may take here. */
  let double_click = (e: H.element) => {
    let node = H.Element(e);
    if (Probes.handles(node, "ondblclick")) {
      let (event_name, extra_fields) = Probes.event("ondblclick");
      H.trigger(node, ~event_name, ~extra_fields);
    };
  };

  let holds = ({ projectors, who, selected, actions }: case): bool => {
    let start = cell_of(projectors);
    let cell =
      switch (who) {
      | Locked => start
      | Takes(mode) =>
        List.fold(actions, ~init=start, ~f=(cell, action) =>
          update(~mode, action, cell)
        )
      };
    if (!Poly.equal(content(start), content(cell))) {
      QCheck.Test.fail_report("an action changed the cell");
    };
    let done_ = ref([]);
    let drawn =
      view(~who, ~selected, ~did=what => done_ := what @ done_^, cell);
    List.iter(projectors, ~f=((kind, _)) =>
      if (List.is_empty(
            H.select(drawn, ~selector=".projector." ++ Kind.name(kind)),
          )) {
        QCheck.Test.fail_reportf("no %s is drawn", Kind.name(kind));
      }
    );
    let reached = reachable(drawn);
    switch (List.find(reached, ~f=moves_by_itself)) {
    | Some(e) => QCheck.Test.fail_reportf("a live <%s>", e.tag_name)
    | None => ()
    };
    List.iter(reached, ~f=double_click);
    switch (done_^) {
    | [] => true
    | [what, ..._] => QCheck.Test.fail_reportf("the view asks for %s", what)
    };
  };

  let law =
    QuickAndSlow.law(
      ~quick=60,
      ~count=1500,
      "no projector edits a cell that takes no edits",
      QCheck.make(~print=show, ~shrink, gen_case),
      holds,
    );

  /* What the law looks at is there where the cell can be edited; and text is
     still there to be selected where it cannot. */
  let controls = () => {
    let drawn = (~who, kind) =>
      reachable(
        view(~who, ~selected=true, ~did=ignore, cell_of([(kind, false)])),
      );
    let live = (e: H.element) =>
      moves_by_itself(e) || !List.is_empty(e.handlers);
    List.iter(Kind.all, ~f=kind =>
      if (ProjectorView.inert_when_read_only(kind)) {
        check(
          bool,
          Kind.name(kind) ++ " has a control",
          true,
          List.exists(drawn(~who=Takes(Editable), kind), ~f=live),
        );
        check(
          int,
          Kind.name(kind) ++ " is out of reach in a read-only cell",
          0,
          List.length(drawn(~who=Takes(ReadOnly), kind)),
        );
      }
    );
    let has = (kind, cls) =>
      check(
        bool,
        cls ++ " can be reached in a read-only cell",
        true,
        List.exists(drawn(~who=Takes(ReadOnly), kind), ~f=e =>
          H.has_class(~cls, Element(e))
        ),
      );
    has(TextArea, "text-projector-input");
    has(Table, "column-label");
  };

  let tests = [
    test_case(
      "controls are there to use, and text to select",
      `Quick,
      controls,
    ),
    ...law,
  ];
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
  ]
  @ Probes.tests
  @ CursorInfo.tests
  @ Projectors.tests,
);
