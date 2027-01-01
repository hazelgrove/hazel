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

let code_spec =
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
    ~num_wrong_impls=1,
  );

/* A student's code exercise, with the fixture as its prelude. */
let code_exercise = (~prelude=prelude, ()) => {
  let model =
    CodeExerciseMode.Model.of_spec(
      ~settings,
      ~instructor_mode=false,
      code_spec,
    );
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
                | Action({
                    label,
                    action: RenameSymbol | PasteFromClipboard,
                    _,
                  }) =>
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

/* The editor's action for a key. Not what leaves the editor for another cell
   or needs the clipboard. */
let key_action = (~mode, editor, k): option(CodeEditable.Update.t) =>
  switch (
    CodeEditable.View.dispatch_key(
      ~takes=CellEditor.Update.takes(mode),
      editor,
      k,
    )
  ) {
  | Action(action) => Some(action)
  | Escape(_)
  | Copy
  | Cut
  | Paste
  | Ignore => None
  };

let press = (model: CodeExerciseMode.Model.t, k) =>
  after(
    model,
    Option.to_list(
      key_action(~mode=student_prelude_mode, model.cells.prelude.editor, k),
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
  let asked = 7;
  let cell = {
    ...prelude_cell,
    result: {
      ...prelude_cell.result,
      asked: Some(asked),
    },
  };
  let after = (~mode, action) =>
    CellEditor.Update.update(~settings, ~mode, ResultAction(action), cell).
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
  let nothing_works = (~mode, ~locked=false, ()) =>
    check(strings, "no gestures", [], working(~mode, ~locked, ()));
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

  let calculate = (~is_edited) =>
    CellEditor.Update.calculate(
      ~settings=settings.core,
      ~is_edited,
      ~statics_mode=Force,
      ~queue_worker=None,
      ~stitch=Fun.id,
    );
  let eval_cell = (code: string) =>
    calculate(~is_edited=true, CellEditor.Model.mk(editor_at_end(code)));

  /* A folding drawer (records, multiline string) draws no fold buttons or
     carets in a read-only cell, while keeping its printed text. */
  let draws_no_fold_controls = (label, c) => {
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
  };

  let folded_records = () => {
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
        ++ String.concat(~sep=", ", List.init(3, ~f=record))
        ++ "])",
      );
    draws_no_fold_controls("folded records", folding);
  };

  let multiline_leaves = () => {
    let multiline =
      eval_cell(
        {|^^probe_drawer([string_unescaped("first\nsecond"), string_unescaped("third\nfourth")])|},
      );
    let labeled_multiline =
      eval_cell(
        {|^^probe_drawer((msg=string_unescaped("first\nsecond"), n=1))|},
      );
    draws_no_fold_controls("multiline leaves", multiline);
    draws_no_fold_controls("labeled multiline leaf", labeled_multiline);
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
      switch (key_action(~mode, cell.editor, key("ArrowLeft"))) {
      | Some(Perform(Project(Focus(_)))) => "enters"
      | Some(Perform(Move(_))) => "passes"
      | _ => "neither"
      };
    check(string, "editable", "enters", left(~mode=Editable));
    check(string, "read-only", "passes", left(~mode=ReadOnly));
  };

  let tests = [
    test_case("the caret passes a projector", `Quick, passes_projector),
    test_case("a read-only cell's probes take nothing", `Quick, () =>
      nothing_works(~mode=ReadOnly, ())
    ),
    test_case("a prove-only cell's probes take nothing", `Quick, () =>
      nothing_works(~mode=ProveOnly, ())
    ),
    test_case("a locked cell's probes take nothing", `Quick, () =>
      nothing_works(~mode=Editable, ~locked=true, ())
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
      folded_records,
    ),
    test_case(
      "multiline leaves have no fold controls in a read-only cell",
      `Quick,
      multiline_leaves,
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

/* Every cell of every kind of exercise, through its own mode: what the mode's
   update takes, what it tells the palette and the inspector, and what the menu
   that its view draws offers. The three have to agree, and with this table. */
module EveryCell = {
  module H = Virtual_dom_test_helpers.Node_helpers;

  let fixture = lazy(Probes.eval_cell("let a = 1 in a"));

  type cell = {
    act: CellEditor.Update.t => unit,
    now: unit => CellEditor.Model.t,
    cursor: unit => (bool, bool, bool),
    /* the text of the menu that the page draws, if it draws one */
    menu: unit => option(string),
  };

  type case = {
    name: string,
    mode: CellEditor.Update.mode,
    /* Does the page draw this cell? */
    shown: bool,
    open_: unit => cell,
  };

  let cell_of =
      (
        type model,
        type action,
        ~init: model,
        ~calculate:
           (
             ~settings: Language.CoreSettings.t,
             ~autoprobe_mode: AutoProbe.t,
             ~is_edited: bool,
             ~schedule_action: action => unit,
             model
           ) =>
           model,
        /* the fixture, in the cell */
        ~put: (CellEditor.Model.t, model) => model,
        ~update: (action, model) => Updated.t(model),
        ~to_cell: CellEditor.Update.t => action,
        ~cell: model => CellEditor.Model.t,
        ~cursor_info: model => Cursor.cursor(action),
        ~view: model => list(Virtual_dom.Vdom.Node.t),
      )
      : cell => {
    /* as the page does before it draws a cell */
    let page =
      calculate(
        ~settings=settings.core,
        ~autoprobe_mode=Off,
        ~is_edited=true,
        ~schedule_action=_ => (),
        init,
      );
    WorkerClient.cancel();
    let model = ref(put(Lazy.force(fixture), page));
    {
      act: action => model := update(to_cell(action), model^).model,
      now: () => cell(model^),
      cursor: () => {
        let cursor = cursor_info(model^);
        (
          cursor.editor_read_only,
          Option.is_some(cursor.editor_action(Introduce)),
          Option.is_some(cursor.editor_action(Move(End))),
        );
      },
      menu: () => {
        ProjectorView.ViewCache.clear();
        Virtual_dom.Vdom.Node.div(view(model^))
        |> H.unsafe_convert_exn
        |> H.select_first(~selector="#editor-context-menu")
        |> Option.map(~f=H.inner_text);
      },
    };
  };

  let settings = (~instructor_mode) => {
    ...settings,
    instructor_mode,
  };
  let globals = (~instructor_mode) =>
    Globals.Model.init(~settings=settings(~instructor_mode), ());
  let ignore_ = _ => Ui_effect.Ignore;
  let user = (~instructor_mode) => instructor_mode ? "instructor" : "student";

  let code_cell = (~instructor_mode, pos: CodeExercise.pos): case => {
    name:
      user(~instructor_mode)
      ++ "'s code exercise, "
      ++ CodeExercise.show_pos(pos),
    mode:
      switch (pos) {
      | YourTestsValidation
      | YourTestsTesting
      | YourImpl => Editable
      | Prelude
      | CorrectImpl
      | HiddenBugs(_)
      | HiddenTests => instructor_mode ? Editable : ReadOnly
      },
    shown:
      switch (pos) {
      | Prelude
      | YourTestsValidation
      | YourTestsTesting
      | YourImpl => true
      | CorrectImpl
      | HiddenBugs(_)
      | HiddenTests => instructor_mode
      },
    open_: () => {
      let model =
        CodeExerciseMode.Model.of_spec(
          ~settings=(),
          ~instructor_mode,
          code_spec,
        );
      cell_of(
        ~init=model,
        ~calculate=CodeExerciseMode.Update.calculate,
        ~put=
          (cell, model) =>
            {
              ...model,
              editors:
                CodeExercise.put_main_editor(
                  ~selection=pos,
                  model.editors,
                  cell.editor.editor,
                ),
              cells: CodeExercise.put_stitched(pos, model.cells, cell),
            },
        ~update=
          CodeExerciseMode.Update.update(
            ~settings=settings(~instructor_mode),
            ~schedule_action=(),
          ),
        ~to_cell=action => Editor(pos, action),
        ~cell=model => CodeExercise.get_stitched(pos, model.cells),
        ~cursor_info=
          CodeExerciseMode.Selection.get_cursor_info(
            ~settings=settings(~instructor_mode),
            ~inject=ignore_,
            ~selection=Cell(pos, MainEditor),
          ),
        ~view=
          CodeExerciseMode.View.view(
            ~globals=globals(~instructor_mode),
            ~signal=ignore_,
            ~inject=ignore_,
            ~inject_explainthis=ignore_,
            ~selection=Some(Cell(pos, MainEditor)),
          ),
      );
    },
  };

  let tutorial_cell = (~instructor_mode, pos: Tutorial.pos): case => {
    name:
      user(~instructor_mode) ++ "'s tutorial, " ++ Tutorial.show_pos(pos),
    mode:
      switch (pos) {
      | YourImpl => Editable
      | HiddenTests => instructor_mode ? Editable : ReadOnly
      },
    shown:
      switch (pos) {
      | YourImpl => true
      | HiddenTests => instructor_mode
      },
    open_: () => {
      let model =
        TutorialMode.Model.of_spec(
          ~settings=(),
          ~instructor_mode,
          Lazy.force(List.hd_exn(TutorialSettings.lessons).spec),
        );
      cell_of(
        ~init=model,
        ~calculate=TutorialMode.Update.calculate,
        ~put=
          (cell, model) =>
            {
              ...model,
              editors:
                Tutorial.put_main_editor(
                  ~selection=pos,
                  model.editors,
                  cell.editor.editor,
                ),
              cells: Tutorial.put_stitched(pos, model.cells, cell),
            },
        ~update=
          TutorialMode.Update.update(
            ~settings=settings(~instructor_mode),
            ~schedule_action=(),
          ),
        ~to_cell=action => Editor(pos, action),
        ~cell=model => Tutorial.get_stitched(pos, model.cells),
        ~cursor_info=
          TutorialMode.Selection.get_cursor_info(
            ~settings=settings(~instructor_mode),
            ~inject=ignore_,
            ~selection=Cell(pos, MainEditor),
          ),
        ~view=
          TutorialMode.View.view(
            ~globals=globals(~instructor_mode),
            ~signal=ignore_,
            ~inject=ignore_,
            ~inject_explainthis=ignore_,
            ~selection=Some(Cell(pos, MainEditor)),
            ~is_first=true,
            ~is_last=true,
          ),
      );
    },
  };

  /* The goal, which is the conclusion of the last tree, with a premise. */
  let derivation_model = (~instructor_mode) =>
    DerivationExerciseMode.Update.update(
      ~settings=settings(~instructor_mode),
      ~schedule_action=(),
      ~scratch_mode=false,
      MapEditor(
        DerivationExercise.add_premise(~pos=Trees(0, Value), ~index=0),
      ),
      DerivationExerciseMode.Model.of_spec(
        ~settings=(),
        ~instructor_mode,
        DerivationExercise.blank_spec(~title="test", ~module_name="test"),
      ),
    ).
      model;

  let derivation_cell =
      (~scratch_mode, ~instructor_mode, pos: DerivationExercise.pos): case => {
    name:
      (scratch_mode ? "scratch" : user(~instructor_mode) ++ "'s")
      ++ " derivation, "
      ++ DerivationExercise.show_pos(pos),
    mode:
      switch (pos) {
      | Prelude
      | Trees(_, Value) =>
        instructor_mode || scratch_mode ? Editable : ReadOnly
      | Setup
      | Trees(_, Children(_)) => Editable
      },
    shown:
      switch (pos) {
      | Prelude => !scratch_mode
      | Setup
      | Trees(_) => true
      },
    open_: () => {
      let model = derivation_model(~instructor_mode);
      cell_of(
        ~init=model,
        ~calculate=DerivationExerciseMode.Update.calculate,
        ~put=
          (cell, model) =>
            {
              ...model,
              editors:
                DerivationExercise.put_main_editor(
                  ~selection=pos,
                  model.editors,
                  cell.editor.editor,
                ),
              cells: DerivationExercise.put_stitched(pos, model.cells, cell),
            },
        ~update=
          DerivationExerciseMode.Update.update(
            ~settings=settings(~instructor_mode),
            ~schedule_action=(),
            ~scratch_mode,
          ),
        ~to_cell=action => Editor(pos, action),
        ~cell=
          model =>
            DerivationExercise.get_stitched_opt(pos, model.cells)
            |> Option.value_exn,
        ~cursor_info=
          DerivationExerciseMode.Selection.get_cursor_info(
            ~settings=settings(~instructor_mode),
            ~inject=ignore_,
            ~scratch_mode,
            ~selection=InCell(pos, MainEditor),
          ),
        ~view=
          DerivationExerciseMode.View.view(
            ~globals=globals(~instructor_mode),
            ~signal=ignore_,
            ~inject=ignore_,
            ~inject_explainthis=ignore_,
            ~selection=Some(InCell(pos, MainEditor)),
            ~scratch_mode,
          ),
      );
    },
  };

  let theorem_cells = (~instructor_mode): list(case) => {
    let model =
      TheoremExerciseMode.Model.of_spec(
        TheoremExercise.blank_spec(~title="test", ~module_name="test"),
      );
    let case =
        (
          name,
          mode: CellEditor.Update.mode,
          ~selection: TheoremExerciseMode.Selection.t,
          ~to_cell: CellEditor.Update.t => TheoremExerciseMode.Update.t,
          cell: TheoremExerciseMode.Model.cells => CellEditor.Model.t,
        )
        : case => {
      name: user(~instructor_mode) ++ "'s theorem exercise, " ++ name,
      mode,
      shown: true,
      open_: () =>
        cell_of(
          ~init=model,
          ~calculate=TheoremExerciseMode.Update.calculate,
          ~put=
            (cell, model) =>
              {
                ...model,
                cells: {
                  prelude: cell,
                  lemmas: cell,
                  theorem: cell,
                },
              },
          ~update=
            TheoremExerciseMode.Update.update(
              ~settings=settings(~instructor_mode),
            ),
          ~to_cell,
          ~cell=(model: TheoremExerciseMode.Model.t) => cell(model.cells),
          ~cursor_info=
            TheoremExerciseMode.Selection.get_cursor_info(
              ~settings=settings(~instructor_mode),
              ~inject=ignore_,
              ~selection,
            ),
          ~view=
            TheoremExerciseMode.View.view(
              ~globals=globals(~instructor_mode),
              ~take_focus=ignore_,
              ~inject=ignore_,
              ~inject_explainthis=ignore_,
              ~selection=Some(selection),
            ),
        ),
    };
    [
      case(
        "Prelude",
        instructor_mode ? Editable : ReadOnly,
        ~selection=Prelude(MainEditor),
        ~to_cell=a => Prelude(a),
        cells => cells.prelude,
      ),
      case(
        "Lemmas",
        Editable,
        ~selection=Lemmas(MainEditor),
        ~to_cell=a => Lemmas(a),
        cells => cells.lemmas,
      ),
      case(
        "Theorem",
        instructor_mode ? Editable : ProveOnly,
        ~selection=Theorem(MainEditor),
        ~to_cell=a => Theorem(a),
        cells => cells.theorem,
      ),
    ];
  };

  let cases = (~instructor_mode) => {
    let derivation = (~scratch_mode) =>
      List.map(
        DerivationExercise.positioned_editors(
          derivation_model(~instructor_mode).editors,
        ),
        ~f=((pos, _)) =>
        derivation_cell(~scratch_mode, ~instructor_mode, pos)
      );
    [
      (
        "code",
        () =>
          List.map(
            CodeExercise.positioned_editors(code_spec), ~f=((pos, _)) =>
            code_cell(~instructor_mode, pos)
          ),
      ),
      (
        "tutorial",
        () =>
          List.map(
            ~f=tutorial_cell(~instructor_mode),
            [Tutorial.YourImpl, HiddenTests],
          ),
      ),
      ("derivation", () => derivation(~scratch_mode=false)),
      ("theorem", () => theorem_cells(~instructor_mode)),
    ]
    @ (
      instructor_mode
        ? [] : [("scratch", () => derivation(~scratch_mode=true))]
    );
  };

  let agrees = ({ name, mode, shown, open_ }: case) => {
    let says = (what, expected, actual) =>
      check(bool, name ++ ": " ++ what, expected, actual);
    let (edits, proves) =
      switch (mode) {
      | Editable => (true, true)
      | ReadOnly => (false, false)
      | ProveOnly => (false, true)
      };
    let after = action => {
      let cell = open_();
      cell.act(action);
      cell.now();
    };

    /* its update */
    let text = (cell: CellEditor.Model.t) =>
      Editor.Model.to_string(cell.editor.editor);
    says(
      "takes an edit",
      edits,
      !String.equal(text(after(insert_x)), text(Lazy.force(fixture))),
    );
    check_jumped(after(go_to_definition).editor.editor);
    says(
      "takes the stepper",
      edits,
      switch (after(ResultAction(ToggleStepper)).result.display) {
      | Evaluation(_) => false
      | Stepper(_) => true
      },
    );
    says(
      "takes a result",
      true,
      switch (
        Util.Calc.get_value(
          after(ResultAction(UpdateResult(ResultFail(Timeout)))).result.
            result,
        )
      ) {
      | ResultFail(Timeout) => true
      | ResultFail(_)
      | ResultOk(_)
      | ResultPending(_) => false
      },
    );
    /* There is nothing to prove, so a proof step that gets as far as the
       theorems is rejected there. */
    says(
      "takes a proof step",
      proves,
      switch (
        after(ResultAction(TheoremsAction(TheoremUpdate(0, RemoveStep))))
      ) {
      | exception Updated.InvalidAction => true
      | _ => false
      },
    );

    /* its cursor info */
    check(
      triple(bool, bool, bool),
      name ++ ": is told read-only, offered an edit, offered a move",
      (!edits, edits, true),
      open_().cursor(),
    );

    /* its view */
    let cell = open_();
    cell.act(MainEditor(ContextMenu(Util.Menu.Open)));
    let menu = cell.menu();
    says("is drawn", shown, Option.is_some(menu));
    Option.iter(
      menu,
      ~f=menu => {
        let offers = (label, expected) =>
          says(
            "offers " ++ label,
            expected,
            String.is_substring(menu, ~substring=label),
          );
        offers("Goto definition", true);
        offers("Select term", true);
        offers("Copy", true);
        offers("Cut", edits);
        offers("Paste", edits);
      },
    );
  };

  let tests =
    List.concat_map([false, true], ~f=instructor_mode =>
      List.map(cases(~instructor_mode), ~f=((kind, cells)) =>
        test_case(
          "update, cursor info and view agree for "
          ++ user(~instructor_mode)
          ++ " in "
          ++ kind,
          `Quick,
          () =>
          List.iter(cells(), ~f=agrees)
        )
      )
    );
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

  /* What there is to read, by its class, that needs the browser: text to
     select, a sample to copy, a fold to open. A kind without any is out of
     reach. */
  let to_read = (kind: Kind.t): option(string) =>
    switch (kind) {
    | Fold => Some("hover-view")
    | Probe => Some("value")
    | Statics => Some("offside")
    | TextArea => Some("text-projector-input")
    | Table => Some("column-label")
    | Checkbox
    | Slider
    | SliderF
    | Card
    | Livelit
    | Csv
    | Keybinding
    | Color => None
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
    let idx = 0 -- List.length(Kind.all);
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
          0 -- 30,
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
          Unselect,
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
          Rename(None, "n"),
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
    /* every kind in every case, so that a few cases do; shrinking finds which */
    let* projectors =
      flatten_list(List.map(Kind.all, ~f=kind => pair(return(kind), bool)))
      >>= shuffle_list;
    let* who =
      oneof_weighted([
        (2, return(Takes(ReadOnly))),
        (2, return(Takes(ProveOnly))),
        (1, return(Locked)),
      ]);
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
    let left =
      List.filter_map(projectors, ~f=((kind, left)) =>
        left
          ? Option.map(snd(program(kind)), ~f=model => (kind, model)) : None
      );
    let model = (cell, kind) =>
      List.Assoc.find_exn(indexed(cell), kind, ~equal=Kind.equal);
    let cell =
      List.fold(left, ~init=cell, ~f=(cell, (kind, to_)) =>
        update(
          ~mode=Editable,
          Project(SetModel(fst(model(cell, kind)), kind, to_, None)),
          cell,
        )
      )
      |> Probes.calculate(~is_edited=false);
    List.iter(left, ~f=((kind, to_)) =>
      if (!String.equal(to_, snd(model(cell, kind)))) {
        failwithf("%s was not left as asked", Kind.name(kind), ());
      }
    );
    cell;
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

  let projectors_of = (kind, drawn: H.t): list(H.t) =>
    H.select(drawn, ~selector=".projector." ++ Kind.name(kind));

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
        |> Probes.calculate(~is_edited=true)
      };
    if (!Poly.equal(content(start), content(cell))) {
      QCheck.Test.fail_report("an action changed the cell");
    };
    let done_ = ref([]);
    let drawn =
      view(~who, ~selected, ~did=what => done_ := what @ done_^, cell);
    List.iter(projectors, ~f=((kind, _)) =>
      switch (projectors_of(kind, drawn)) {
      | [] => QCheck.Test.fail_reportf("no %s is drawn", Kind.name(kind))
      | drawn =>
        if (Option.is_none(to_read(kind))
            && !List.is_empty(List.concat_map(drawn, ~f=reachable))) {
          QCheck.Test.fail_reportf("%s can be reached", Kind.name(kind));
        }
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
      ~quick=1,
      ~count=60,
      "no projector edits a cell that takes no edits",
      QCheck.make(~print=show, ~shrink, gen_case),
      holds,
    );

  /* What the law finds out of reach is there where the cell can be edited; and
     what there is to read is there where it cannot. */
  let controls = () =>
    List.iter(
      Kind.all,
      ~f=kind => {
        let drawn = who =>
          view(~who, ~selected=true, ~did=ignore, cell_of([(kind, true)]))
          |> projectors_of(kind)
          |> List.concat_map(~f=reachable);
        switch (to_read(kind)) {
        | None =>
          check(
            bool,
            Kind.name(kind) ++ " has a control in an editable cell",
            true,
            List.exists(drawn(Takes(Editable)), ~f=e =>
              moves_by_itself(e) || !List.is_empty(e.handlers)
            ),
          )
        | Some(cls) =>
          check(
            bool,
            Kind.name(kind) ++ " can be read in a read-only cell",
            true,
            List.exists(drawn(Takes(ReadOnly)), ~f=e =>
              H.has_class(~cls, Element(e))
            ),
          )
        };
      },
    );

  let tests = [
    test_case(
      "controls are there to use, and what can be read to read",
      `Quick,
      controls,
    ),
    ...law,
  ];
};

let checked_cell = (editor, term) => {
  let cell = CellEditor.Model.mk(editor);
  let statics =
    CachedStatics.init_from_term(
      ~settings=settings.core,
      ~is_dynamic_term=false,
      term,
    );
  {
    ...cell,
    editor: {
      ...cell.editor,
      statics,
    },
  };
};
let submit_rename = (cell: CellEditor.Model.t): CellEditor.Update.t => {
  let current = cell.editor;
  let impl = current.editor;
  let target =
    Rename.target(current.statics.info_map, impl.state.zipper)
    |> Result.ok_or_failwith;
  let draft = RenameField.start(Some(target.site), impl, current.statics);
  MainEditor(RenameField(Submit(draft, "b")));
};
let refused = (historic, cell: CellEditor.Model.t) => {
  check(bool, "no edit", false, historic);
  check(
    bool,
    "reason in the field",
    true,
    Option.exists(cell.editor.rename, ~f=r => Option.is_some(r.error)),
  );
};
let tutorial_rename = () => {
  let start =
    TutorialMode.Model.of_spec(
      ~settings=(),
      ~instructor_mode=false,
      Lazy.force(List.hd_exn(TutorialSettings.lessons).spec),
    );
  let editors = {
    ...start.editors,
    wrapper: false,
    your_impl: prelude,
    hidden_tests: {
      ...start.editors.hidden_tests,
      tests: editor_at_end("test a == 1 end"),
    },
  };
  let cells =
    Tutorial.stitch_term(editors)
    |> Tutorial.map_stitched((_, item: Tutorial.TermItem.t) =>
         checked_cell(item.editor, item.term)
       );
  let result =
    TutorialMode.Update.update(
      ~settings,
      ~schedule_action=(),
      Editor(YourImpl, submit_rename(cells.user_impl)),
      {
        ...start,
        editors,
        cells,
      },
    );
  refused(result.historic, result.model.cells.user_impl);
  List.iter(
    [TutorialMode.Update.ResetTutorial, ResetEditor(YourImpl)],
    ~f=action => {
      let reset =
        TutorialMode.Update.update(
          ~settings,
          ~schedule_action=(),
          action,
          result.model,
        );
      check(
        bool,
        "tutorial reset closes the draft",
        true,
        Option.is_none(reset.model.cells.user_impl.editor.rename),
      );
    },
  );
};

/* Reset either view of the tests. Both point at the replaced source. */
let reset_rename = () => {
  let update = CodeExerciseMode.Update.update(~settings, ~schedule_action=());
  let open_ = pos =>
    CodeExerciseMode.Update.Editor(
      pos,
      CellEditor.Update.MainEditor(RenameField(Open(None))),
    );
  let opened = update(open_(YourTestsTesting), code_exercise()).model;
  check(
    bool,
    "draft opened",
    true,
    Option.is_some(opened.cells.user_tests.editor.rename),
  );
  let reset = pos => update(ResetEditor(pos), opened).model;
  check(
    bool,
    "unrelated reset preserves draft",
    true,
    Option.is_some(reset(YourImpl).cells.user_tests.editor.rename),
  );
  List.iter([CodeExercise.YourTestsTesting, YourTestsValidation], ~f=pos =>
    check(
      bool,
      "test reset closes the draft",
      true,
      Option.is_none(reset(pos).cells.user_tests.editor.rename),
    )
  );
};

let theorem_rename = () => {
  let start =
    TheoremExerciseMode.Model.of_spec(
      TheoremExercise.blank_spec(~title="test", ~module_name="test"),
    );
  let theorem = editor_at_end("a + 1");
  let cells: TheoremExerciseMode.Model.cells = {
    prelude: calculated_cell(editor_at_end("0")),
    lemmas: prelude_cell,
    theorem:
      checked_cell(
        theorem,
        EditorUtil.append_exp(
          prelude_cell.editor.statics.term,
          calculated_cell(theorem).editor.statics.term,
        ),
      ),
  };
  let result =
    TheoremExerciseMode.Update.update(
      ~settings,
      Lemmas(submit_rename(cells.lemmas)),
      {
        ...start,
        cells,
      },
    );
  refused(result.historic, result.model.cells.lemmas);
};
let theorem_prelude_capture = () => {
  /* TheoremExerciseMode stitches Prelude twice (before Lemmas, and again
     stripped of theorems after Lemmas). Renaming Prelude's `a` to `b`
     must not silently capture `b` in the theorem (which resolved to Lemmas). */
  let start =
    TheoremExerciseMode.Model.of_spec(
      TheoremExercise.blank_spec(~title="test", ~module_name="test"),
    );
  let cells: TheoremExerciseMode.Model.cells = {
    prelude: CellEditor.Model.mk(editor_at_end("let a = 1 in a")),
    lemmas: CellEditor.Model.mk(editor_at_end("let b = 2 in b")),
    theorem: CellEditor.Model.mk(editor_at_end("b + 1")),
  };
  CodeWithStatics.StaticsDebounce.force_on_next := true;
  let model =
    TheoremExerciseMode.Update.calculate(
      ~settings=settings.core,
      ~autoprobe_mode=Off,
      ~is_edited=true,
      ~schedule_action=_ => (),
      {
        ...start,
        cells,
      },
    );
  let result =
    TheoremExerciseMode.Update.update(
      ~settings={
        ...settings,
        instructor_mode: true,
      },
      Prelude(submit_rename(model.cells.prelude)),
      model,
    );
  refused(result.historic, result.model.cells.prelude);
};
/* Both views of a student's tests should agree with a fresh check of
   their own program, whichever view applied the rename. */
let renamed_tests = pos => {
  let start = code_exercise();
  let editors = {
    ...start.editors,
    prelude: editor_at_end("0"),
    your_impl: editor_at_end("0"),
    your_tests: {
      ...start.editors.your_tests,
      tests: editor_at_end("let a = 1 in a"),
    },
  };
  let cells =
    CodeExercise.stitch_term(editors)
    |> CodeExercise.map_stitched((_, item: CodeExercise.TermItem.t) =>
         checked_cell(item.editor, item.term)
       );
  let result =
    CodeExerciseMode.Update.update(
      ~settings,
      ~schedule_action=_ => (),
      Editor(pos, submit_rename(CodeExercise.get_stitched(pos, cells))),
      {
        ...start,
        editors,
        cells,
      },
    );
  check(bool, "rename succeeded", true, result.historic);
  let now = CodeExercise.stitch_term(result.model.editors);
  List.iter(
    [CodeExercise.YourTestsTesting, YourTestsValidation],
    ~f=view => {
      let item = CodeExercise.get_stitched(view, now);
      let fresh =
        CachedStatics.init(
          ~settings=settings.core,
          ~is_dynamic_term=false,
          ~root=item.editor.root,
          ~stitch=_ => item.term,
          item.editor.state.zipper,
        );
      let cell = CodeExercise.get_stitched(view, result.model.cells);
      let actual = cell.editor.statics;
      let text = (s: CachedStatics.t) =>
        Option.value_exn(s.completion).source
        |> Printer.of_segment(~holes="?", ~refractors=[]);
      check(
        string,
        "renamed in both programs",
        "let b = 1 in b",
        text(fresh),
      );
      check(
        string,
        "same completion as a fresh check",
        text(fresh),
        text(actual),
      );
      check(
        bool,
        "same source as the checked program",
        true,
        Poly.equal(cell.editor.editor.state.zipper, item.editor.state.zipper),
      );
      let target = stats =>
        Rename.target(stats.CachedStatics.info_map, item.editor.state.zipper)
        |> Result.ok_or_failwith;
      let want = target(fresh);
      let got = target(actual);
      check(string, "same name", want.name, got.name);
      check(
        bool,
        "same definition and uses",
        true,
        Util.Id.equal(want.site, got.site)
        && Util.Id.Set.equal(want.ids, got.ids),
      );
    },
  );
};

let derivation_rename = () => {
  let start =
    DerivationExerciseMode.Model.of_spec(
      ~settings=(),
      ~instructor_mode=true,
      DerivationExercise.blank_spec(~title="test", ~module_name="test"),
    );
  let editors = {
    ...start.editors,
    prelude,
    setup: editor_at_end("a + 1"),
  };
  let cells =
    DerivationExercise.stitch_term(editors)
    |> DerivationExercise.map_stitched(
         (_, item: DerivationExercise.TermItem.t) =>
         checked_cell(item.editor, item.term)
       );
  let result =
    DerivationExerciseMode.Update.update(
      ~settings={
        ...settings,
        instructor_mode: true,
      },
      ~scratch_mode=false,
      ~schedule_action=(),
      Editor(Prelude, submit_rename(cells.prelude)),
      {
        ...start,
        editors,
        cells,
      },
    );
  refused(result.historic, result.model.cells.prelude);
};

/* The implementation's own cell sees the student's tests. A different
   stitched program sees the hidden ones. Check both directions of capture. */
let exercise_rename = (hidden, allowed) => {
  let start = code_exercise();
  let impl = editor_at_end("let a = 1 in a");
  let editors = {
    ...start.editors,
    your_impl: impl,
    hidden_tests: {
      ...start.editors.hidden_tests,
      tests: editor_at_end(hidden),
    },
  };
  let cells =
    CodeExercise.stitch_term(editors)
    |> CodeExercise.map_stitched((_, item: CodeExercise.TermItem.t) =>
         checked_cell(item.editor, item.term)
       );
  let model = {
    ...start,
    editors,
    cells,
  };
  let result =
    CodeExerciseMode.Update.update(
      ~settings,
      ~schedule_action=_ => (),
      Editor(YourImpl, submit_rename(cells.user_impl)),
      model,
    );
  if (allowed) {
    let edited = result.model.cells.user_impl.editor;
    check(
      bool,
      "the two views share the check",
      true,
      phys_equal(
        edited.statics.info_map,
        result.model.cells.user_tests.editor.statics.info_map,
      ),
    );
    let page =
      CodeWithStatics.Update.calculate(
        ~settings=settings.core,
        ~is_edited=true,
        ~statics_mode=Force,
        ~stitch=_ => fail("checked twice"),
        ~dynamics=Language.Dynamics.Map.empty,
        ~run=Unsettled,
        ~is_dynamic_term=false,
        edited,
      );
    check(
      bool,
      "page used the check",
      true,
      phys_equal(page.statics.info_map, edited.statics.info_map),
    );
  };
  check(bool, "one edit only on success", allowed, result.historic);
  check(
    bool,
    "refusal stays in the field",
    !allowed,
    Option.exists(result.model.cells.user_impl.editor.rename, ~f=r =>
      Option.is_some(r.error)
    ),
  );
  check(
    string,
    "implementation",
    allowed ? "let b = 1 in b" : "let a = 1 in a",
    Zipper.zip(result.model.editors.your_impl.state.zipper)
    |> Printer.of_segment(~holes="?", ~refractors=[]),
  );
};

let tests = (
  "ReadOnlyCells",
  [
    test_case("reset closes only its own draft", `Quick, reset_rename),
    test_case("renaming preserves a tutorial test", `Quick, tutorial_rename),
    test_case("renaming preserves a theorem", `Quick, theorem_rename),
    test_case("theorem prelude capture", `Quick, theorem_prelude_capture),
    test_case("rename from student tests reaches validation", `Quick, () =>
      renamed_tests(YourTestsTesting)
    ),
    test_case("rename from validation reaches student tests", `Quick, () =>
      renamed_tests(YourTestsValidation)
    ),
    test_case(
      "renaming preserves a derivation setup",
      `Quick,
      derivation_rename,
    ),
    test_case(
      "renaming in an exercise preserves the other cells",
      `Quick,
      () => {
        exercise_rename("0", true);
        exercise_rename("a", false);
        exercise_rename("b", false);
      },
    ),
    test_case(
      "Worker answers reach read-only and prove-only cells",
      `Quick,
      test_answers,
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
  ]
  @ EveryCell.tests
  @ Probes.tests
  @ Projectors.tests,
);
