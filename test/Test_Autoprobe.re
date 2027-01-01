/* Auto-probe target selection (AutoProbePerform.toplevel_def_body_id). Input
 * carries a `¦` caret marker; each test checks the probed expression's text
 * ("<none>" if no probe is placed). */
open Alcotest;
open Haz3lcore;
open Language;
open Poly;

let probed_str = (z: Zipper.t): string => {
  let root_segment = Zipper.unselect_and_zip(z);
  let MakeTerm.{ term, _ } = MakeTerm.go(root_segment);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  switch (AutoProbePerform.current_toplevel_def(info_map, z)) {
  | None => "<none>"
  | Some(id) =>
    let syntax = CachedSyntax.mk(~info_map, ~dyn_map=Id.Map.empty, z);
    switch (TermData.segment(id, syntax.term_data)) {
    | Some(seg) => Printer.of_segment(~holes=" ", seg)
    | None => "<id not in term_data: " ++ Id.to_string(id) ++ ">"
    };
  };
};

let auto = (~name, ~input, ~probed) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = Test_Indication.(mk(input) |> perform(Zipper.init()));
      check(
        testable(Fmt.string, String.equal),
        probed,
        probed,
        probed_str(z),
      );
    },
  );

let param_anchor_str = (z: Zipper.t): string => {
  let root_segment = Zipper.unselect_and_zip(z);
  let MakeTerm.{ term, _ } = MakeTerm.go(root_segment);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  switch (AutoProbePerform.current_toplevel_def(info_map, z)) {
  | None => "<no def>"
  | Some(def_id) =>
    switch (ProbePerform.function_sugar_param_anchors(info_map, def_id)) {
    | [] => "<none>"
    | ids =>
      let syntax = CachedSyntax.mk(~info_map, ~dyn_map=Id.Map.empty, z);
      ids
      |> List.map(~f=id =>
           switch (TermData.segment(id, syntax.term_data)) {
           | Some(seg) => Printer.of_segment(~holes=" ", seg)
           | None => "<id not in term_data>"
           }
         )
      |> String.concat(~sep=" | ");
    }
  };
};

let param = (~name, ~input, ~param) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = Test_Indication.(mk(input) |> perform(Zipper.init()));
      check(
        testable(Fmt.string, String.equal),
        param,
        param,
        param_anchor_str(z),
      );
    },
  );

let basic_let_tests = [
  auto(
    ~name="cursor in let body (single line) probes body",
    ~input="let x = 5 in ¦x + 1",
    ~probed="x + 1",
  ),
  auto(
    ~name="cursor in def probes def",
    ~input="let x = ¦5 in x + 1",
    ~probed="5",
  ),
  auto(
    ~name="cursor on pat probes def",
    ~input="let ¦x = 5 in x + 1",
    ~probed="5",
  ),
  auto(
    ~name="cursor on `in` keyword probes def",
    ~input="let x = 5 ¦in x + 1",
    ~probed="5",
  ),
  auto(
    ~name="cursor after `in ` then space then body probes body",
    ~input="let x = 5 in ¦ x + 1",
    ~probed="x + 1",
  ),
];

let nested_let_tests = [
  auto(
    ~name="cursor in innermost body of nested let probes that body",
    ~input="let x = 5 in let y = 2 in ¦x + y",
    ~probed="x + y",
  ),
  auto(
    ~name="cursor in middle let's def probes that def",
    ~input="let x = 5 in let y = ¦2 in x + y",
    ~probed="2",
  ),
  auto(
    ~name="cursor on `let` of second let probes second let's def",
    ~input="let x = 5 in ¦let y = 2 in x + y",
    ~probed="2",
  ),
];

let seq_tests = [
  auto(
    ~name="cursor in e1 of seq probes e1",
    ~input="¦foo(); bar()",
    ~probed="foo()",
  ),
  auto(
    ~name="cursor on `;` probes e1",
    ~input="foo()¦; bar()",
    ~probed="foo()",
  ),
  auto(
    ~name="cursor in e2 of seq probes e2",
    ~input="foo(); ¦bar()",
    ~probed="bar()",
  ),
];

let bare_expression_tests = [
  auto(
    ~name="cursor on bare expression probes it",
    ~input="¦1 + 2",
    ~probed="1 + 2",
  ),
];

/* fn-def sugar reuses the surface Let's id, duplicating it in the ancestor
 * chain — used to mis-target the fn body. Guards the dedup_adjacent workaround
 * in AutoProbePerform.toplevel_def_body_id. */
let function_sugar_tests = [
  auto(
    ~name="sugar: cursor in let body probes let body (not the function body)",
    ~input="let f(x: Int): Int = x + 1 in ¦f(5)",
    ~probed="f(5)",
  ),
  auto(
    ~name="sugar: cursor in function body probes function body",
    ~input="let f(x: Int): Int = ¦x + 1 in f(5)",
    ~probed="x + 1",
  ),
  auto(
    ~name="sugar inside let-body call probes let body",
    ~input="let f(x: Int): Int = x + 1 in f¦(5)",
    ~probed="f(5)",
  ),
  auto(
    ~name="sugar no return type: cursor in let body probes let body",
    ~input="let f(x: Int) = x + 1 in ¦f(5)",
    ~probed="f(5)",
  ),
  auto(
    ~name="sugar no return type: cursor in function body probes function body",
    ~input="let f(x: Int) = ¦x + 1 in f(5)",
    ~probed="x + 1",
  ),
];

let tyalias_tests = [
  auto(
    ~name="cursor in tyalias body probes body (transparent)",
    ~input="type T = Int in ¦x + 1",
    ~probed="x + 1",
  ),
  auto(
    ~name="cursor in tyalias type does not probe",
    ~input="type T = ¦Int in x + 1",
    ~probed="<none>",
  ),
];

/* fn-def sugar anchors the param pattern separately
 * (function_sugar_param_anchors) so params probe on the header line. */
let param_anchor_tests = [
  param(
    ~name="sugar one-line: param anchor is the param tuple",
    ~input="let f(x: Int, y: Int): Int = ¦x + y in f(1, 2)",
    ~param="x: Int, y: Int",
  ),
  param(
    ~name="sugar no return type: param anchor is the param",
    ~input="let f(x: Int) = ¦x + 1 in f(1)",
    ~param="x: Int",
  ),
  param(
    ~name="curried sugar: one param anchor per argument group",
    ~input="let f(x: Int)(y: Int): Int = ¦x + y in f(1)(2)",
    ~param="x: Int | y: Int",
  ),
  param(
    ~name="sugar: cursor in let body still resolves param anchor",
    ~input="let f(x: Int): Int = x + 1 in ¦f(5)",
    ~param="<none>",
  ),
  param(
    ~name="plain let: no param anchor",
    ~input="let x = ¦5 in x + 1",
    ~param="<none>",
  ),
  param(
    ~name="bare expression: no param anchor",
    ~input="¦1 + 2",
    ~param="<none>",
  ),
];

/* Mirrors step_into_call_stack. Regression: sugar defs resolved to
   "<no body>" because Pat.bindings dropped the function name. */
let step_into_resolution = (~fn: string, program: string): (string, string) => {
  let zipper =
    switch (Parser.to_zipper(~root=Exp, program)) {
    | Some(z) => z
    | None => fail("parse: " ++ program)
    };
  let root_segment = Zipper.unselect_and_zip(zipper);
  let MakeTerm.{ term, _ } = MakeTerm.go(root_segment);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let syntax = CachedSyntax.mk(~info_map, ~dyn_map=Id.Map.empty, zipper);
  let render = id =>
    switch (TermData.segment(id, syntax.term_data)) {
    | Some(seg) => Printer.of_segment(~holes=" ", seg)
    | None => "<not-in-syntax>"
    };
  let binding_id =
    Id.Map.fold(info_map, ~init=None, ~f=(~key as _id, ~data as info, acc) =>
      switch (acc, info) {
      | (Some(_), _) => acc
      | (
          None,
          Info.InfoExp({ user_term: { term: Ap(_, fexpr, _), _ }, _ }),
        ) =>
        switch (IdTagged.term_of(fexpr)) {
        | Var(n) when n == fn =>
          Statics.Map.lookup(IdTagged.rep_id(fexpr), info_map)
          |> Option.bind(~f=Info.get_binding_site)
        | _ => None
        }
      | _ => acc
      }
    );
  switch (binding_id) {
  | None => ("<no binding>", "<no binding>")
  | Some(bid) =>
    switch (
      Statics.Map.enclosing_let_of_binding(~statics=info_map, ~binding_id=bid)
    ) {
    | None => ("<no body>", "<no body>")
    | Some(body_id) =>
      let param =
        switch (ProbePerform.function_sugar_param_anchors(info_map, body_id)) {
        | [] => "<none>"
        | ps => ps |> List.map(~f=render) |> String.concat(~sep=" | ")
        };
      (render(body_id), param);
    }
  };
};

let step_into = (~name, ~fn, ~program, ~body, ~param) =>
  test_case(
    name,
    `Quick,
    () => {
      let (b, p) = step_into_resolution(~fn, program);
      check(testable(Fmt.string, String.equal), "body", body, b);
      check(testable(Fmt.string, String.equal), "param", param, p);
    },
  );

let step_into_tests = [
  step_into(
    ~name="sugar: resolves body + params",
    ~fn="f",
    ~program="let f(x: Int, y: Int): Int = x + y in f(1, 2)",
    ~body="x + y",
    ~param="x: Int, y: Int",
  ),
  step_into(
    ~name="sugar no return type: resolves body + param",
    ~fn="f",
    ~program="let f(x: Int) = x + 1 in f(2)",
    ~body="x + 1",
    ~param="x: Int",
  ),
  step_into(
    ~name="curried sugar: resolves body + every param group",
    ~fn="f",
    ~program="let f(x: Int)(y: Int): Int = x + y in f(1)(2)",
    ~body="x + y",
    ~param="x: Int | y: Int",
  ),
  step_into(
    ~name="sugar: call nested under another let still resolves",
    ~fn="f",
    ~program="let f(x: Int): Int = x + 1 in let g = 5 in f(g)",
    ~body="x + 1",
    ~param="x: Int",
  ),
  step_into(
    ~name="fun literal: resolves Fun def body, no sugar param anchor",
    ~fn="f",
    ~program="let f = fun (x: Int, y: Int) -> x + y in f(1, 2)",
    ~body="fun (x: Int, y: Int) -> x + y",
    ~param="<none>",
  ),
];

/* "All" mode: one root multiprobe expands to a probe per source row across
 * the whole program. Unlike Test_MultiProbe, which narrows via
 * target_subterm_ids (covering only the first definition). */
let all_probed_strs = (program: string): list(string) => {
  let zipper =
    switch (Parser.to_zipper(~root=Exp, program)) {
    | Some(z) => z
    | None => fail("parse: " ++ program)
    };
  let root_segment = Zipper.unselect_and_zip(zipper);
  let MakeTerm.{ term, _ } = MakeTerm.go(root_segment);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let syntax = CachedSyntax.mk(~info_map, ~dyn_map=Id.Map.empty, zipper);
  switch (AutoProbePerform.program_root_id(syntax)) {
  | None => []
  | Some(root_id) =>
    ProbeTargets.ids_from_term(~syntax, ~info_map, root_id)
    |> List.filter_map(~f=id =>
         switch (TermData.segment(id, syntax.term_data)) {
         | Some(seg) => Some(Printer.of_segment(~holes=" ", seg))
         | None => None
         }
       )
  };
};

let all = (~name, ~input, ~probed: list(string)) =>
  test_case(name, `Quick, () =>
    check(list(string), name, probed, all_probed_strs(input))
  );

let all_mode_tests = [
  all(
    ~name="let-chain: one probe per definition + final body",
    ~input="let x = 1 in\nlet y = x + 2 in\nx + y",
    ~probed=["1", "x + 2", "x + y"],
  ),
  all(
    ~name="sequence: each component, function body not the fun value",
    ~input="let f = fun x -> x + 1 in\nf(1);\nf(2)",
    ~probed=["x + 1", "f(1)", "f(2)"],
  ),
  all(
    ~name="bare expression: single probe on the whole expression",
    ~input="1 + 2",
    ~probed=["1 + 2"],
  ),
  all(
    ~name="multi-line def: header pattern, def value, final body",
    ~input="let n =\n  1 + 2 in\nn",
    ~probed=["n", "1 + 2", "n"],
  ),
];

/* What the cell samples with probe_all on (CachedStatics.targets) */
let probe_all_settings = probe_all => {
  let base = Web.Settings.Model.init;
  {
    ...base,
    core: {
      ...base.core,
      probe_all,
    },
  };
};

let calculate_cell =
    (
      ~probe_all=true,
      ~autoprobe_mode=?,
      ~is_edited,
      ~statics_mode=Web.StaticsMode.Normal,
      cell,
    ) =>
  Web.CellEditor.Update.calculate(
    ~settings=probe_all_settings(probe_all).core,
    ~autoprobe_mode?,
    ~is_edited,
    ~statics_mode,
    ~queue_worker=None,
    ~stitch=Fn.id,
    cell,
  );

let cell_of = (input: string): Web.CellEditor.Model.t =>
  Test_Indication.(mk(input) |> perform(Zipper.init()))
  |> Editor.Model.mk(~root=Exp)
  |> Web.CellEditor.Model.mk;

let targets_of = (cell: Web.CellEditor.Model.t): Sample.targets =>
  cell.editor.statics.targets;

let fresh_targets = (~probe_all, cell: Web.CellEditor.Model.t): Sample.targets =>
  CachedStatics.init(
    ~settings=probe_all_settings(probe_all).core,
    ~is_dynamic_term=false,
    ~stitch=Fn.id,
    ~root=Exp,
    cell.editor.editor.state.zipper,
  ).
    targets;

let check_targets = (name, expected, actual) =>
  check(
    bool,
    name,
    true,
    Id.Map.equal(Sample.equal_capture_spec, expected, actual),
  );

let update_cell = (~probe_all, command, cell) =>
  Web.CellEditor.Update.update(
    ~settings=probe_all_settings(probe_all),
    ~mode=Editable,
    MainEditor(command),
    cell,
  ).
    model;

let perform_cell = (~probe_all=true, a: Action.t, cell) =>
  update_cell(~probe_all, Perform(a), cell);

/* INPUT analyzed, then KEYS typed before the pause that statics waits for */
let typed_and_waiting = (~probe_all=true, input: string, keys: list(string)) => {
  let loaded = cell_of(input) |> calculate_cell(~probe_all, ~is_edited=true);
  let waiting =
    List.fold(keys, ~init=loaded, ~f=(cell, key) =>
      cell
      |> perform_cell(~probe_all, Insert(key))
      |> calculate_cell(~probe_all, ~is_edited=true, ~statics_mode=Defer)
    );
  (loaded, waiting);
};

/* ⌘E on a term typed since statics last ran: statics catches up first, or
   nothing is known of the term and no probe is placed. A caret move still
   waits. */
let probe_on_new_term = (~probe_all, ()) => {
  let (_, waiting) =
    typed_and_waiting(~probe_all, "let x = 1 in x¦", ["+", "3"]);
  let step = (a, cell) =>
    cell
    |> perform_cell(~probe_all, a)
    |> calculate_cell(
         ~probe_all,
         ~is_edited=Action.is_edit(a),
         ~statics_mode=Defer,
       );
  let moved =
    waiting
    |> step(Move(Local(Left, ByChar)))
    |> step(Move(Local(Right, ByChar)));
  check(
    bool,
    "a caret move does not run statics",
    true,
    phys_equal(
      waiting.editor.statics.info_map,
      moved.editor.statics.info_map,
    ),
  );
  let probed = step(Probe(ToggleManual), moved);
  check(
    int,
    "a probe was placed",
    1,
    List.length(probed.editor.editor.state.zipper.refractors.manuals),
  );
};

/* What the context menu shows */
let menu_text = (cell: Web.CellEditor.Model.t): string => {
  let { editor, statics, context_menu, _ }: Web.CodeWithStatics.Model.t =
    cell.editor;
  Web.ContextMenu.view(
    ~takes=_ => true,
    ~inject=_ => Virtual_dom.Vdom.Effect.Ignore,
    ~inject_menu=_ => Virtual_dom.Vdom.Effect.Ignore,
    ~syntax=editor.syntax,
    ~info_map=statics.info_map,
    ~elaborated=statics.elaborated,
    ~font_metrics=Web.FontMetrics.init,
    ~model=context_menu,
    editor.state.zipper,
  )
  |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn
  |> Virtual_dom_test_helpers.Node_helpers.inner_text;
};

/* The right click toggles the menu. Opened on a term typed since statics
   last ran, it offers what it would after the pause. */
let menu_on_new_term = (~probe_all, ()) => {
  let (_, waiting) =
    typed_and_waiting(~probe_all, "let x = 1 in x¦", ["+", "3"]);
  let toggle = update_cell(~probe_all, ContextMenu(Toggle));
  let after_pause =
    waiting
    |> calculate_cell(~probe_all, ~is_edited=false, ~statics_mode=Force)
    |> toggle
    |> menu_text;
  check(
    bool,
    "there is a probe to add",
    true,
    String.is_substring(after_pause, ~substring="Add probe"),
  );
  let opened = toggle(waiting);
  check(string, "the same within it", after_pause, menu_text(opened));
  let closed = toggle(opened);
  check(
    bool,
    "toggled again, closed",
    false,
    Web.CodeWithStatics.Model.context_menu_is_open(closed.editor),
  );
};

/* Run the same command on the same edit, with the pause on just one side.
   Compare before the next calculate: it could cover up a missed refresh. */
let edited = source => {
  let (text, after) = Test_Editing.split_one_caret(source);
  let col = List.length(Token.to_list(text)) - after;
  cell_of("¦")
  |> calculate_cell(~probe_all=false, ~is_edited=true)
  |> perform_cell(~probe_all=false, Paste(text))
  |> calculate_cell(~probe_all=false, ~is_edited=true, ~statics_mode=Defer)
  |> perform_cell(~probe_all=false, Test_Editing.move_point(~col, ()));
};

/* Before the next calculate, the command must have caught up and have
   the same observable result as after a pause. */
let check_command_result =
    (name, expected: Web.CellEditor.Model.t, actual: Web.CellEditor.Model.t) => {
  let a = expected.editor.editor.state.zipper;
  let b = actual.editor.editor.state.zipper;
  let point = z => Zipper.Caret.point(CachedSyntax.init(z).measured, z);
  let menu = (cell: Web.CellEditor.Model.t) =>
    Web.CodeEditable.Model.context_menu_is_open(cell.editor)
      ? Some(menu_text(cell)) : None;
  check(bool, name ++ " refreshed", false, actual.editor.statics.outdated);
  check(
    string,
    name ++ " text",
    Printer.of_zipper(a),
    Printer.of_zipper(b),
  );
  check(bool, name ++ " caret", true, point(a) == point(b));
  check(
    bool,
    name ++ " selection",
    true,
    Printer.selected_text(a) == Printer.selected_text(b),
  );
  check(
    bool,
    name ++ " probes",
    true,
    Refractors.equal(a.refractors, b.refractors),
  );
  check(
    option(string),
    name ++ " buffer",
    TyDi.get_unparsed_buffer(a),
    TyDi.get_unparsed_buffer(b),
  );
  check(option(string), name ++ " menu", menu(expected), menu(actual));
};

let compare_actions = (cell: Web.CellEditor.Model.t, commands) => {
  let paused =
    calculate_cell(
      ~probe_all=false,
      ~is_edited=false,
      ~statics_mode=Force,
      cell,
    );
  check(bool, "still waiting", true, cell.editor.statics.outdated);
  check(bool, "pause caught up", false, paused.editor.statics.outdated);
  List.iter(
    commands,
    ~f=(command: Web.CodeEditable.Update.t) => {
      let name = Web.CodeEditable.Update.show(command);
      let run = update_cell(~probe_all=false, command);
      let expected = run(paused);
      let actual =
        switch (run(cell)) {
        | x => x
        | exception (Action.Failure.Exception(err)) =>
          fail(
            name ++ " failed before the pause: " ++ Action.Failure.show(err),
          )
        };
      check_command_result(name, expected, actual);
    },
  );
};

let probes_before_pause = () => {
  let body = edited("let f = fun x -> x ¦* 10 in f(1)");
  compare_actions(
    body,
    [
      Perform(Probe(ToggleManual)),
      Perform(Probe(ToggleAuto)),
      Perform(Probe(ToggleStatics)),
      Perform(Select(Term(Current))),
      Perform(Select(Smart(2, Right))),
      ContextMenu(Toggle),
    ],
  );
  let call = edited("let f(x) = x + 1 in f(1)¦");
  let id =
    Option.value_exn(Indicated.index(call.editor.editor.state.zipper));
  let frame: CallStack.frame = {
    id,
    name: Some("f"),
    fn_def_id: None,
  };
  compare_actions(
    call,
    [Perform(Probe(Pin([id]))), Perform(Probe(StepInto([], frame)))],
  );
};

let commands_before_pause = () => {
  compare_actions(
    edited("let x = 1 in x¦"),
    [
      Perform(Move(Goal(BindingSiteOfIndicatedVar))),
      ContextMenu(Open),
      DebugConsole("F9"),
    ],
  );
  compare_actions(
    edited("¦1 + missing"),
    [Perform(Move(Goal(NextProblem(Right)))), TAB],
  );
  compare_actions(
    edited("let x : String = ¦? in x"),
    [Perform(Introduce)],
  );
  compare_actions(
    edited("let abcd = 1 in abc¦"),
    [Perform(Buffer(Set(TyDi)))],
  );
  compare_actions(
    edited("1 + 2¦")
    |> perform_cell(~probe_all=false, Buffer(Set(LLM("3")))),
    [Perform(Buffer(Accept)), TAB],
  );
  /* Unparsed TyDi acceptance consults current label info to add backticks. */
  let with_spaced_label = {
    let cell = edited("let m : (`ab cd`=Int) = (`ab cd`=1) in m.ab¦");
    let paused =
      calculate_cell(
        ~probe_all=false,
        ~is_edited=false,
        ~statics_mode=Force,
        cell,
      );
    let z = cell.editor.editor.state.zipper;
    let z =
      Buffer.set_tydi_buffer(
        Indicated.ci_for_completion(z, paused.editor.statics.info_map),
        z,
      );
    {
      ...cell,
      editor: {
        ...cell.editor,
        editor: {
          ...cell.editor.editor,
          state: {
            ...cell.editor.editor.state,
            zipper: z,
          },
          syntax: CachedSyntax.init(z),
        },
      },
    };
  };
  check(
    option(string),
    "TyDi suffix for spaced label",
    Some(" cd"),
    TyDi.get_unparsed_buffer(with_spaced_label.editor.editor.state.zipper),
  );
  compare_actions(with_spaced_label, [Perform(Buffer(Accept)), TAB]);
  List.iter(
    [Web.CodeEditable.Update.Perform(Buffer(Accept)), TAB],
    ~f=command => {
      let accepted =
        update_cell(~probe_all=false, command, with_spaced_label);
      check(
        string,
        Web.CodeEditable.Update.show(command) ++ " backticked label",
        "let m : (`ab cd`=Int) = (`ab cd`=1) in m.`ab cd`",
        Printer.of_zipper(accepted.editor.editor.state.zipper),
      );
    },
  );
};

/* Only elaboration supplies the labels required by Table. */
let table_before_pause = () => {
  compare_actions(
    edited("let t : [(a=Int, b=Int)] = [(1, 2)]¦ in t"),
    [Perform(Project(SetIndicated(Specific(Table))))],
  );
};

/* Unlike the per-term ToggleAuto, the global switch acts at calculate. */
let auto_before_pause = () => {
  open Web;
  let loaded =
    cell_of("let x = 1 in\n¦x")
    |> calculate_cell(~probe_all=false, ~autoprobe_mode=Off, ~is_edited=true);
  let waiting =
    loaded
    |> perform_cell(~probe_all=false, Paste("let y = x + 2 in\n"))
    |> calculate_cell(
         ~probe_all=false,
         ~autoprobe_mode=Off,
         ~is_edited=true,
         ~statics_mode=Defer,
       );
  let page = OneLessonPage.first();
  let toggle_autoprobe = () =>
    Page.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action=_ => (),
      Globals(Set(AutoprobeMode)),
      page,
    );
  check(
    bool,
    "Auto Probe starts off",
    true,
    page.globals.settings.autoprobe_mode == AutoProbe.Off,
  );
  check(bool, "pending edit", true, waiting.editor.statics.outdated);
  /* Expected: refresh the pending edit with Auto Probe off, then toggle on. */
  let paused =
    calculate_cell(
      ~probe_all=false,
      ~autoprobe_mode=Off,
      ~is_edited=false,
      ~statics_mode=Force,
      waiting,
    );
  check(bool, "pause caught up", false, paused.editor.statics.outdated);
  let toggled_after_pause = toggle_autoprobe();
  check(
    bool,
    "toggle turns Auto Probe to All",
    true,
    toggled_after_pause.model.globals.settings.autoprobe_mode == AutoProbe.All,
  );
  let expected =
    calculate_cell(
      ~probe_all=false,
      ~autoprobe_mode=
        toggled_after_pause.model.globals.settings.autoprobe_mode,
      ~is_edited=toggled_after_pause.is_edit,
      ~statics_mode=Normal,
      paused,
    )
    |> targets_of;
  check(
    int,
    "every line including the new one has a probe",
    3,
    Id.Map.length(expected),
  );
  /* Actual: toggle directly on the pending edit without pausing first. */
  CodeWithStatics.StaticsDebounce.force_on_next := false;
  let toggled = toggle_autoprobe();
  let mode =
    CodeWithStatics.StaticsDebounce.consume(
      ~is_edited=toggled.is_edit, ~schedule_refresh=() =>
      ()
    );
  check(bool, "refresh on this calculation", true, mode == StaticsMode.Force);
  let actual_cell =
    calculate_cell(
      ~probe_all=false,
      ~autoprobe_mode=toggled.model.globals.settings.autoprobe_mode,
      ~is_edited=toggled.is_edit,
      ~statics_mode=mode,
      waiting,
    );
  check(bool, "toggle caught up", false, actual_cell.editor.statics.outdated);
  check_targets(
    "Auto Probe sees the new line",
    expected,
    targets_of(actual_cell),
  );
};

let pause_tests = [
  test_case(
    "project an implicitly labeled table before the pause",
    `Quick,
    table_before_pause,
  ),
  test_case(
    "global Auto Probe before the pause",
    `Quick,
    () => {
      let force = Web.CodeWithStatics.StaticsDebounce.force_on_next;
      let previous = force^;
      force := false;
      Exn.protect(~f=auto_before_pause, ~finally=() => force := previous);
    },
  ),
  test_case(
    "probes before and after the pause agree",
    `Quick,
    probes_before_pause,
  ),
  test_case(
    "commands before and after the pause agree",
    `Quick,
    commands_before_pause,
  ),
  test_case(
    "a probe on a term typed before the pause",
    `Quick,
    probe_on_new_term(~probe_all=false),
  ),
  test_case(
    "the same with probe_all on",
    `Quick,
    probe_on_new_term(~probe_all=true),
  ),
  test_case(
    "the context menu on a term typed before the pause",
    `Quick,
    menu_on_new_term(~probe_all=false),
  ),
  test_case(
    "the same menu with probe_all on",
    `Quick,
    menu_on_new_term(~probe_all=true),
  ),
];

let probe_all_tests = [
  test_case(
    "new code is a target after the pause in typing",
    `Quick,
    () => {
      let (loaded, waiting) =
        typed_and_waiting("let x = 1 in x¦", ["+", "3"]);
      check_targets(
        "the same while statics waits",
        targets_of(loaded),
        targets_of(waiting),
      );
      let refreshed =
        calculate_cell(~is_edited=false, ~statics_mode=Force, waiting);
      check(
        bool,
        "more after the pause",
        true,
        Id.Map.length(targets_of(refreshed))
        > Id.Map.length(targets_of(loaded)),
      );
      check_targets(
        "all of the new program",
        fresh_targets(~probe_all=true, refreshed),
        targets_of(refreshed),
      );
    },
  ),
  test_case(
    "a probe placed before the pause does not wait for it",
    `Quick,
    () => {
      let (_, waiting) = typed_and_waiting("let x = 1¦ in x", ["2"]);
      let probed =
        waiting
        |> perform_cell(Probe(ToggleManual))
        |> calculate_cell(~is_edited=true, ~statics_mode=Defer);
      check(
        int,
        "a probe was placed",
        1,
        Id.Map.length(probed.editor.statics.probe_ids),
      );
      check(
        bool,
        "statics ran for it",
        false,
        phys_equal(
          waiting.editor.statics.info_map,
          probed.editor.statics.info_map,
        ),
      );
    },
  ),
  test_case(
    "switching probe_all changes the targets without an edit",
    `Quick,
    () => {
      let off =
        cell_of("let x = 1 in x + 2¦")
        |> calculate_cell(~probe_all=false, ~is_edited=true);
      check(int, "none when off", 0, Id.Map.length(targets_of(off)));
      let on = calculate_cell(~is_edited=false, off);
      check_targets(
        "every term when on",
        fresh_targets(~probe_all=true, on),
        targets_of(on),
      );
      let off = calculate_cell(~probe_all=false, ~is_edited=false, on);
      check(int, "none when off again", 0, Id.Map.length(targets_of(off)));
    },
  ),
];

let tests = [
  ("Autoprobe.All", all_mode_tests),
  ("Autoprobe.ProbeAll", probe_all_tests),
  ("Autoprobe.Pause", pause_tests),
  ("Autoprobe.BasicLet", basic_let_tests),
  ("Autoprobe.ParamAnchor", param_anchor_tests),
  ("Autoprobe.StepInto", step_into_tests),
  ("Autoprobe.NestedLet", nested_let_tests),
  ("Autoprobe.Seq", seq_tests),
  ("Autoprobe.FunctionSugar", function_sugar_tests),
  ("Autoprobe.BareExpression", bare_expression_tests),
  ("Autoprobe.TyAlias", tyalias_tests),
];
