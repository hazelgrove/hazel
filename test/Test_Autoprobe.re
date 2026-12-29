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
    let syntax =
      CachedSyntax.mk(
        ~show_implicit_quantifiers=true,
        ~info_map,
        ~dyn_map=Id.Map.empty,
        z,
      );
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
      let syntax =
        CachedSyntax.mk(
          ~show_implicit_quantifiers=true,
          ~info_map,
          ~dyn_map=Id.Map.empty,
          z,
        );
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
  let syntax =
    CachedSyntax.mk(
      ~show_implicit_quantifiers=true,
      ~info_map,
      ~dyn_map=Id.Map.empty,
      zipper,
    );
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

/* The syntax that each call in [program] records as the definition of what it
   calls, for all expressions probed. */
let called_definitions = (program: string): list(string) => {
  let zipper =
    switch (Parser.to_zipper(~root=Exp, program)) {
    | Some(z) => z
    | None => fail("parse: " ++ program)
    };
  let syntax = CachedSyntax.init(zipper);
  let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(zipper, ~root=Exp);
  let (info_map, elaborated) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let targets =
    Id.Map.filter_mapi(info_map, ~f=(~key as id, ~data as info) =>
      switch (info) {
      | InfoExp(_) =>
        Some(Sample.{ refs: Statics.Map.refs_in(info_map, id) })
      | InfoPat(_)
      | InfoTyp(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoLabel(_)
      | InfoMPat(_)
      | InfoDrv(_)
      | Secondary(_) => None
      }
    );
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(targets),
      ~env=Builtins.env_init,
      elaborated,
    );
  let ids =
    Id.Map.fold(
      EvaluatorState.get_probes(state),
      ~init=[],
      ~f=(~key as _, ~data as samples, ids) =>
      List.concat_map(samples, ~f=(sample: Sample.t) =>
        List.filter_map(sample.call_stack, ~f=(frame: CallStack.frame) =>
          frame.fn_def_id
        )
      )
      @ ids
    );
  List.map(ids, ~f=id =>
    switch (TermData.segment(id, syntax.term_data)) {
    | Some(seg) => Printer.of_segment(~holes="?", seg)
    | None => "nowhere"
    }
  )
  |> List.dedup_and_sort(~compare=String.compare);
};

let called_definition = (~name, ~program, ~definitions) =>
  test_case(name, `Quick, () =>
    check(list(string), program, definitions, called_definitions(program))
  );

let called_definition_tests = [
  called_definition(
    ~name="a value that is quantified implicitly",
    ~program="let xs : [a] = [] in xs@<Int>",
    ~definitions=["[]"],
  ),
  called_definition(
    ~name="a function that is quantified implicitly",
    ~program="let id : a -> a = fun x -> x in id@<Int>(1)",
    ~definitions=["fun x -> x"],
  ),
  called_definition(
    ~name="a recursive function that is quantified implicitly",
    ~program=
      "let last : [a] -> Int = fun x -> case x | [] => 0 | h :: t => last@<a>(t) end in last@<Int>([1])",
    ~definitions=["fun x -> case x | [] => 0 | h :: t => last@<a>(t) end"],
  ),
  called_definition(
    ~name="a written typfun and what is in it",
    ~program="let id = typfun a -> fun (x : a) -> x in id@<Int>(1)",
    ~definitions=["fun (x : a) -> x", "typfun a -> fun (x : a) -> x"],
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
  let syntax =
    CachedSyntax.mk(
      ~show_implicit_quantifiers=true,
      ~info_map,
      ~dyn_map=Id.Map.empty,
      zipper,
    );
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
    ~name="a function that is quantified implicitly: its body, too",
    ~input="let f = fun (x : a) -> x in\nlet g : a -> a = fun x -> x in\n1",
    ~probed=["x", "x", "1"],
  ),
  all(
    ~name="a function with a written typfun: its body, too",
    ~input="let f = typfun a -> fun (x : a) -> x in\n1",
    ~probed=["x", "1"],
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
      ~autoprobe_mode=AutoProbe.Off,
      ~is_edited,
      ~statics_mode=Web.StaticsMode.Normal,
      cell,
    ) =>
  Web.CellEditor.Update.calculate(
    ~settings=probe_all_settings(probe_all).core,
    ~autoprobe_mode,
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

let perform_cell = (~probe_all=true, a: Action.t, cell) =>
  Web.CellEditor.Update.update(
    ~settings=probe_all_settings(probe_all),
    MainEditor(Perform(a)),
    cell,
  ).
    model;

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
  let toggle = cell =>
    Web.CellEditor.Update.update(
      ~settings=probe_all_settings(probe_all),
      MainEditor(ContextMenu(Toggle)),
      cell,
    ).
      model;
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

let pause_tests = [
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

/* Turning Autoprobe on then off in a cell must clear every autoprobe-owned
   ephemeral probe and sync the syntax cache on the very same calculate frame. */
let autoprobe_off_clears_ephemerals = (~mode: AutoProbe.t, program: string) => {
  let loaded =
    cell_of(program) |> calculate_cell(~probe_all=false, ~is_edited=true);
  let on =
    calculate_cell(
      ~probe_all=false,
      ~autoprobe_mode=mode,
      ~is_edited=false,
      loaded,
    );
  let on_ephs = on.editor.editor.state.zipper.refractors.multis.ephemerals;
  check(
    bool,
    "autoprobe populated ephemerals",
    true,
    !Id.Map.is_empty(on_ephs),
  );
  let off =
    calculate_cell(
      ~probe_all=false,
      ~autoprobe_mode=Off,
      ~is_edited=false,
      on,
    );
  let z_off = off.editor.editor.state.zipper;
  check(
    int,
    "autoprobe_target cleared",
    0,
    List.length(z_off.refractors.autoprobe_target),
  );
  check(
    int,
    "multis.ids cleared",
    0,
    Id.Map.length(z_off.refractors.multis.ids),
  );
  check(
    int,
    "multis.ephemerals cleared on the same frame",
    0,
    Id.Map.length(z_off.refractors.multis.ephemerals),
  );
  check(
    int,
    "syntax.cached_ephemerals synced on the same frame",
    0,
    Id.Map.length(off.editor.editor.syntax.cached_ephemerals),
  );
};

let clear_autoprobe_tests = [
  test_case(
    "Autoprobe All -> Off clears all ephemerals on the same frame", `Quick, () =>
    autoprobe_off_clears_ephemerals(
      ~mode=All,
      "let x = 1 + 2 in\nlet y = x * 3 in\n¦x + y",
    )
  ),
  test_case(
    "Autoprobe Caret -> Off clears all ephemerals on the same frame",
    `Quick,
    () =>
    autoprobe_off_clears_ephemerals(
      ~mode=Caret,
      "let x = 1 + 2 in\nlet y = x * 3 in\n¦x + y",
    )
  ),
  test_case(
    "Autoprobe All -> Off preserves manual probes while clearing autoprobe ephemerals",
    `Quick,
    () => {
      let base =
        cell_of("let x = ¦1 + 2 in\nlet y = x * 3 in\nx + y")
        |> calculate_cell(~probe_all=false, ~is_edited=true)
        |> perform_cell(~probe_all=false, Probe(ToggleManual))
        |> calculate_cell(~probe_all=false, ~is_edited=true);
      check(
        int,
        "one manual probe placed",
        1,
        List.length(base.editor.editor.state.zipper.refractors.manuals),
      );
      let on =
        calculate_cell(
          ~probe_all=false,
          ~autoprobe_mode=All,
          ~is_edited=false,
          base,
        );
      check(
        bool,
        "autoprobe added extra ephemerals",
        true,
        !
          Id.Map.is_empty(
            on.editor.editor.state.zipper.refractors.multis.ephemerals,
          ),
      );
      let off =
        calculate_cell(
          ~probe_all=false,
          ~autoprobe_mode=Off,
          ~is_edited=false,
          on,
        );
      let z_off = off.editor.editor.state.zipper;
      check(
        int,
        "manual probe preserved",
        1,
        List.length(z_off.refractors.manuals),
      );
      check(
        int,
        "autoprobe ephemerals cleared",
        0,
        Id.Map.length(z_off.refractors.multis.ephemerals),
      );
    },
  ),
];

/* Manual/multi refractors must never point to dead ids absent from both
   syntax.term_data and Segment.IDs.all (which recurses into Fold projectors). */
let orphan_probe_tests = [
  test_case(
    "deleting a probed expression prunes its manual probe",
    `Quick,
    () => {
      let probed =
        cell_of("let x = 1 + ¦2 in x")
        |> calculate_cell(~probe_all=false, ~is_edited=true)
        |> perform_cell(~probe_all=false, Probe(ToggleManual))
        |> calculate_cell(~probe_all=false, ~is_edited=true);
      check(
        int,
        "manual probe placed",
        1,
        List.length(probed.editor.editor.state.zipper.refractors.manuals),
      );
      let deleted =
        probed
        |> perform_cell(~probe_all=false, Select(All))
        |> perform_cell(~probe_all=false, Destruct(Local(Left, ByChar)))
        |> calculate_cell(~probe_all=false, ~is_edited=true);
      check(
        int,
        "manual probe pruned after deletion",
        0,
        List.length(deleted.editor.editor.state.zipper.refractors.manuals),
      );
    },
  ),
  test_case(
    "commenting out a probed line prunes its manual probe",
    `Quick,
    () => {
      let probed =
        cell_of("let x = ¦1 in\nx")
        |> calculate_cell(~probe_all=false, ~is_edited=true)
        |> perform_cell(~probe_all=false, Probe(ToggleManual))
        |> calculate_cell(~probe_all=false, ~is_edited=true);
      check(
        int,
        "manual probe placed",
        1,
        List.length(probed.editor.editor.state.zipper.refractors.manuals),
      );
      let commented =
        probed
        |> perform_cell(~probe_all=false, ToggleLineComment)
        |> calculate_cell(~probe_all=false, ~is_edited=true);
      check(
        int,
        "manual probe pruned after commenting line",
        0,
        List.length(commented.editor.editor.state.zipper.refractors.manuals),
      );
    },
  ),
  test_case(
    "toggling a probe on an incomplete let does not add a synthetic orphan",
    `Quick,
    () => {
      let toggled =
        cell_of("¦let x = ")
        |> calculate_cell(~probe_all=false, ~is_edited=true)
        |> perform_cell(~probe_all=false, Probe(ToggleManual))
        |> calculate_cell(~probe_all=false, ~is_edited=true);
      let z = toggled.editor.editor.state.zipper;
      let syntax = toggled.editor.editor.syntax;
      let seg_ids = Segment.IDs.all(syntax.segment) |> Id.Set.of_list;
      let orphans =
        List.filter(z.refractors.manuals, ~f=((id, _)) =>
          !Id.Map.mem(syntax.term_data, id) && !Id.Set.mem(seg_ids, id)
        );
      check(int, "zero orphaned manual probes", 0, List.length(orphans));
    },
  ),
  test_case(
    "folding a probed expression preserves its manual probe until unfolded",
    `Quick,
    () => {
      let probed =
        cell_of("let x = ¦1 in x")
        |> calculate_cell(~probe_all=false, ~is_edited=true)
        |> perform_cell(~probe_all=false, Probe(ToggleManual))
        |> calculate_cell(~probe_all=false, ~is_edited=true);
      check(
        int,
        "manual probe placed",
        1,
        List.length(probed.editor.editor.state.zipper.refractors.manuals),
      );
      let folded =
        probed
        |> perform_cell(
             ~probe_all=false,
             Project(SetIndicated(Specific(Fold))),
           )
        |> calculate_cell(~probe_all=false, ~is_edited=true);
      check(
        int,
        "manual probe preserved inside fold projector",
        1,
        List.length(folded.editor.editor.state.zipper.refractors.manuals),
      );
    },
  ),
];

let tests = [
  ("Autoprobe.All", all_mode_tests),
  ("Autoprobe.Clear", clear_autoprobe_tests),
  ("Autoprobe.Orphans", orphan_probe_tests),
  ("Autoprobe.ProbeAll", probe_all_tests),
  ("Autoprobe.Pause", pause_tests),
  ("Autoprobe.BasicLet", basic_let_tests),
  ("Autoprobe.ParamAnchor", param_anchor_tests),
  ("Autoprobe.StepInto", step_into_tests),
  ("Autoprobe.CalledDefinition", called_definition_tests),
  ("Autoprobe.NestedLet", nested_let_tests),
  ("Autoprobe.Seq", seq_tests),
  ("Autoprobe.FunctionSugar", function_sugar_tests),
  ("Autoprobe.BareExpression", bare_expression_tests),
  ("Autoprobe.TyAlias", tyalias_tests),
];
