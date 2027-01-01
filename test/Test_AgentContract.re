open Alcotest;
open Haz3lcore;
open Web;

let from_zipper = z => (
  Agent.Utils.init(),
  CellEditor.Model.mk(Editor.Model.mk(z, ~root=Exp)),
);

let start = code => from_zipper(AtOnce.zipper(code));

let chat = ((agent: Agent.Model.t, _)) =>
  ChatSystem.Utils.find_chat(agent.chat_system.current, agent.chat_system);

let zipper = ((_, cell: CellEditor.Model.t)) =>
  cell.editor.editor.state.zipper;

let call =
    (
      ~settings=Settings.Model.init,
      (model: Agent.Model.t, cell_editor),
      name,
      fields,
    ) => {
  let tool_call =
    Test_AgentMultiTool.tool_call("test", name, `Assoc(fields));
  let (agent, updated, message) =
    Test_AgentTools.with_tool_state(() =>
      AgentToolExec.execute_one_tool_call(
        ~tool_call,
        ~model,
        ~cell_editor,
        ~settings,
        ~chat_id=model.chat_system.current,
      )
    );
  switch (message.role) {
  | ToolResult(result) => ((agent, updated.model), result)
  | Agent(_)
  | System(_)
  | User => fail("missing tool result for " ++ name)
  };
};

let apply = (state, name, args) => {
  let (next, result) = call(state, name, args);
  if (!result.success) {
    fail(name ++ " failed: " ++ result.content);
  };
  next;
};

let title = name => [("title", `String(name))];

let refusal = (~settings=?, state, name, fields, reason) => {
  let (next, result) = call(~settings?, state, name, fields);
  check(
    bool,
    name ++ " must refuse",
    false,
    result.success || result.skipped,
  );
  check(
    bool,
    name ++ " must explain: " ++ result.content,
    true,
    String.is_substring(String.lowercase(result.content), ~substring=reason),
  );
  check(
    bool,
    name ++ " preserves editor",
    true,
    phys_equal(snd(state), snd(next)),
  );
  check(
    bool,
    name ++ " preserves board",
    true,
    phys_equal(chat(state).agent_workbench, chat(next).agent_workbench),
  );
};

let subtask = name =>
  `Assoc(title(name) @ [("description", `String("step"))]);
let create = (name, steps) => [
  (
    "task",
    `Assoc(
      title(name)
      @ [
        ("description", `String("plan")),
        ("subtasks", `List(List.map(steps, ~f=subtask))),
      ],
    ),
  ),
];

let board = state => chat(state).agent_workbench;

/* Selecting an absent task or step refuses without leaving a dangling pointer. */
let missing_names = (name, steps) => {
  let initial = start("1");
  refusal(initial, "set_active_task", title(name), name);
  let state = apply(initial, "create_new_task", create(name, steps));
  refusal(state, "set_active_subtask", title(name), name);
};

/* Neither creation nor rename may replace another plan. */
let distinct_plans = (name, steps) => {
  let state = apply(start("1"), "create_new_task", create(name, steps));
  refusal(state, "create_new_task", create(name, []), name);
  let other = name ++ "-other";
  let state = apply(state, "create_new_task", create(other, []));
  let rename = title => [
    ("new_title", `String(title)),
    ("new_description", `String("updated")),
  ];
  refusal(state, "update_active_task", rename(name), name);
  let next = apply(state, "update_active_task", rename(other));
  let task =
    AgentWorkbench.Utils.MainUtils.active_task(board(next))
    |> Option.value_exn;
  check(string, "same title keeps the active plan", other, task.title);
  check(string, "description changed", "updated", task.description);
};

/* A rename preserves step order, clearing leaves steps intact, and deletion clears both task pointers. */
let rename_then_delete = (name, steps) => {
  let state = apply(start("1"), "create_new_task", create(name, steps));
  let state = apply(state, "unset_active_task", []);
  let state = apply(state, "set_active_task", title(name));
  let state = apply(state, "unset_active_subtask", []);
  let cleared =
    Option.value_exn(
      AgentWorkbench.Utils.MainUtils.active_task(board(state)),
    );
  check(option(string), "cleared active step", None, cleared.active_subtask);
  check(
    list(string),
    "clearing keeps steps in order",
    steps,
    AgentWorkbench.Utils.TaskUtils.ordered_subtasks_of(cleared)
    |> List.map(~f=(s: AgentWorkbench.Model.subtask) => s.title),
  );
  let state = apply(state, "set_active_subtask", title(List.hd_exn(steps)));
  let reselected =
    Option.value_exn(
      AgentWorkbench.Utils.MainUtils.active_task(board(state)),
    );
  check(
    option(string),
    "reselected step is active",
    Some(List.hd_exn(steps)),
    reselected.active_subtask,
  );
  let state =
    apply(state, "update_active_subtask", [("new_title", `String(name))]);
  let task =
    Option.value_exn(
      AgentWorkbench.Utils.MainUtils.active_task(board(state)),
    );
  check(
    option(string),
    "renamed step stays active",
    Some(name),
    task.active_subtask,
  );
  check(
    list(string),
    "same steps in order",
    [name, ...List.tl_exn(steps)],
    AgentWorkbench.Utils.TaskUtils.ordered_subtasks_of(task)
    |> List.map(~f=(s: AgentWorkbench.Model.subtask) => s.title),
  );
  let after = apply(state, "delete_task", title(name)) |> board;
  check(option(string), "no deleted active task", None, after.active_task);
  check(
    option(string),
    "no deleted displayed task",
    None,
    after.t_ui.display_task,
  );
  check(
    bool,
    "task removed",
    true,
    Util.Maps.StringMap.is_empty(after.task_dict),
  );
};

let plans = {
  open QCheck.Gen;
  let gen = {
    let* n = int_range(1, 6);
    let* label = int_bound(999);
    let+ steps = shuffle_list(List.init(n, ~f=i => "s" ++ Int.to_string(i)));
    ("t" ++ Int.to_string(label), steps);
  };
  QCheck.make(gen, ~print=QCheck.Print.(pair(string, list(string))));
};

let plan_law = (name, holds) =>
  QuickAndSlow.law(
    ~quick=4,
    ~count=30,
    name,
    plans,
    ((name, steps)) => {
      holds(name, steps);
      true;
    },
  );

let omissions = field => [[], [(field, `Null)], [(field, `String(""))]];
let wrong_types = [
  `Bool(false),
  `Int(1),
  `Float(1.5),
  `List([]),
  `Assoc([]),
];

/* A malformed optional path must never turn into a boundary edit. */
let malformed_path = () => {
  let state = start("1");
  List.iter(["insert_before", "insert_after"], ~f=name =>
    List.iter(wrong_types, ~f=path =>
      refusal(
        state,
        name,
        [("code", `String("let a = 2 in")), ("path", path)],
        "path",
      )
    )
  );
};

let require_preview = diff =>
  switch (diff) {
  | None => fail("missing edit preview")
  | Some(d) => d
  };

let edit_with_args = (state, name, args) => {
  let (next, result) = call(state, name, args);
  if (!result.success) {
    fail(name ++ ": " ++ result.content);
  };
  let snapshot = s => Some(PersistentZipper.to_string(zipper(s)) ++ "\n");
  check(
    option(string),
    name ++ " before snapshot",
    snapshot(state),
    result.before_text,
  );
  check(
    option(string),
    name ++ " after snapshot",
    snapshot(next),
    result.after_text,
  );
  (next, require_preview(result.diff));
};

let edit = (state, name, path, replacement) => {
  let args =
    [("path", `String(path))]
    @ Option.to_list(
        Option.map(replacement, ~f=text => ("code", `String(text))),
      );
  edit_with_args(state, name, args);
};

let code_of = state => Test_AgentTools.render_zipper(zipper(state));

/* Omitted, null and empty paths all insert at the requested program boundary. */
let optional_path = (tool, input, expected) => {
  /* The append fixture ends at a bare `in`, as in the boundary tests. */
  let state = from_zipper(Test_AgentTools.mk_zipper(input));
  List.iter(
    omissions("path"),
    ~f=fields => {
      let (next, _) =
        edit_with_args(
          state,
          tool,
          [("code", `String("let a = 2 in")), ...fields],
        );
      Test_AgentTools.check_rendered_exact(tool, expected, code_of(next));
    },
  );
};

let active_fields = (state, step) => {
  let task =
    AgentWorkbench.Utils.MainUtils.active_task(board(state))
    |> Option.value_exn;
  if (step) {
    let sub =
      AgentWorkbench.Utils.TaskUtils.active_subtask(task) |> Option.value_exn;
    (sub.title, sub.description);
  } else {
    (task.title, task.description);
  };
};

/* Only the supplied string changes. A wrong type rejects the entire update. */
let optional_board = (tool, step) => {
  let state = apply(start("1"), "create_new_task", create("t", ["s"]));
  let field = (key, other, expected) => {
    let update = (other, `String("changed"));
    List.iter(
      omissions(key),
      ~f=fields => {
        let next = apply(state, tool, [update, ...fields]);
        check(
          pair(string, string),
          key ++ " stays unchanged",
          expected,
          active_fields(next, step),
        );
        check(
          pair(string, string),
          "other level",
          active_fields(state, !step),
          active_fields(next, !step),
        );
      },
    );
    List.iter(wrong_types, ~f=value =>
      refusal(state, tool, [update, (key, value)], key)
    );
  };
  field("new_title", "new_description", (step ? "s" : "t", "changed"));
  field("new_description", "new_title", ("changed", step ? "step" : "plan"));
};

/* The preview shows the changed text even when the binding disappears or changes name. */
let preview = (name, replacement, expected, removed) => {
  let original = "let x = 1 in x";
  let (next, diff) = edit(start(original), name, "x", replacement);
  check(string, name ++ " editor", expected, String.strip(code_of(next)));
  check(
    string,
    name ++ " old",
    removed ? "let x = 1 in" : original,
    diff.old_text,
  );
  check(
    option(string),
    name ++ " new",
    removed ? None : Some(expected),
    diff.new_text,
  );
};

/* Deleting the first shadowed binding keeps new_text absent even when the path still resolves. */
let preview_shadowed_delete = () => {
  let (next, diff) =
    edit(
      start("let x = 1 in let x = 2 in x"),
      "delete_binding_clause",
      "x#1",
      None,
    );
  check(
    string,
    "remaining binding",
    "let x = 2 in x",
    String.strip(code_of(next)),
  );
  check(string, "deleted clause old", "let x = 1 in", diff.old_text);
  check(
    option(string),
    "deleted clause has no replacement",
    None,
    diff.new_text,
  );
};

/* Exporting a deletion result keeps old_text and encodes absent new_text as null. */
let exported_deletion_diff = () => {
  let (model, cell_editor) = start("let x = 1 in x");
  let tool_call =
    Test_AgentMultiTool.tool_call(
      "export-del",
      "delete_binding_clause",
      `Assoc([("path", `String("x"))]),
    );
  let (_, _, message) =
    Test_AgentTools.with_tool_state(() =>
      AgentToolExec.execute_one_tool_call(
        ~tool_call,
        ~model,
        ~cell_editor,
        ~settings=Settings.Model.init,
        ~chat_id=model.chat_system.current,
      )
    );
  let exported = Message.Utils.json_of_message(message);
  let diff =
    Util.API.Json.dot("details", exported)
    |> Option.bind(~f=Util.API.Json.dot("diff"));
  check(
    option(string),
    "exported deletion diff keeps old and null new",
    Some(
      Yojson.Safe.to_string(
        `Assoc([("old", `String("let x = 1 in")), ("new", `Null)]),
      ),
    ),
    Option.map(diff, ~f=Yojson.Safe.to_string),
  );
};

let previews =
  List.map(
    [
      ("update_body", Some("2"), "let x = 1 in 2", false),
      ("delete_body", None, "let x = 1 in ?", false),
      ("update_pattern", Some("y"), "let y = 1 in y", false),
      (
        "update_binding_clause",
        Some("let y = 2 in"),
        "let y = 2 in x",
        false,
      ),
      ("delete_binding_clause", None, "x", true),
    ],
    ~f=((name, replacement, expected, removed)) =>
    test_case("preview " ++ name, `Quick, () =>
      preview(name, replacement, expected, removed)
    )
  )
  @ [
    test_case(
      "preview delete_binding_clause with surviving path",
      `Quick,
      preview_shadowed_delete,
    ),
    test_case(
      "exported deletion preview keeps old and null new",
      `Quick,
      exported_deletion_diff,
    ),
  ];

let shadowed = (count, a, b) => {
  let prefix =
    String.concat(
      List.init(count, ~f=i => "let z" ++ Int.to_string(i) ++ " = 0 in "),
    );
  "let x = "
  ++ prefix
  ++ "let y = "
  ++ a
  ++ " in y in let x = let y = "
  ++ b
  ++ " in y in x";
};

let numbered = {
  QCheck.Gen.(
    QCheck.make(
      triple(int_range(0, 3), bool, Test_TypingOrder.agent_expression),
      ~print=QCheck.Print.(triple(int, bool, string)),
    )
  );
};

let unequal =
  QuickAndSlow.aim("different sibling indices under equal parent names");

let check_clause = (first, text, diff: AgentToolResult.diff) => {
  check(
    string,
    "right old clause",
    first ? "let y = 1 in" : "let y = 2 in",
    diff.old_text,
  );
  let shown = Option.value_exn(diff.new_text);
  let preview =
    Test_MenhirFuzz.menhir_parse(shown ++ " y") |> Option.value_exn;
  let replacement =
    Test_MenhirFuzz.menhir_parse("let y = " ++ text ++ " in y")
    |> Option.value_exn;
  check(
    bool,
    "preview of the requested replacement: " ++ shown,
    true,
    Test_MenhirFuzz.equal_terms(replacement, preview),
  );
};

/* Numbered edits agree with reading the whole program with just that occurrence replaced. */
let edits_in_order = ((count, first, text)) => {
  let input = shadowed(count, "1", "2");
  let expected =
    first ? shadowed(count, text, "2") : shadowed(count, "1", text);
  let path = first ? "x/y#1" : "x/y#2";
  let (next, diff) =
    edit(start(input), "update_definition", path, Some(text));
  let parsed = Test_MenhirFuzz.menhir_parse(expected) |> Option.value_exn;
  let actual = MakeTerm.from_zip_for_sem(zipper(next), ~root=Exp).term;
  if (!Test_MenhirFuzz.equal_terms(parsed, actual)) {
    QCheck.Test.fail_reportf(
      "%s expected %s, got %s",
      path,
      expected,
      code_of(next),
    );
  };
  check_clause(first, text, diff);
  if (count > 0) {
    QuickAndSlow.reach(unequal);
  };
  true;
};

let probe = (state, tool, name) =>
  apply(state, tool, [("paths", `List([`String(name)]))]);

/* Get both binding ids from the unedited expression, independently of path lookup. */
let pins_by_hand = (state, first, place) => {
  let z = zipper(state);
  let syntax = CachedSyntax.init(z);
  let info = Test_AgentTools.mk_statics(z);
  let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let (a, b) =
    switch (Language.Exp.term_of(term)) {
    | Let(_, _, body) => (
        Language.Exp.rep_id(term),
        Language.Exp.rep_id(body),
      )
    /* Every pin fixture wraps its generated RHS in a fixed outer let; any other root form invalidates the fixture. */
    | _ => fail("expected two bindings")
    };
  let one = place(~syntax, first ? a : b, info, z);
  let both = place(~syntax, first ? b : a, info, one);
  (one, both);
};

let same_pins = (expected: Zipper.t, state) => {
  let actual = zipper(state);
  check(
    bool,
    "same manual pins as by hand",
    true,
    Poly.equal(expected.refractors.manuals, actual.refractors.manuals),
  );
  check(
    EditingPrelude.segment,
    "overlay preserves syntax",
    Zipper.unselect_and_zip(expected),
    Zipper.unselect_and_zip(actual),
  );
  check(
    bool,
    "overlay keeps the selection and ids",
    true,
    Poly.equal(expected.selection, actual.selection),
  );
};

let overlay_round_trip = (initial, first, kind, place) => {
  let (keep, other) = first ? ("a", "b") : ("b", "a");
  let (expected, both) = pins_by_hand(initial, first, place);
  check(
    bool,
    "first placement has pins",
    false,
    List.is_empty(expected.refractors.manuals),
  );
  check(
    bool,
    "second placement adds pins",
    true,
    List.length(expected.refractors.manuals)
    < List.length(both.refractors.manuals),
  );
  let one = probe(initial, "place_" ++ kind, keep);
  same_pins(expected, one);
  let two = probe(one, "place_" ++ kind, other);
  same_pins(both, two);
  same_pins(expected, probe(two, "remove_" ++ kind, other));
};

/* Removing a runtime probe leaves a statics pin on the same binding, and vice versa. */
let removal_respects_pin_kind = () => {
  let initial = start("let a = 1 in a");
  let with_statics = probe(initial, "place_statics", "a");
  check(
    bool,
    "statics pin placed",
    false,
    List.is_empty(zipper(with_statics).refractors.manuals),
  );
  let after_rm_probe = probe(with_statics, "remove_probe", "a");
  check(
    bool,
    "remove_probe preserves statics pin",
    true,
    Poly.equal(
      zipper(with_statics).refractors.manuals,
      zipper(after_rm_probe).refractors.manuals,
    ),
  );
  let with_probe = probe(initial, "place_probe", "a");
  check(
    bool,
    "probe pin placed",
    false,
    List.is_empty(zipper(with_probe).refractors.manuals),
  );
  let after_rm_statics = probe(with_probe, "remove_statics", "a");
  check(
    bool,
    "remove_statics preserves probe pin",
    true,
    Poly.equal(
      zipper(with_probe).refractors.manuals,
      zipper(after_rm_statics).refractors.manuals,
    ),
  );
};

/* Pinning a probe reuses current syntax cache and refreshes after a preceding edit. */
let pin_reuses_syntax_cache = () => {
  let z = Select.all(AtOnce.zipper("let a = 1 in a"));
  let (agent, cell) = from_zipper(z);
  let info_map = Test_AgentTools.mk_statics(z);
  let syntax =
    CachedSyntax.calculate(
      ~show_implicit_quantifiers=false,
      z,
      info_map,
      Language.Dynamics.Map.empty,
      cell.editor.editor.syntax,
    );
  let initial = (
    agent,
    {
      ...cell,
      editor: {
        ...cell.editor,
        editor: {
          ...cell.editor.editor,
          syntax,
        },
      },
    },
  );
  let before_syntax = snd(initial).editor.editor.syntax;
  let after = probe(initial, "place_probe", "a");
  let after_syntax = snd(after).editor.editor.syntax;
  check(
    bool,
    "pin keeps cached segment",
    true,
    phys_equal(before_syntax.segment, after_syntax.segment),
  );
  check(
    bool,
    "pin keeps cached term_data",
    true,
    phys_equal(before_syntax.term_data, after_syntax.term_data),
  );
  check(
    bool,
    "pin keeps cached statics",
    true,
    phys_equal(before_syntax.sources.statics, after_syntax.sources.statics),
  );
  check(
    bool,
    "pin refreshes manual probe sources",
    true,
    phys_equal(
      zipper(after).refractors.manuals,
      fst(after_syntax.sources.models),
    ),
  );
  let (edited, _) =
    edit(initial, "insert_after", "a", Some("let b = 2 in"));
  check(
    bool,
    "structural edit marks pending_edit",
    true,
    Poly.equal(snd(edited).editor.editor.pending_edit, `Edited),
  );
  let probed = probe(edited, "place_probe", "b");
  let manuals = zipper(probed).refractors.manuals;
  check(bool, "probe placed on new binding", false, List.is_empty(manuals));
  let term_data = snd(probed).editor.editor.syntax.term_data;
  List.iter(manuals, ~f=((id, _)) =>
    check(
      bool,
      "probed id exists in refreshed term_data",
      true,
      Util.Id.Map.mem(term_data, id),
    )
  );
};

/* Placing and removing pins matches hand placement and preserves the selection. */
let probes = ((text, first)) => {
  let code = "let a = " ++ text ++ " in\nlet b = 2 in b";
  let initial = from_zipper(Select.all(AtOnce.zipper(code)));
  overlay_round_trip(initial, first, "probe", ProbePerform.add_manual);
  overlay_round_trip(initial, first, "statics", (~syntax as _, id, info, z) =>
    ProbePerform.place_statics_at(id, info, z)
  );
  true;
};

/* The text checked before materialization already separates a replacement from 'in'. */
let bare_body = () => {
  let z = Test_AgentTools.mk_zipper("let x = 1 in");
  switch (
    CompositionGo.Local.composition_dispatch(
      Update(Body, "x", "x"),
      CachedSyntax.init(z),
      z,
      Test_AgentTools.mk_statics,
    )
  ) {
  | Error(e) => fail(Action.Failure.show(e))
  | Ok(next) =>
    check(
      string,
      "separate body",
      "let x = 1 in x",
      Test_AgentTools.render_zipper(next),
    )
  };
};

let paste_cases = {
  open QCheck.Gen;
  let gen = {
    let* stuck = bool;
    let* code =
      Programs.gen(
        ~one_result=true,
        {
          ...Programs.running,
          size: 3,
          stuck,
          shadows: true,
          quotations: false,
        },
      );
    let+ text = Test_TypingOrder.agent_expression;
    ("let patch = 0 in\n" ++ code, text, stuck);
  };
  QCheck.make(gen, ~print=QCheck.Print.(triple(string, string, bool)));
};

let term = z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term;

let by_hand = (initial, text) => {
  let id =
    switch (Language.Exp.term_of(term(initial))) {
    | Let(_, rhs, _) => Language.Exp.rep_id(rhs)
    /* Both paste generators prefix every continuation with a fixed outer let; any other root form invalidates the fixture. */
    | _ => fail("missing patch definition")
    };
  let selected = Select.tile(id, initial) |> Option.value_exn;
  switch (
    Test_Editing.perform_one(
      ~settings=Settings.Model.init.core,
      Paste(text),
      selected,
    )
  ) {
  | Ok(z) => z
  | Error(e) => fail("hand paste: " ++ Action.Failure.show(e))
  };
};

let generated_stuck = QuickAndSlow.aim("stuck forms enabled");
let generated_module = QuickAndSlow.aim("program with a module");

/* Untouched continuation pieces and their ids must survive an edit verbatim. */
let same_continuation = (before, after) => {
  let rest = z => Zipper.unselect_and_zip(z) |> List.tl_exn;
  let old = rest(before);
  let next = rest(after);
  if (!Poly.equal(old, next)) {
    QCheck.Test.fail_reportf(
      "changed continuation or ids: %s",
      Test_AgentTools.render_zipper(after),
    );
  };
};

/* Materializing synthesized delimiters spaces only new junctions, preserving untouched spacing. */
let materialize_preserves_untouched_spacing = () => {
  let z = Test_AgentTools.mk_zipper({|let a = (x="") in if let y = 1 in|});
  let materialized = Materialize.all(z, ~root=Exp);
  check(
    string,
    "spaces synthesized delimiters without reformatting (x=\"\")",
    {|let a = (x="") in if let y = 1 in then else|},
    Printer.of_zipper(~holes="", materialized),
  );
};

/* Completing use turns a signature into a module. Its written equals
   sign becomes a delimiter of the declaration. */
let materialize_written_equals = () => {
  let z = Test_AgentTools.mk_zipper({|use Int
{ let x="" }|});
  let use =
    Segment.incomplete_tiles_deep(Zipper.unselect_and_zip(z))
    |> List.find_exn(~f=(t: Tile.t) =>
         String.equal(Tile.token(t, 0), "use")
       );
  let check_spacing = (name, completed) =>
    check(
      string,
      name,
      {|use Int in
{ let x="" }|},
      Printer.of_zipper(~holes="", completed),
    );
  check_spacing("all", Materialize.all(z, ~root=Exp));
  check_spacing(
    "one",
    Materialize.one(z, ~root=Exp, use.id) |> Option.value_exn,
  );
};

/* Updating a definition agrees with hand paste and preserves the other pieces. */
let same_as_paste = ((code, text, stuck)) => {
  let initial = AtOnce.zipper(code);
  let manual = by_hand(initial, text);
  let (next, _) =
    edit(from_zipper(initial), "update_definition", "patch", Some(text));
  let actual = zipper(next);
  if (!Language.Equality.syntactic.exp(term(manual), term(actual))) {
    QCheck.Test.fail_reportf(
      "hand paste %s, tool %s",
      Test_AgentTools.render_zipper(manual),
      code_of(next),
    );
  };
  same_continuation(initial, actual);
  if (stuck) {
    QuickAndSlow.reach(generated_stuck);
  };
  if (Programs.has_module(term(initial))) {
    QuickAndSlow.reach(generated_module);
  };
  true;
};

/* The generated continuations can be large even at size one. Exercise the
   smallest spacing example in quick runs with a generated replacement. */
let small_paste =
  QCheck.make(
    QCheck.Gen.map(
      text => ({|let patch = 0 in (a="")|}, text, false),
      Test_TypingOrder.agent_expression,
    ),
    ~print=QCheck.Print.(triple(string, string, bool)),
  );

let paste_law =
  QuickAndSlow.law(
    ~quick=2,
    ~count=24,
    ~aims=[generated_stuck, generated_module],
    ~slow_cases=paste_cases,
    "definition update agrees with paste and preserves the continuation",
    small_paste,
    same_as_paste,
  );

let edit_tests =
  [test_case("splice separates a bare body", `Quick, bare_body)]
  @ [test_case("malformed paths refuse", `Quick, malformed_path)]
  @ previews
  @ QuickAndSlow.law(
      ~quick=3,
      ~count=36,
      ~aims=[unequal],
      "nested numbered edits replace just the requested occurrence",
      numbered,
      edits_in_order,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=30,
      "probe and statics tools agree with hand placement and preserve selection",
      QCheck.make(
        QCheck.Gen.pair(Test_TypingOrder.agent_expression, QCheck.Gen.bool),
        ~print=QCheck.Print.(pair(string, bool)),
      ),
      probes,
    );

let backdate_subtasks = ((agent: Agent.Model.t, cell), delta_ms) => {
  let c =
    ChatSystem.Utils.find_chat(agent.chat_system.current, agent.chat_system);
  let wb = c.agent_workbench;
  let task_dict =
    Util.Maps.StringMap.map(
      wb.task_dict, ~f=(task: AgentWorkbench.Model.task) =>
      {
        ...task,
        subtasks:
          Util.Maps.StringMap.map(
            task.subtasks, ~f=(s: AgentWorkbench.Model.subtask) =>
            {
              ...s,
              metadata: {
                ...s.metadata,
                began_at: s.metadata.began_at -. delta_ms,
              },
            }
          ),
      }
    );
  let c' = {
    ...c,
    agent_workbench: {
      ...wb,
      task_dict,
    },
  };
  (
    {
      ...agent,
      chat_system: ChatSystem.Utils.update_chat(c', agent.chat_system),
    },
    cell,
  );
};

/* Finishing or failing a step advances through the displayed order to exhaustion
   and starts the next step's timer at the previous step's completion time. */
let advance = (failed, name, steps) => {
  let (tool, key, status) =
    AgentWorkbench.Model.(
      failed
        ? ("mark_active_subtask_failed", "reason", Failed)
        : ("mark_active_subtask_complete", "summary", Completed)
    );
  let initial =
    apply(start("1"), "create_new_task", create(name, steps))
    |> backdate_subtasks(_, 60000.0);
  let active = state =>
    Option.value_exn(
      AgentWorkbench.Utils.MainUtils.active_task(board(state)),
    );
  let final =
    List.fold(
      steps,
      ~init=initial,
      ~f=(state, step) => {
        check(
          option(string),
          "next step in order",
          Some(step),
          active(state).active_subtask,
        );
        let next = apply(state, tool, [(key, `String(step))]);
        let next_task = active(next);
        let recorded =
          AgentWorkbench.Utils.SubtaskUtils.find_subtask(next_task, step)
          |> Option.value_exn;
        let info = Option.value_exn(recorded.completion_info);
        check(string, "recorded on the right step", step, info.summary);
        check(bool, "correct status", true, Poly.equal(info.status, status));
        switch (next_task.active_subtask) {
        | Some(next_step) =>
          let next_sub =
            AgentWorkbench.Utils.SubtaskUtils.find_subtask(
              next_task,
              next_step,
            )
            |> Option.value_exn;
          check(
            float(0.0),
            "next step starts at previous completion",
            Option.value_exn(recorded.metadata.completed_at),
            next_sub.metadata.began_at,
          );
        | None => ()
        };
        next;
      },
    );
  check(
    option(string),
    "no remaining step",
    None,
    active(final).active_subtask,
  );
};

/* Plan summaries report elapsed time in seconds while the board stores milliseconds. */
let elapsed_time_in_seconds = () => {
  let completion: AgentWorkbench.Model.completion_info = {
    summary: "done",
    elapsed_time: 1500.0,
    status: Completed,
  };
  let sub = {
    ...AgentWorkbench.Utils.SubtaskUtils.mk(~title="s", ~description="step"),
    completion_info: Some(completion),
  };
  let task = {
    ...
      AgentWorkbench.Utils.TaskUtils.mk(
        ~title="t",
        ~description="plan",
        ~subtasks=[sub],
      ),
    completion_info: Some(completion),
  };
  let wb = {
    ...AgentWorkbench.Utils.MainUtils.init(),
    task_dict: Util.Maps.StringMap.singleton("t", task),
  };
  let sub_text =
    AgentWorkbench.Utils.SubtaskUtils.subtask_to_pretty_string(task, sub);
  let task_text =
    AgentWorkbench.Utils.TaskUtils.task_to_pretty_string(wb, task);
  check(
    bool,
    "subtask prints seconds: " ++ sub_text,
    true,
    String.is_substring(sub_text, ~substring="Elapsed Time (s): 1.5\n"),
  );
  check(
    bool,
    "task prints seconds: " ++ task_text,
    true,
    String.is_substring(task_text, ~substring="Elapsed Time (s): 1.5\n"),
  );
};

let in_mode = session_mode => {
  ...Settings.Model.init,
  agent_globals: {
    ...Settings.Model.init.agent_globals,
    session_mode,
  },
};

let disabled_by_mode = QuickAndSlow.aim("refused by session mode");
let disabled_by_toggle = QuickAndSlow.aim("refused by individual toggle");

let mode_and_tool = {
  let modes = [
    AgentGlobals.Model.Edit,
    AgentGlobals.Model.Plan,
    AgentGlobals.Model.Converse,
  ];
  let names = List.map(AgentToolUtils.registry, ~f=fst);
  QCheck.make(
    QCheck.Gen.(pair(oneof_list(modes), oneof_list(names))),
    ~print=((mode, name)) =>
    AgentGlobals.session_mode_label(mode) ++ ":" ++ name
  );
};

/* Every registered tool blocked by session mode or by its toggle fails at the
   gate even with invalid arguments, without changing the editor or board. */
let disabled_tool_gate = ((mode, name)) => {
  let state =
    apply(start("let x = 1 in x"), "create_new_task", create("t", ["s"]));
  let bogus = [("bogus", `Int(1))];
  if (!AgentSend.tool_allowed_in_mode(mode, name)) {
    refusal(~settings=in_mode(mode), state, name, bogus, "disabled");
    QuickAndSlow.reach(disabled_by_mode);
  } else {
    let (agent, cell) = state;
    let disabled = {
      ...agent,
      prompting: {
        ...agent.prompting,
        disabled_tool_names: [name],
      },
    };
    refusal(
      ~settings=in_mode(mode),
      (disabled, cell),
      name,
      bogus,
      "disabled",
    );
    QuickAndSlow.reach(disabled_by_toggle);
  };
  true;
};

/* Converse allows expand and collapse without recording them in the active step. */
let converse_view_tools = () => {
  let state =
    apply(start("let x = 1 in x"), "create_new_task", create("t", ["s"]));
  let settings = in_mode(Converse);
  let (after_expand, expand_res) =
    call(~settings, state, "expand", [("paths", `List([`String("x")]))]);
  check(bool, "expand succeeds in Converse", true, expand_res.success);
  check(
    list(string),
    "expand updates agent view",
    ["x"],
    chat(after_expand).agent_view.expanded_paths,
  );
  check(
    bool,
    "expand in Converse leaves board unchanged",
    true,
    phys_equal(board(state), board(after_expand)),
  );
  let (after_collapse, collapse_res) =
    call(
      ~settings,
      after_expand,
      "collapse",
      [("paths", `List([`String("x")]))],
    );
  check(bool, "collapse succeeds in Converse", true, collapse_res.success);
  check(
    list(string),
    "collapse updates agent view",
    [],
    chat(after_collapse).agent_view.expanded_paths,
  );
  check(
    bool,
    "collapse in Converse leaves board unchanged",
    true,
    phys_equal(board(state), board(after_collapse)),
  );
};

/* Placing a syntax projector in Plan keeps untouched spacing and pending virtual syntax local. */
let plan_projector_stays_local = () => {
  let settings = in_mode(Plan);
  let place_slider = state => {
    let (next, result) =
      call(
        ~settings,
        state,
        "place_syntax_projector",
        [("kind", `String("slider")), ("paths", `List([`String("x")]))],
      );
    check(bool, "slider succeeds in Plan", true, result.success);
    next;
  };
  let spaced_state = start({|let x = 1 in (a="")|});
  let after_spaced = place_slider(spaced_state);
  same_continuation(zipper(spaced_state), zipper(after_spaced));
  check(
    string,
    "slider preserves untouched spacing",
    {|let x = ^^slider(1) in (a="")|},
    String.strip(code_of(after_spaced)),
  );
  let pending_z = Test_AgentTools.mk_zipper("let x = 1 in let y = 2");
  check(
    bool,
    "fixture has an incomplete binding",
    false,
    List.is_empty(
      Segment.incomplete_tiles_deep(Zipper.unselect_and_zip(pending_z)),
    ),
  );
  let pending_state = from_zipper(pending_z);
  let after_pending = place_slider(pending_state);
  same_continuation(pending_z, zipper(after_pending));
  check(
    bool,
    "slider in Plan does not commit virtual syntax",
    false,
    List.is_empty(
      Segment.incomplete_tiles_deep(
        Zipper.unselect_and_zip(zipper(after_pending)),
      ),
    ),
  );
};

/* Boundary insertion is an edit too. Its preview and the active step must show it. */
let boundary_result = () => {
  let state = apply(start("1"), "create_new_task", create("t", ["s"]));
  let (next, diff) =
    edit_with_args(
      state,
      "insert_before",
      [("code", `String("let a = 2 in"))],
    );
  Test_AgentTools.check_rendered("editor", "let a = 2 in 1", code_of(next));
  check(string, "before insert", "1", diff.old_text);
  Test_AgentTools.check_rendered(
    "after insert",
    "let a = 2 in 1",
    Option.value_exn(diff.new_text),
  );
  let task =
    AgentWorkbench.Utils.MainUtils.active_task(board(next))
    |> Option.value_exn;
  let step =
    AgentWorkbench.Utils.TaskUtils.active_subtask(task) |> Option.value_exn;
  check(
    list(string),
    "recorded on the active step",
    ["insert_before"],
    List.map(step.tools_used, ~f=(r: AgentToolResult.tool_result) =>
      r.tool_call.name
    ),
  );
};

/* An empty target list cannot justify changing the program or its selection. */
let empty_targets = () => {
  let state = from_zipper(Select.all(AtOnce.zipper("let x = 20+-47 in x")));
  List.iter(
    ["remove_syntax_projector", "place_probe", "place_statics"], ~f=name =>
    refusal(state, name, [("paths", `List([]))], "path")
  );
};

let reopen_absent = () =>
  refusal(start("1"), "mark_active_task_incomplete", [], "incomplete");

let tests = (
  "AgentContract",
  edit_tests
  @ paste_law
  @ plan_law("missing task and step names are refused", missing_names)
  @ plan_law(
      "duplicate creation and rename preserve the plan",
      distinct_plans,
    )
  @ plan_law(
      "rename keeps order and deletion clears both pointers",
      rename_then_delete,
    )
  @ plan_law(
      "completed steps advance to the next pending step",
      advance(false),
    )
  @ plan_law("failed steps advance to the next pending step", advance(true))
  @ QuickAndSlow.law(
      ~quick=12,
      ~count=90,
      ~aims=[disabled_by_mode, disabled_by_toggle],
      "disabled tools refuse before dispatch in every mode",
      mode_and_tool,
      disabled_tool_gate,
    )
  @ [
    test_case(
      "Converse view tools leave the active step unchanged",
      `Quick,
      converse_view_tools,
    ),
    test_case("preview and record boundary edits", `Quick, boundary_result),
    test_case("overlay tools reject empty targets", `Quick, empty_targets),
    test_case("refusal names the requested action", `Quick, reopen_absent),
    test_case(
      "plan summaries format milliseconds as seconds",
      `Quick,
      elapsed_time_in_seconds,
    ),
    test_case(
      "probe and statics removal filter by kind",
      `Quick,
      removal_respects_pin_kind,
    ),
    test_case(
      "probe pin reuses syntax cache and handles pending edits",
      `Quick,
      pin_reuses_syntax_cache,
    ),
    test_case(
      "Materialize.all spaces only synthesized junctions",
      `Quick,
      materialize_preserves_untouched_spacing,
    ),
    test_case(
      "completion preserves a written equals sign",
      `Quick,
      materialize_written_equals,
    ),
    test_case(
      "Plan syntax projector leaves spacing and pending syntax untouched",
      `Quick,
      plan_projector_stays_local,
    ),
    test_case("null path prepends", `Quick, () =>
      optional_path("insert_before", "1", "let a = 2 in\n1")
    ),
    test_case("null path appends", `Quick, () =>
      optional_path(
        "insert_after",
        "let b = 1 in",
        "let b = 1 in\n\nlet a = 2 in\n?",
      )
    ),
    test_case("optional task fields", `Quick, () =>
      optional_board("update_active_task", false)
    ),
    test_case("optional step fields", `Quick, () =>
      optional_board("update_active_subtask", true)
    ),
  ],
);
