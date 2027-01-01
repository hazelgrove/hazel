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
  | User
  | System(_) => fail("missing tool result for " ++ name)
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

/* Creating another task under the same title cannot replace a plan. */
let distinct_plans = (name, steps) => {
  let state = apply(start("1"), "create_new_task", create(name, steps));
  refusal(state, "create_new_task", create(name, []), name);
  let second = apply(state, "create_new_task", create("other", []));
  refusal(
    second,
    "update_active_task",
    [("new_title", `String(name))],
    name,
  );
};

/* A rename preserves step order and deletion clears both task pointers. */
let rename_then_delete = (name, steps) => {
  let state = apply(start("1"), "create_new_task", create(name, steps));
  let state = apply(state, "unset_active_task", []);
  let state = apply(state, "set_active_task", title(name));
  let active = state =>
    AgentWorkbench.Utils.MainUtils.active_task(board(state))
    |> Option.value_exn;
  let cleared = apply(state, "unset_active_subtask", []);
  check(
    option(string),
    "cleared selection",
    None,
    active(cleared).active_subtask,
  );
  check(
    bool,
    "only the selection changed",
    true,
    Poly.equal(
      {
        ...active(state),
        active_subtask: None,
      },
      active(cleared),
    ),
  );
  let state =
    apply(cleared, "set_active_subtask", title(List.hd_exn(steps)));
  check(
    option(string),
    "reselected first step",
    List.hd(steps),
    active(state).active_subtask,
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

let previews =
  List.map(
    [
      ("update_body", Some("2"), "let x = 1 in 2", false),
      ("delete_body", None, "let x = 1 in ?", false),
      ("update_pattern", Some("y"), "let y = 1 in y", false),
      ("delete_binding_clause", None, "x", true),
    ],
    ~f=((name, replacement, expected, removed)) =>
    test_case("preview " ++ name, `Quick, () =>
      preview(name, replacement, expected, removed)
    )
  );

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
    /* Only the right-hand side varies. Any non-let means the fixture lost
       the binding whose id the hand placement must use. */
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

/* Placing and removing pins matches hand placement and preserves the selection. */
let probes = ((text, first)) => {
  let code = "let a = " ++ text ++ " in\nlet b = 2 in b";
  let initial = from_zipper(Select.all(AtOnce.zipper(code)));
  overlay_round_trip(initial, first, "probe", ProbePerform.add_manual);
  overlay_round_trip(
    initial,
    first,
    "statics",
    ProbePerform.place_statics_at,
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
    /* Both generators wrap their program in let patch = 0 in ... .
       No other outer form has the paste target under test. */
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

let spaced = QuickAndSlow.aim("continuations with new spaces");

/* Even if materializing inserts spaces, every old piece must survive in place. */
let same_continuation = (before, after) => {
  let rest = z => Zipper.unselect_and_zip(z) |> List.tl_exn;
  let old = rest(before);
  let next = rest(after);
  if (!Poly.equal(old, next)) {
    let known = EditIdentity.index(old);
    let existing = p =>
      !Piece.is_space(p) || Id.Map.mem(known, Piece.id(p));
    let kept = Segment.map_deep(List.filter(~f=existing), next);
    if (!Poly.equal(old, kept)
        || !EditingPrelude.equal_segment(SpaceNormalize.go(old), next)) {
      QCheck.Test.fail_reportf(
        "changed continuation or ids: %s",
        Test_AgentTools.render_zipper(after),
      );
    };
    QuickAndSlow.reach(spaced);
  };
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
    ~aims=[generated_stuck, generated_module, spaced],
    ~slow_cases=paste_cases,
    "definition update agrees with paste and preserves the continuation",
    small_paste,
    same_as_paste,
  );

let surviving_path = first => {
  let path = first ? "x#1" : "x#2";
  let (removed, kept) = first ? ("1", "2") : ("2", "1");
  let clause = n => "let x = " ++ n ++ " in";
  let state = start("let x = 1 in let x = 2 in 0");
  let (next, diff) = edit(state, "delete_binding_clause", path, None);
  check(string, "deleted clause", clause(removed), diff.old_text);
  check(option(string), "no replacement", None, diff.new_text);
  Test_AgentTools.check_rendered(
    "surviving clause",
    clause(kept) ++ " 0",
    code_of(next),
  );
};

let edit_tests =
  [test_case("splice separates a bare body", `Quick, bare_body)]
  @ [test_case("malformed paths refuse", `Quick, malformed_path)]
  @ [
    test_case("deletion preview excludes the surviving binding", `Quick, () =>
      List.iter([true, false], ~f=surviving_path)
    ),
    test_case(
      "renamed clause preview",
      `Quick,
      () => {
        let input = "let x = 1 in 0";
        let (_, diff) =
          edit(
            start(input),
            "update_binding_clause",
            "x",
            Some("let y = 2 in"),
          );
        check(string, "original", input, diff.old_text);
        check(
          option(string),
          "renamed",
          Some("let y = 2 in 0"),
          diff.new_text,
        );
      },
    ),
  ]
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

/* Finishing or failing a step advances through the displayed order to exhaustion. */
let advance = (failed, name, steps) => {
  let (tool, key, status) =
    AgentWorkbench.Model.(
      failed
        ? ("mark_active_subtask_failed", "reason", Failed)
        : ("mark_active_subtask_complete", "summary", Completed)
    );
  let initial = apply(start("1"), "create_new_task", create(name, steps));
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
        let recorded =
          AgentWorkbench.Utils.SubtaskUtils.find_subtask(active(next), step)
          |> Option.value_exn;
        let info = Option.value_exn(recorded.completion_info);
        let at = Option.value_exn(recorded.metadata.completed_at);
        check(
          float(0.),
          "elapsed since selection",
          Float.(at - recorded.metadata.began_at),
          info.elapsed_time,
        );
        Option.iter(
          AgentWorkbench.Utils.TaskUtils.active_subtask(active(next)),
          ~f=pending =>
          check(
            float(0.),
            "next step starts at handoff",
            at,
            pending.metadata.began_at,
          )
        );
        check(string, "recorded on the right step", step, info.summary);
        check(bool, "correct status", true, Poly.equal(info.status, status));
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

let in_mode = session_mode => {
  ...Settings.Model.init,
  agent_globals: {
    ...Settings.Model.init.agent_globals,
    session_mode,
  },
};

/* The current mode and individual tool toggles still apply when a reply arrives. */
let disabled_tools = () => {
  let state = start("let x = 1 in x");
  let fields = [("path", `String("x")), ("code", `String("2"))];
  refusal(
    ~settings=in_mode(Plan),
    state,
    "update_definition",
    fields,
    "disabled",
  );
  let state = apply(state, "create_new_task", create("t", ["s"]));
  refusal(
    ~settings=in_mode(Converse),
    state,
    "delete_task",
    title("t"),
    "disabled",
  );
  let (agent, cell) = state;
  let disabled = {
    ...agent,
    prompting: {
      ...agent.prompting,
      disabled_tool_names: ["update_definition"],
    },
  };
  refusal((disabled, cell), "update_definition", fields, "disabled");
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
  @ plan_law("duplicate creation preserves the plan", distinct_plans)
  @ plan_law(
      "rename keeps order and deletion clears both pointers",
      rename_then_delete,
    )
  @ plan_law(
      "completed steps advance to the next pending step",
      advance(false),
    )
  @ plan_law("failed steps advance to the next pending step", advance(true))
  @ [
    test_case("disabled tools refuse on receipt", `Quick, disabled_tools),
    test_case("preview and record boundary edits", `Quick, boundary_result),
    test_case("overlay tools reject empty targets", `Quick, empty_targets),
    test_case(
      "Converse leaves the active step history alone",
      `Quick,
      () => {
        let state =
          apply(
            start("let x = 1 in x"),
            "create_new_task",
            create("t", ["s"]),
          );
        List.iter(
          ["expand", "collapse"],
          ~f=name => {
            let (next, result) =
              call(
                ~settings=in_mode(Converse),
                state,
                name,
                [("paths", `List([`String("x")]))],
              );
            check(bool, result.content, true, result.success);
            check(
              bool,
              "unchanged board",
              true,
              phys_equal(board(state), board(next)),
            );
          },
        );
      },
    ),
    test_case(
      "removing a probe preserves a statics pin",
      `Quick,
      () => {
        let state = probe(start("let a = 1 in a"), "place_statics", "a");
        let (next, _) =
          call(state, "remove_probe", [("paths", `List([`String("a")]))]);
        same_pins(zipper(state), next);
      },
    ),
    test_case(
      "export keeps the deleted clause",
      `Quick,
      () => {
        let (_, result) =
          call(
            start("let x = 1 in x"),
            "delete_binding_clause",
            [("path", `String("x"))],
          );
        let json =
          Message.Utils.mk_tool_result_message(result)
          |> Message.Utils.json_of_message;
        let details = Util.API.Json.Parsers.get_json(json, "details");
        let diff = Util.API.Json.Parsers.get_json(details, "diff");
        check(
          string,
          "deleted clause",
          "let x = 1 in",
          Util.API.Json.Parsers.get_string(diff, "old"),
        );
        check(
          bool,
          "no replacement",
          true,
          Poly.equal(`Null, Util.API.Json.Parsers.get_json(diff, "new")),
        );
      },
    ),
    test_case(
      "assistant context reports step durations in seconds",
      `Quick,
      () => {
        let step =
          AgentWorkbench.Utils.SubtaskUtils.mk(
            ~title="s",
            ~description="one",
          );
        let task =
          AgentWorkbench.Utils.TaskUtils.mk(
            ~title="t",
            ~description="plan",
            ~subtasks=[step],
          );
        let step = {
          ...step,
          completion_info:
            Some({
              summary: "done",
              elapsed_time: 1500.,
              status: Completed,
            }),
        };
        let text =
          AgentWorkbench.Utils.SubtaskUtils.subtask_to_pretty_string(
            task,
            step,
          );
        check(
          bool,
          text,
          true,
          String.is_substring(text, ~substring="Elapsed Time (s): 1.5"),
        );
      },
    ),
    test_case(
      "Plan projectors preserve unrelated code",
      `Quick,
      () => {
        let input = {|let x = 1 in (a="")|};
        let paths = [("paths", `List([`String("x")]))];
        let project = (state, name, args) => {
          let (next, result) =
            call(~settings=in_mode(Plan), state, name, args);
          check(bool, result.content, true, result.success);
          next;
        };
        let placed =
          project(
            start(input),
            "place_syntax_projector",
            [("kind", `String("slider")), ...paths],
          );
        check(
          string,
          "only x gains a projector",
          {|let x = ^^slider(1) in (a="")|},
          code_of(placed),
        );
        let removed = project(placed, "remove_syntax_projector", paths);
        check(string, "original text", input, code_of(removed));
      },
    ),
    test_case(
      "every disabled tool refuses before argument parsing",
      `Quick,
      () => {
        let (agent, cell) = start("let x = 1 in x");
        List.iter(
          AgentToolUtils.registry,
          ~f=((name, entry: AgentToolUtils.entry)) => {
            let disabled = (
              {
                ...agent,
                prompting: {
                  ...agent.prompting,
                  disabled_tool_names: [name],
                },
              },
              cell,
            );
            List.iter(
              [AgentGlobals.Model.Edit, Plan, Converse],
              ~f=mode => {
                let settings = in_mode(mode);
                refusal(~settings, disabled, name, [], "disabled");
                let blocked =
                  switch (entry.gating, mode) {
                  | (EditGated, Plan | Converse)
                  | (WorkbenchGated | OverlayGated, Converse) => true
                  | (EditGated, Edit)
                  | (WorkbenchGated | OverlayGated, Edit | Plan)
                  | (Ungated, Edit | Plan | Converse) => false
                  };
                if (blocked) {
                  refusal(~settings, (agent, cell), name, [], "disabled");
                };
              },
            );
          },
        );
      },
    ),
    test_case("refusal names the requested action", `Quick, reopen_absent),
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
