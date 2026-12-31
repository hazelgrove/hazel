open Alcotest;
open Haz3lcore;
open Web;

let start = code => (
  Agent.Utils.init(),
  CellEditor.Model.mk(Editor.Model.mk(AtOnce.zipper(code), ~root=Exp)),
);

let chat = ((agent: Agent.Model.t, _)) =>
  ChatSystem.Utils.find_chat(agent.chat_system.current, agent.chat_system);

let zipper = ((_, cell: CellEditor.Model.t)) =>
  cell.editor.editor.state.zipper;

let call = ((model: Agent.Model.t, cell_editor), name, fields) => {
  let tool_call =
    Test_AgentMultiTool.tool_call("test", name, `Assoc(fields));
  let (agent, updated, message) =
    Test_AgentTools.with_tool_state(() =>
      AgentToolExec.execute_one_tool_call(
        ~tool_call,
        ~model,
        ~cell_editor,
        ~settings=Settings.Model.init,
        ~chat_id=model.chat_system.current,
      )
    );
  switch (message.role) {
  | ToolResult(result) => ((agent, updated.model), result)
  | _ => fail("missing tool result for " ++ name)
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

let refusal = (state, name, fields, reason) => {
  let (next, result) = call(state, name, fields);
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
};

/* A rename preserves step order and deletion clears both task pointers. */
let rename_then_delete = (name, steps) => {
  let state = apply(start("1"), "create_new_task", create(name, steps));
  let state = apply(state, "unset_active_task", []);
  let state = apply(state, "set_active_task", title(name));
  let state = apply(state, "set_active_subtask", title(List.hd_exn(steps)));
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

let tests = (
  "AgentContract",
  plan_law("missing task and step names are refused", missing_names)
  @ plan_law("duplicate creation preserves the plan", distinct_plans)
  @ plan_law(
      "rename keeps order and deletion clears both pointers",
      rename_then_delete,
    ),
);
