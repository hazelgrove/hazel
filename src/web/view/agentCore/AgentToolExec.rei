let report_tool_exn: (string, exn) => unit;
module Utils = AgentUtils;
module ToolCallHandler = AgentToolCallHandler;
let add_tool_result_to_active_subtask:
  (
    ~tool_result: Haz3lcore.AgentToolResult.tool_result,
    ~action: Haz3lcore.CompositionActions.action,
    ~model: AgentModel.Model.t,
    ~chat_id: Haz3lcore.Id.t
  ) =>
  AgentModel.Model.t;
let mk_diff:
  (
    ~settings: Language.CoreSettings.t,
    ~old_editor: Haz3lcore.Editor.t,
    ~old_statics: Haz3lcore.CachedStatics.t,
    ~new_editor: Haz3lcore.Editor.t,
    Haz3lcore.CompositionActions.action
  ) =>
  option(Haz3lcore.AgentToolResult.diff);
let mk_segment_snapshots:
  (
    ~old_editor: Haz3lcore.Editor.t,
    ~new_editor: Haz3lcore.Editor.t,
    Haz3lcore.CompositionActions.action
  ) =>
  (option(string), option(string));
let execute_one_tool_call:
  (
    ~tool_call: Util.OpenRouter.Reply.Model.tool_call,
    ~model: AgentModel.Model.t,
    ~cell_editor: CellEditor.Model.t,
    ~settings: Settings.t,
    ~chat_id: Haz3lcore.Id.t
  ) =>
  (AgentModel.Model.t, Updated.t(CellEditor.Model.t), Message.Model.t);
