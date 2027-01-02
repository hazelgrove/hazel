module Utils = AgentUtils;
module ToolCallHandler = AgentToolCallHandler;
let execute_one_tool_call:
  (
    ~tool_call: Util.OpenRouter.Reply.Model.tool_call,
    ~model: AgentModel.Model.t,
    ~cell_editor: CellEditor.Model.t,
    ~settings: Settings.t,
    ~chat_id: Haz3lcore.Id.t
  ) =>
  (AgentModel.Model.t, Updated.t(CellEditor.Model.t), Message.Model.t);
