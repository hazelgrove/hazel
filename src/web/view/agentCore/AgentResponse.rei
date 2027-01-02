module Utils = AgentUtils;
module Action = AgentAction;
let handle_llm_response:
  (
    Util.OpenRouter.Reply.Model.t,
    Haz3lcore.Id.t,
    int,
    int,
    AgentModel.Model.t,
    CellEditor.Model.t,
    Settings.t,
    Action.t => unit
  ) =>
  (AgentModel.Model.t, Updated.t(CellEditor.Model.t));
