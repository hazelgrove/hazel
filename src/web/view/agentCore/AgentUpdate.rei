module ToolUtils = AgentToolUtils;
module Utils = AgentUtils;
module Action = AgentAction;
let update:
  (
    Action.t,
    AgentModel.Model.t,
    CellEditor.Model.t,
    Settings.t,
    Action.t => unit
  ) =>
  (AgentModel.Model.t, Updated.t(CellEditor.Model.t));
