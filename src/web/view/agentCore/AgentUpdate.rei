module ToolUtils = AgentToolUtils;
module Utils = AgentUtils;
module Action = AgentAction;
let defer_dispatch_send: ref((unit => unit) => unit);
let defer_eval_wait: ref((float, unit => unit) => unit);
let max_eval_wait_attempts: ref(int);
let tool_allowed_in_mode: (AgentGlobals.Model.session_mode, string) => bool;
let backoff_ms: int => float;
let format_api_error_content: (~code: int, ~message: string) => string;
let release_if_missing:
  (~present: Haz3lcore.Id.t => bool, AgentModel.Model.t) => AgentModel.Model.t;
let update:
  (
    Action.t,
    AgentModel.Model.t,
    CellEditor.Model.t,
    Settings.t,
    Action.t => unit
  ) =>
  (AgentModel.Model.t, Updated.t(CellEditor.Model.t));
