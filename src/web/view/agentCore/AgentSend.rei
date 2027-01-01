module ToolUtils = AgentToolUtils;
module Utils = AgentUtils;
module Action = AgentAction;
let format_api_error_content: (~code: int, ~message: string) => string;
let defer_dispatch_send: ref((unit => unit) => unit);
let max_eval_wait_attempts: ref(int);
let eval_wait_attempts: ref(int);
let defer_eval_wait: ref((float, unit => unit) => unit);
let eval_settled: EvalResult.Model.t => bool;
let abort_main_stream_handle: unit => unit;
let busy_chat: AgentModel.Model.t => option(Haz3lcore.Id.t);
let max_empty_retries: int;
let tool_allowed_in_mode: (AgentGlobals.Model.session_mode, string) => bool;
let tool_enabled:
  (
    ~mode: AgentGlobals.Model.session_mode,
    AgentModel.Model.prompting,
    string
  ) =>
  bool;
let backoff_ms: int => float;
let defer_follow_up_llm:
  (AgentModel.Model.t, Haz3lcore.Id.t, Action.t => unit) => AgentModel.Model.t;
let schedule_flush_pending_if_idle_for_chat:
  (AgentModel.Model.t, Haz3lcore.Id.t, Action.t => unit) => unit;
let send_message:
  (
    Message.Model.t,
    Haz3lcore.Id.t,
    AgentModel.Model.t,
    CellEditor.Model.t,
    Action.t => unit
  ) =>
  (AgentModel.Model.t, Updated.t(CellEditor.Model.t));
let handle_dispatch_send:
  (
    Haz3lcore.Id.t,
    AgentModel.Model.t,
    CellEditor.Model.t,
    Settings.t,
    Action.t => unit
  ) =>
  (AgentModel.Model.t, Updated.t(CellEditor.Model.t));
let stop_agentic_loop:
  (AgentModel.Model.t, CellEditor.Model.t, Action.t => unit) =>
  (AgentModel.Model.t, Updated.t(CellEditor.Model.t));
let flush_pending_send:
  (Haz3lcore.Id.t, AgentModel.Model.t, CellEditor.Model.t, Action.t => unit) =>
  (AgentModel.Model.t, Updated.t(CellEditor.Model.t));
let handle_api_error_response:
  (
    Haz3lcore.Id.t,
    Message.Model.t,
    AgentModel.llm_error_origin,
    AgentModel.Model.t,
    CellEditor.Model.t,
    Action.t => unit
  ) =>
  (AgentModel.Model.t, Updated.t(CellEditor.Model.t));
let retry_api_error:
  (
    Haz3lcore.Id.t,
    int,
    AgentModel.Model.t,
    CellEditor.Model.t,
    Action.t => unit
  ) =>
  (AgentModel.Model.t, Updated.t(CellEditor.Model.t));
let do_retry_api_send:
  (
    Haz3lcore.Id.t,
    int,
    AgentModel.Model.t,
    CellEditor.Model.t,
    Settings.t,
    Action.t => unit
  ) =>
  (AgentModel.Model.t, Updated.t(CellEditor.Model.t));
let retry_empty_response:
  (
    Haz3lcore.Id.t,
    int,
    AgentModel.Model.t,
    CellEditor.Model.t,
    Settings.t,
    Action.t => unit
  ) =>
  (AgentModel.Model.t, Updated.t(CellEditor.Model.t));
