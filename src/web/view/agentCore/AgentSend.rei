module ToolUtils = AgentToolUtils;
module Utils = AgentUtils;
module Action = AgentAction;
let max_api_retries: int;
let is_retryable_api_error: int => bool;
let format_api_error_content: (~code: int, ~message: string) => string;
let pending_main_stream_handle: ref(option(Util.API.streaming_handle));
let defer_dispatch_send: ref((unit => unit) => unit);
let eval_wait_interval_ms: float;
let max_eval_wait_attempts: ref(int);
let eval_wait_attempts: ref(int);
let defer_eval_wait: ref((float, unit => unit) => unit);
let eval_settled: EvalResult.Model.t => bool;
let abort_main_stream_handle: unit => unit;
let max_empty_retries: int;
let tool_allowed_in_mode: (AgentGlobals.Model.session_mode, string) => bool;
let enabled_tools:
  (~mode: AgentGlobals.Model.session_mode, AgentModel.Model.prompting) =>
  list(Util.API.Json.t);
let backoff_ms: int => float;
let chat_naming_model_id: string;
let request_chat_name:
  (
    ~api_key: string,
    ~user_message: string,
    ~schedule_action: Action.t => unit,
    ~chat_id: Haz3lcore.Id.t
  ) =>
  unit;
let send_llm_request:
  (
    ~api_key: string,
    ~payload: Util.OpenRouter.Payload.Model.t,
    ~schedule_action: Action.t => unit,
    ~chat_id: Haz3lcore.Id.t,
    ~retry_attempt: int,
    ~main_flight_seq: int
  ) =>
  unit;
let busy_for_send: AgentModel.Model.t => bool;
let enqueue_while_busy:
  (AgentModel.Model.t, Haz3lcore.Id.t, string) => AgentModel.Model.t;
let dispatch_send:
  (
    ~api_key: option(string),
    ~llm_id: option(string),
    ~reasoning_effort: option(Util.OpenRouter.Payload.Model.effort_level),
    ~session_mode: AgentGlobals.Model.session_mode,
    Haz3lcore.Id.t,
    AgentModel.Model.t,
    Action.t => unit
  ) =>
  AgentModel.Model.t;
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
