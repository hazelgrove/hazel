let init: unit => AgentModel.Model.t;
let append_message:
  (~chat_id: Haz3lcore.Id.t, Message.Model.t, AgentModel.Model.t) =>
  AgentModel.Model.t;
let clear_pending_assistant_stream: AgentModel.Model.t => AgentModel.Model.t;
let test_results_for_context: option(Language.TestResults.t) => string;
let llm_context_snapshot_text:
  (
    ~for_compaction: bool=?,
    ~session_mode: AgentGlobals.Model.session_mode,
    ~cell_result: EvalResult.Model.t,
    CodeWithStatics.Model.t,
    Chat.Model.t
  ) =>
  string;
let update_context:
  (
    ~session_mode: AgentGlobals.Model.session_mode,
    ~test_results: Language.TestResults.t=?,
    AgentModel.Model.t,
    CodeWithStatics.Model.t,
    Haz3lcore.Id.t
  ) =>
  AgentModel.Model.t;
