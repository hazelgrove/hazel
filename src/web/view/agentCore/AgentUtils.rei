let init: unit => AgentModel.Model.t;
let append_to_chat_system:
  (~chat_id: Haz3lcore.Id.t, Message.Model.t, ChatSystem.Model.t) =>
  ChatSystem.Model.t;
let append_message:
  (~chat_id: Haz3lcore.Id.t, Message.Model.t, AgentModel.Model.t) =>
  AgentModel.Model.t;
let clear_pending_assistant_stream: AgentModel.Model.t => AgentModel.Model.t;
let test_results_for_context: option(Language.TestResults.t) => string;
let llm_context_snapshot_text:
  (
    ~session_mode: AgentGlobals.Model.session_mode,
    ~cell_result: EvalResult.Model.t,
    CodeWithStatics.Model.t,
    Chat.Model.t
  ) =>
  string;
let context_memo:
  ref(
    option(
      (
        Haz3lcore.Zipper.t,
        Language.Statics.Map.t,
        Language.Dynamics.Map.t,
        Haz3lcore.AgentContext.Model.t,
        string,
        string,
      ),
    ),
  );
let update_context:
  (
    ~session_mode: AgentGlobals.Model.session_mode,
    ~test_results: Language.TestResults.t=?,
    AgentModel.Model.t,
    CodeWithStatics.Model.t,
    Haz3lcore.Id.t
  ) =>
  AgentModel.Model.t;
