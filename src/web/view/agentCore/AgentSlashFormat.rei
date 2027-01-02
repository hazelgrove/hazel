let cost_payload:
  (
    ~chat: Chat.Model.t,
    ~active_llm: option(Util.OpenRouter.AvailableLLMs.Model.llm_info)
  ) =>
  Message.Model.cost_output;
let cost_fallback_text: Message.Model.cost_output => string;
let credits_fallback_text: Message.Model.credits_output => string;
let usage_fallback_text: Message.Model.usage_output => string;
let help_fallback_text: Message.Model.help_output => string;
let key_fallback_text: Util.ApiKey.hint => string;
let fetch_credits_for_slash:
  (
    ~api_key: Util.ApiKey.t,
    ~chat_id: Haz3lcore.Id.t,
    ~schedule_action: AgentAction.t => unit
  ) =>
  unit;
let fetch_key_for_slash:
  (
    ~api_key: Util.ApiKey.t,
    ~chat_id: Haz3lcore.Id.t,
    ~schedule_action: AgentAction.t => unit
  ) =>
  unit;
