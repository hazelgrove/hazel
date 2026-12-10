let pricing_per_token:
  option(Util.OpenRouter.AvailableLLMs.Model.llm_info) => (float, float);
let chat_usage_totals: Chat.Model.t => (int, int);
let cost_payload:
  (
    ~chat: Chat.Model.t,
    ~active_llm: option(Util.OpenRouter.AvailableLLMs.Model.llm_info)
  ) =>
  Message.Model.cost_output;
let cost_fallback_text: Message.Model.cost_output => string;
let credits_payload:
  Util.OpenRouter.Credits.Model.t => Message.Model.credits_output;
let credits_fallback_text: Message.Model.credits_output => string;
let usage_payload:
  Util.OpenRouter.KeyInfo.Model.t => Message.Model.usage_output;
let usage_fallback_text: Message.Model.usage_output => string;
let help_fallback_text: Message.Model.help_output => string;
let key_fallback_text: string => string;
let fetch_credits_for_slash:
  (
    ~api_key: string,
    ~chat_id: Haz3lcore.Id.t,
    ~schedule_action: AgentAction.t => unit
  ) =>
  unit;
let fetch_key_for_slash:
  (
    ~api_key: string,
    ~chat_id: Haz3lcore.Id.t,
    ~schedule_action: AgentAction.t => unit
  ) =>
  unit;
