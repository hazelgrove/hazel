module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type screen =
    | MainMenu
    | AgentChatInterface;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type session_mode =
    | Converse
    | Edit
    | Plan;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    active_screen: screen,
    api_key: Util.ApiKey.slot,
    key_refusal: option(Util.ApiKey.refusal),
    active_llm: option(Util.OpenRouter.AvailableLLMs.Model.llm_info),
    available_llms: Util.OpenRouter.AvailableLLMs.Model.t,
    model_filter: string,
    only_free_models: bool,
    reasoning_effort: option(Util.OpenRouter.Payload.Model.effort_level),
    show_thinking: bool,
    session_mode,
    collapse_top_bar: bool,
  };
};
let session_mode_label: Model.session_mode => string;
let init: unit => Model.t;
let get_active_llm_id: Model.t => option(string);
let context_length_for_active: Model.t => option(int);
let effective_context_meter_limit: int => int;
let context_meter_limit_for_active: Model.t => option(int);
let active_supports_reasoning: Model.t => bool;
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action =
    | SetApiKey(Util.ApiKey.slot)
    | RemoveApiKey
    | SetKeyRefusal(option(Util.ApiKey.refusal))
    | ReloadModels
    | SetActiveLlm(Util.OpenRouter.AvailableLLMs.Model.llm_info)
    | SetAvailableLLMs(Util.OpenRouter.AvailableLLMs.Model.t)
    | SetModelFilter(string)
    | SetOnlyFreeModels(bool)
    | SetReasoningEffort(option(Util.OpenRouter.Payload.Model.effort_level))
    | ToggleShowThinking
    | ToggleCollapseTopBar
    | CycleSessionMode
    | SwitchInterface(Model.screen);
  let update: (action, Model.t, action => unit) => Model.t;
};
