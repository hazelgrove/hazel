/* The OpenRouter chat API: request payloads, replies, prompt-cache
   diagnostics, the model list, credits and key info. */

module Reply: {
  module Model: {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type usage = {
      prompt_tokens: int,
      completion_tokens: int,
      total_tokens: int,
      cache_read_input_tokens: option(int),
      cache_creation_input_tokens: option(int),
      cost: option(float),
      upstream_inference_cost: option(float),
      cache_write_tokens: option(int),
      model_id: option(string),
    };
    [@deriving (show({with_path: false}), sexp, yojson)]
    type tool_call = {
      id: string,
      name: string,
      args: API.Json.t,
    };
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = {
      content: string,
      tool_calls: list(tool_call),
      usage: option(usage),
      reasoning: option(string),
    };
  };
};
module Message: {
  module Model: {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type role =
      | System
      | Developer
      | User
      | Assistant
      | Tool(Reply.Model.tool_call);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = {
      role,
      content: string,
      tool_calls: list(Reply.Model.tool_call),
      cache_anchor: bool,
    };
  };
  module Utils: {
    let string_of_role: Model.role => string;
    let json_of_tool_call: Reply.Model.tool_call => API.Json.t;
    let json_of_message: Model.t => API.Json.t;
    let mk_assistant_msg:
      (~tool_calls: list(Reply.Model.tool_call)=?, string) => Model.t;
    let mk_user_msg: string => Model.t;
    let mk_developer_msg: string => Model.t;
    let mk_system_msg: string => Model.t;
    let mk_tool_msg: (string, Reply.Model.tool_call) => Model.t;
  };
};
module CacheDiag: {
  let log: ref(bool);
  let prev_norm: ref(list(string));
  let pending: ref(string);
  let norm: Message.Model.t => string;
  let total_chars: list(string) => int;
  let common_prefix_chars: (list(string), list(string)) => int;
  let note_request:
    (
      ~model_id: string,
      ~cache_enabled: bool,
      ~breakpoints: list(string),
      list(Message.Model.t)
    ) =>
    unit;
  let note_response:
    (~cache_read: option(int), ~cache_creation: option(int)) => unit;
};
module Payload: {
  module Model: {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type effort_level =
      | Low
      | Medium
      | High;
    [@deriving (show({with_path: false}), sexp, yojson)]
    type reasoning =
      | Effort(effort_level)
      | MaxTokens(int)
      | Exclude(bool);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = {
      model_id: string,
      reasoning: option(reasoning),
      temperature: float,
      top_p: float,
      tools: list(API.Json.t),
      stream: bool,
      messages: list(Message.Model.t),
      session_id: option(string),
    };
  };
  module Utils: {
    let string_of_effort_level: Model.effort_level => string;
    let mk_default:
      (
        ~model_id: string,
        ~messages: list(Message.Model.t),
        ~tools: list(API.Json.t),
        ~reasoning: Model.reasoning=?,
        ~session_id: option(string)=?,
        unit
      ) =>
      Model.t;
    let mk_reasoning: Model.reasoning => API.Json.t;
    let cache_control_provider_prefixes: list(string);
    let supports_cache_control: string => bool;
    let json_of_payload: (~payload: Model.t) => API.Json.t;
  };
};
module Model: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type error = {
    message: string,
    code: int,
  };
  type result =
    | Reply(Reply.Model.t)
    | Error(error);
};
module Utils: {
  let chat:
    (~key: string, ~body: API.Json.t, ~handler: option(API.Json.t) => unit) =>
    unit;
  let start_chat:
    (
      ~payload: Payload.Model.t,
      ~key: string,
      ~handler: option(API.Json.t) => unit
    ) =>
    unit;
  let num_field: (API.Json.t, string) => option(float);
  let of_usage: API.Json.t => option(Reply.Model.usage);
  let message_content_string: API.Json.t => option(string);
  let object_content_string: API.Json.t => option(string);
  let first_choice_delta: API.Json.t => option(API.Json.t);
  let first_message_content_and_reasoning:
    API.Json.t => (option(string), option(string));
  let parse_tool_args: API.Json.t => API.Json.t;
  let parse_tool_call: API.Json.t => option(Reply.Model.tool_call);
  let parse_tool_calls: API.Json.t => list(Reply.Model.tool_call);
  let parse_errs: API.Json.t => option(Model.error);
  let error_of_http_failure: (~status: int, ~body: string) => Model.error;
  let error_chunk_of_http_failure: (~status: int, ~body: string) => API.Json.t;
  let handle_chat:
    (~db: string => unit=?, option(API.Json.t)) => option(Model.result);
  module StreamAccumulator: {
    type partial_tool_call = {
      id: ref(option(string)),
      name: ref(option(string)),
      args_buf: Core.Buffer.t,
    };
    type delta = {
      content_delta: string,
      reasoning_delta: string,
    };
    type t = {
      content: Core.Buffer.t,
      reasoning: Core.Buffer.t,
      tool_calls: Core.Hashtbl.t(int, partial_tool_call),
      usage: ref(option(Reply.Model.usage)),
      error: ref(option(Model.error)),
    };
    let create: unit => t;
    let absorb_one_tool_call: (t, API.Json.t) => unit;
    let absorb_tool_calls: (t, API.Json.t) => unit;
    let raw_first_choice_content_reasoning:
      API.Json.t => (option(string), option(string));
    let feed: (t, API.Json.t) => delta;
    let finalize_tool_calls: t => list(Reply.Model.tool_call);
    let finalize: t => Model.result;
  };
  let start_streaming_chat:
    (
      ~payload: Payload.Model.t,
      ~key: string,
      ~on_chunk: API.Json.t => unit,
      ~on_done: unit => unit
    ) =>
    API.streaming_handle;
};
module AvailableLLMs: {
  module Model: {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type pricing = {
      prompt: string,
      completion: string,
    };
    [@deriving (show({with_path: false}), sexp, yojson)]
    type llm_info = {
      id: string,
      name: string,
      pricing,
      context_length: option(int),
      supports_reasoning: bool,
    };
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = list(llm_info);
  };
  let recommended_entries: list((string, string));
  let recommended_tagline: Model.llm_info => option(string);
  let is_free: Model.llm_info => bool;
  module Utils: {
    let get_models:
      (~key: string, ~handler: option(API.Json.t) => unit) => unit;
    let has_required_parameters: option(API.Json.t) => bool;
    let parse_available_models_response: API.Json.t => option(Model.t);
  };
};
module Credits: {
  module Model: {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = {
      total_credits: float,
      total_usage: float,
    };
  };
  module Utils: {
    let get_credits:
      (~key: string, ~handler: option(API.Json.t) => unit) => unit;
    let num: API.Json.t => option(float);
    let parse_credits_response: API.Json.t => option(Model.t);
  };
};
module KeyInfo: {
  module Model: {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = {
      label: option(string),
      limit: option(float),
      limit_remaining: option(float),
      usage: float,
      usage_daily: option(float),
      usage_weekly: option(float),
      usage_monthly: option(float),
      is_free_tier: bool,
    };
  };
  module Utils: {
    let get_key: (~key: string, ~handler: option(API.Json.t) => unit) => unit;
    let num_opt: option(API.Json.t) => option(float);
    let str_opt: option(API.Json.t) => option(string);
    let bool_or: (option(API.Json.t), bool) => bool;
    let parse_key_response: API.Json.t => option(Model.t);
  };
};
