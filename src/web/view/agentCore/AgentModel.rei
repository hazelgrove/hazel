[@deriving (show({ with_path: false }), sexp, yojson)]
type llm_error_origin =
  | MainRequest(int)
  | CompactionRequest(int);
let next_flight: unit => int;
module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type prompting = {
    system_prompt: string,
    dev_notes: string,
    tools: list(Util.API.Json.t),
    disabled_tool_names: list(string),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    chat_system: ChatSystem.Model.t,
    prompting,
    active_timeline_node: option(int),
    awaiting_response: option(Haz3lcore.Id.t),
    restore_editor_state: option(Haz3lcore.Segment.t),
    last_empty_retry_attempt: option(int),
    last_active_task_nudge_attempt: option(int),
    tools_view_expanded: list(string),
    compaction_in_progress: option(Haz3lcore.Id.t),
    compaction_method_override: option(string),
    main_llm_seq: int,
    compaction_llm_seq: int,
    pending_ignore_main_reply_seq: option(int),
    pending_ignore_compaction_reply_seq: option(int),
    pending_dispatch_send: option(Haz3lcore.Id.t),
    pending_names: list((Haz3lcore.Id.t, int)),
    pending_assistant_content: string,
    pending_assistant_reasoning: string,
  };
  let reset_transients: t => t;
};
module Persistent: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Model.t;
  let prompt_sentinel: string;
  let current_prompt: unit => string;
  let map_prompt_messages:
    (Message.Model.t => Message.Model.t, ChatSystem.Model.t) =>
    ChatSystem.Model.t;
  let persist: Model.t => t;
  let unpersist: t => Model.t;
};
