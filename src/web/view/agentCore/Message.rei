module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type cost_output = {
    cost_model: string,
    cost_input_tokens: int,
    cost_output_tokens: int,
    cost_estimated_usd: option(float),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type credits_output = {
    credits_used: float,
    credits_total: float,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type usage_output = {
    usage_label: option(string),
    usage_is_free_tier: bool,
    usage_total: float,
    usage_daily: option(float),
    usage_weekly: option(float),
    usage_monthly: option(float),
    usage_limit: option(float),
    usage_remaining: option(float),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type help_entry = {
    help_name: string,
    help_description: string,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type help_output = {help_entries: list(help_entry)};
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type slash_command_payload =
    | CostOutput(cost_output)
    | CreditsOutput(credits_output)
    | UsageOutput(usage_output)
    | KeyOutput(string)
    | HelpOutput(help_output)
    | Notice(string)
    | SlashError(string);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type system_kind =
    | ApiFailure
    | DeveloperNotes
    | Prompt
    | Context
    | RetryNote
    | ResponseCancelled
    | SlashCommandOutput(slash_command_payload)
    | CompactionSummary(string);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type role =
    | Agent(option(Util.OpenRouter.Reply.Model.usage))
    | ToolResult(Haz3lcore.AgentToolResult.tool_result)
    | User
    | System(system_kind);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    id: Haz3lcore.Id.t,
    content: string,
    timestamp: float,
    role,
    api_message: option(Util.OpenRouter.Message.Model.t),
    children: list(Haz3lcore.Id.t),
    current_child: option(Haz3lcore.Id.t),
    reasoning: option(string),
    reasoning_duration_ms: option(int),
  };
};
module Utils: {
  let add_child: (Model.t, Haz3lcore.Id.t) => Model.t;
  let mk_prompt_message: string => Model.t;
  let mk_response_cancelled_message: (~content: string) => Model.t;
  let mk_slash_command_output_message:
    (~payload: Model.slash_command_payload, ~content: string) => Model.t;
  let mk_retry_note_message:
    (~content: string, ~sent_to_api: bool, ~deliver_as_user_on_api: bool) =>
    Model.t;
  let mk_developer_notes_message: string => Model.t;
  let mk_agent_message:
    (
      ~tool_calls: list(Util.OpenRouter.Reply.Model.tool_call)=?,
      ~reasoning: option(string)=?,
      ~reasoning_duration_ms: option(int)=?,
      string,
      option(Util.OpenRouter.Reply.Model.usage)
    ) =>
    Model.t;
  let mk_tool_result_message: Haz3lcore.AgentToolResult.tool_result => Model.t;
  let mk_user_message: string => Model.t;
  let context_snapshot_body_for_llm:
    (
      ~session_mode: AgentGlobals.Model.session_mode,
      ~cursor_context_content: string=?,
      string,
      string,
      string,
      string
    ) =>
    string;
  let mk_context_system_message: string => Model.t;
  let mk_context_message:
    (
      ~session_mode: AgentGlobals.Model.session_mode,
      ~cursor_context_content: string=?,
      string,
      string,
      string,
      string
    ) =>
    Model.t;
  let mk_api_failure_message: string => Model.t;
  let mk_compaction_summary: (~method: string, string) => Model.t;
  let json_of_message: Model.t => Util.API.Json.t;
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action =
    | SetToolResultExpanded(bool);
  let update: (action, Model.t) => Model.t;
};
