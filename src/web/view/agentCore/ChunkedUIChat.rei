module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type user_message = {
    content: string,
    origin_id: Haz3lcore.Id.t,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type agent_response_chunk = {
    content: list(Message.Model.t),
    agent_reasoning: list(string),
    tool_results: list(Haz3lcore.AgentToolResult.tool_result),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type compaction_notice = {
    method: string,
    content: string,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type chunk =
    | UserMessage(user_message)
    | AgentResponseChunk(agent_response_chunk)
    | CompactionNotice(compaction_notice)
    | ErrorMessage(string)
    | ResponseCancelledMessage(string)
    | SlashCommandOutputMessage(Message.Model.slash_command_payload);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    prompt: string,
    developer_notes: string,
    context: string,
    log: list(chunk),
  };
};
module Utils: {
  let mk_user_message_chunk: Message.Model.t => Model.chunk;
  let mk_agent_response_chunk: Message.Model.t => Model.chunk;
  let init: unit => Model.t;
  let curr_last_chunk: Model.t => option(Model.chunk);
  let with_agent_chunk:
    (Model.t, Model.agent_response_chunk => Model.agent_response_chunk) =>
    Model.t;
  let mk: Chat.Model.t => Model.t;
};
