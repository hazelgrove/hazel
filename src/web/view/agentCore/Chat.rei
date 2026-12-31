module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type program =
    | Unseen
    | Known(string)
    | UserEdited;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type current_view =
    | Messages
    | Workbench
    | AgentEditorView
    | StaticErrors
    | Prompt
    | DeveloperNotes
    | Tools;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    id: Haz3lcore.Id.t,
    title: string,
    message_map: Haz3lcore.Id.Map.t(Message.Model.t),
    root: Haz3lcore.Id.t,
    agent_view: Haz3lcore.AgentContext.Model.t,
    agent_workbench: Haz3lcore.AgentWorkbench.Model.t,
    context: option(Message.Model.t),
    [@yojson.default Unseen] [@sexp.default Unseen]
    program,
    created_at: float,
    current_view,
    pending_send_queue: list(string),
  };
};
module Utils: {
  let find_message_opt: (Haz3lcore.Id.t, Model.t) => option(Message.Model.t);
  let find_message: (Haz3lcore.Id.t, Model.t) => Message.Model.t;
  let linearize: Model.t => list(Message.Model.t);
  let api_messages_of_messages:
    list(Message.Model.t) => list(Util.OpenRouter.Message.Model.t);
  let json_of_messages:
    (list(Message.Model.t), option(string)) => Util.API.Json.t;
  let current_tail: Model.t => Message.Model.t;
  let parent_of: (Haz3lcore.Id.t, Model.t) => Message.Model.t;
  let update_message: (Message.Model.t, Model.t) => Model.t;
  let append: (Message.Model.t, Model.t) => Model.t;
  let overwrite_message: (Haz3lcore.Id.t, Message.Model.t, Model.t) => Model.t;
  let truncate: (Haz3lcore.Id.t, Model.t) => Model.t;
  let switch_branch:
    (~fork_id: Haz3lcore.Id.t, ~new_child_id: Haz3lcore.Id.t, Model.t) =>
    Model.t;
  let digest: string => string;
  let update_context:
    (
      ~program: string=?,
      ~session_mode: AgentGlobals.Model.session_mode,
      string,
      string,
      string,
      Model.t
    ) =>
    Model.t;
  let append_to_message_content: (Haz3lcore.Id.t, string, Model.t) => Model.t;
  let get: Model.t => list(Message.Model.t);
  let last_compaction_index:
    (int, option(int), list(Message.Model.t)) => option(int);
  let dialogue_slice_for_compaction_summary: Model.t => list(Message.Model.t);
  let messages_for_openrouter: Model.t => list(Message.Model.t);
  let api_messages_for_openrouter:
    Model.t => list(Util.OpenRouter.Message.Model.t);
  let context_meter_prompt_tokens: Model.t => option(int);
  let init: (~system_prompt: string, ~dev_notes: string) => Model.t;
};
module Update: {
  module Action: {
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type t =
      | AppendMessage(Message.Model.t)
      | SwitchBranch(Haz3lcore.Id.t, Haz3lcore.Id.t)
      | BranchOff(Haz3lcore.Id.t)
      | AgentContextAction(Haz3lcore.AgentContext.Update.action)
      | WorkbenchAction(Haz3lcore.AgentWorkbench.Update.Action.action)
      | UpdateContext(AgentGlobals.Model.session_mode, string, string, string)
      | AppendToMessageContent(Haz3lcore.Id.t, string)
      | OverwriteMessage(Haz3lcore.Id.t, Message.Model.t)
      | SwitchView(Model.current_view)
      | MessageAction(Haz3lcore.Id.t, Message.Update.action)
      | SetTitle(string);
  };
  let update: (Action.t, Model.t) => AgentResult.Result.t(Model.t);
};
