module Utils = AgentUtils;
module Action = AgentAction;
let pending_compaction_stream_handle: ref(option(Util.API.streaming_handle));
let abort_compaction_stream_handle: unit => unit;
let compaction_context_snapshot_message:
  (
    ~session_mode: AgentGlobals.Model.session_mode,
    AgentModel.Model.t,
    CellEditor.Model.t,
    Haz3lcore.Id.t
  ) =>
  Message.Model.t;
let compaction_summary_method_label: string;
let send_compaction_request:
  (
    ~api_key: string,
    ~llm_id: string,
    ~messages: list(Util.OpenRouter.Message.Model.t),
    ~schedule_action: Action.t => unit,
    ~chat_id: Haz3lcore.Id.t,
    ~compaction_flight_seq: int
  ) =>
  unit;
let compaction_unavailable:
  (~manual: bool, ~chat_id: Haz3lcore.Id.t, string, AgentModel.Model.t) =>
  AgentModel.Model.t;
let maybe_start_compaction:
  (
    ~manual: bool,
    ~model: AgentModel.Model.t,
    ~chat_id: Haz3lcore.Id.t,
    ~settings: Settings.t,
    ~schedule_action: Action.t => unit,
    ~cell_editor: CellEditor.Model.t
  ) =>
  AgentModel.Model.t;
let handle_compaction_reply:
  (
    Util.OpenRouter.Reply.Model.t,
    Haz3lcore.Id.t,
    int,
    AgentModel.Model.t,
    CellEditor.Model.t
  ) =>
  (AgentModel.Model.t, Updated.t(CellEditor.Model.t));
