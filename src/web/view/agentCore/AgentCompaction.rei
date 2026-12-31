module Utils = AgentUtils;
module Action = AgentAction;
let abort_compaction_stream_handle: unit => unit;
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
