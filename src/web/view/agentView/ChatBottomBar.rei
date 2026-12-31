let view:
  (
    ~globals: Globals.t,
    ~agent_model: Agent.Model.t,
    ~agent_inject: Agent.Update.Action.t => Virtual_dom.Vdom.Effect.t(unit),
    ~signal: Editors.View.signal => Virtual_dom.Vdom.Effect.t(unit),
    ~chunked_chat: ChunkedUIChat.Model.t,
    ~current_chat_id: Haz3lcore.Id.t
  ) =>
  Util.WebUtil.Node.t;
