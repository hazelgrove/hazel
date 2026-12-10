let format_duration_ms: float => string;
let view:
  (
    ~globals: Globals.t,
    ~agent_model: Agent.Model.t,
    ~agent_inject: Agent.Update.Action.t => Virtual_dom.Vdom.Effect.t(unit),
    ~signal: Editors.View.signal => Virtual_dom.Vdom.Effect.t(unit),
    ~code_with_statics: CodeWithStatics.Model.t
  ) =>
  Util.WebUtil.Node.t;
