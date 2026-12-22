let view:
  (
    ~globals: Globals.t,
    ~editors_inject: Editors.Update.t => Virtual_dom.Vdom.Effect.t(unit),
    ~editors: Editors.Model.t,
    ~signal: Editors.View.signal => Virtual_dom.Vdom.Effect.t(unit)
  ) =>
  Util.WebUtil.Node.t;
