let view:
  (
    ~globals: Globals.t,
    ~signal: Editors.View.signal => Virtual_dom.Vdom.Effect.t(unit)
  ) =>
  Util.WebUtil.Node.t;
