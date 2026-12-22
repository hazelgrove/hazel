let row_view: (~globals: Globals.t, NutMenu.row) => Util.WebUtil.Node.t;
let view:
  (
    ~globals: Globals.t,
    ~editors_inject: Editors.Update.t => Virtual_dom.Vdom.Effect.t(unit)
  ) =>
  Util.WebUtil.Node.t;
