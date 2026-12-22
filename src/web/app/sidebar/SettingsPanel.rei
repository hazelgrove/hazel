/* The settings' sections, as the panel lists them. */
let sections:
  (
    ~globals: Globals.t,
    ~editors_inject: Editors.Update.t => Virtual_dom.Vdom.Effect.t(unit)
  ) =>
  list(NutMenu.section);
let view:
  (
    ~globals: Globals.t,
    ~editors_inject: Editors.Update.t => Virtual_dom.Vdom.Effect.t(unit)
  ) =>
  Util.WebUtil.Node.t;
