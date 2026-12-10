let keep_focus: Util.WebUtil.Attr.t;
let colors_and_keys:
  (~editors_inject: Editors.Update.t => Virtual_dom.Vdom.Effect.t(unit)) =>
  NutMenu.section;
let sections:
  (
    ~globals: Globals.t,
    ~editors_inject: Editors.Update.t => Virtual_dom.Vdom.Effect.t(unit)
  ) =>
  list(NutMenu.section);
let row_text: NutMenu.row => string;
let matches: (string, string) => bool;
let desc: string => Util.WebUtil.Node.t;
let row_view: (~globals: Globals.t, NutMenu.row) => Util.WebUtil.Node.t;
let section_view:
  (~globals: Globals.t, ~query: string, NutMenu.section) =>
  option(Util.WebUtil.Node.t);
let view:
  (
    ~globals: Globals.t,
    ~editors_inject: Editors.Update.t => Virtual_dom.Vdom.Effect.t(unit)
  ) =>
  Util.WebUtil.Node.t;
