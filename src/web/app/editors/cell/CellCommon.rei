let simple_cell_item:
  list(Virtual_dom.Vdom.Node.t) => Virtual_dom.Vdom.Node.t;
let caption: (~rest: string=?, string) => Virtual_dom.Vdom.Node.t;
let simple_cell_view:
  (~key: string=?, list(Virtual_dom.Vdom.Node.t)) => Virtual_dom.Vdom.Node.t;
let report_footer_view:
  list(Virtual_dom.Vdom.Node.t) => Virtual_dom.Vdom.Node.t;
let panel:
  (
    ~key: string=?,
    ~classes: list(string)=?,
    list(Virtual_dom.Vdom.Node.t),
    ~footer: option(Virtual_dom.Vdom.Node.t)
  ) =>
  Virtual_dom.Vdom.Node.t;
let title_cell: string => Virtual_dom.Vdom.Node.t;
let wrong_impl_caption:
  (~inject_delete: int => Virtual_dom__.Effect.t(unit), string, int) =>
  Virtual_dom.Vdom.Node.t;
