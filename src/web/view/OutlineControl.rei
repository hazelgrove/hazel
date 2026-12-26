type t;
let create: unit => t;
let view:
  (~globals: Globals.t, CellEditor.Model.t, t) => Virtual_dom.Vdom.Node.t;
