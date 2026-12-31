open Virtual_dom.Vdom;
let details_toggle: (~globals: Globals.t) => Node.t;
let context_toggle: (~globals: Globals.t) => Node.t;
let view:
  (
    ~globals: Globals.t,
    ~details: TypeOutlineView.place => list(Node.t),
    ~context: unit => Node.t
  ) =>
  Node.t;
