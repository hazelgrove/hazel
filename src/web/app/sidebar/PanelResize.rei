open Virtual_dom.Vdom;
type side =
  | Left
  | Right;
/* The saved width on the panel and the separator on its inner edge.
   Dragging previews locally. Release or an arrow key saves a width. */
let width_attr: int => Attr.t;
let view:
  (
    ~side: side,
    ~minimum: int,
    ~maximum: int,
    ~save: int => Effect.t(unit),
    int
  ) =>
  Node.t;
