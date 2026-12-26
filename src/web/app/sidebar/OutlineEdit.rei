open Virtual_dom.Vdom;
/* One per mounted outline. Keyboard selection and drag marks live on
   visible rows, just as the browsing cursor does. */
type t;
let create: unit => t;
let attrs:
  (t, ~edit: (list(Util.Id.t), Haz3lcore.EntryEdit.op) => Effect.t(unit)) =>
  list(Attr.t);
let menu:
  (t, ~edit: (list(Util.Id.t), Haz3lcore.EntryEdit.op) => Effect.t(unit)) =>
  Node.t;
let button: (t, Util.Id.t) => Node.t;
let click: (~jump: unit => Effect.t(unit)) => Attr.t;
