open Virtual_dom.Vdom;
/* One per mounted outline. Keyboard selection and drag marks live on
   visible rows, just as the browsing cursor does. */
type context = {
  root: Haz3lcore.Sort.t,
  program: Haz3lcore.Segment.t,
  paths: Haz3lcore.EntryPath.t,
  entries: Haz3lcore.Outline.t,
};
type handlers = {
  rename: Util.Id.t => Effect.t(unit),
  open_cell: Util.Id.t => Effect.t(unit),
  zoom: Util.Id.t => Effect.t(unit),
  edit: (list(Util.Id.t), Haz3lcore.EntryEdit.op) => Effect.t(unit),
  overrides: list((string,option(string))),
};
type t;
let update: (t, option(context)) => unit;
let create: unit => t;
let attrs:
  (t, handlers) =>
  list(Attr.t);
let menu:
  (t, handlers) =>
  Node.t;
let button: (t, Util.Id.t) => Node.t;
let click: (t, Util.Id.t, ~jump: unit => Effect.t(unit)) => Attr.t;
