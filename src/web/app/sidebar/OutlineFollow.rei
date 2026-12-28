open Virtual_dom.Vdom;
/* Decide where the focus command will go, even before the panel mounts. */
let shortcut:
  (
    ~closed: bool,
    ~inside: bool,
    ~marked: option('row),
    ~fallback: unit => 'row
  ) =>
  [
    | `Open
    | `Editor
    | `Focus('row)
  ];

type action =
  | Row(int)
  | Parent
  | Toggle
  | Jump
  | Editor
  | Stay
  | Unhandled;
/* [position] gives the focused index and number of visible rows. */
let navigate:
  (~expanded: option(bool), ~position: unit => (int, int), string) => action;
/* Focus the current row, opening the panel if necessary, or return to the editor. */
let enter: (~show: Effect.t(unit)) => Effect.t(unit);
let escape: Attr.t;
let row_id: Util.Id.t => string;
/* The inverse of row_id. */
let id_of_row: string => option(Util.Id.t);
let focused_row: unit => option(Util.Id.t);
let keys:
  (
    ~parent: option(Util.Id.t),
    ~expanded: option(bool),
    ~toggle: unit => Effect.t(unit),
    ~jump: unit => Effect.t(unit)
  ) =>
  Attr.t;
/* Bring a newly marked row into view after the page has been laid out. */
let reveal: Attr.t;
let after_edit: option(Util.Id.t) => unit;
