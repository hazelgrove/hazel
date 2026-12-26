open Virtual_dom.Vdom;
/* Alt+O at page level. None in modes without an outline. */
let enter: (~show: Effect.t(unit)) => option(Effect.t(unit));
let escape: Attr.t;
let row_id: Util.Id.t => string;
/* The inverse of row_id. */
let id_of_row: string => option(Util.Id.t);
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
let after_edit: unit => unit;
