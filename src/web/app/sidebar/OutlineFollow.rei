open Virtual_dom.Vdom;
/* Focus the current row, opening the panel if necessary, or return to the editor. */
let enter: (~show: Effect.t(unit)) => Effect.t(unit);
let escape: Attr.t;
let row_id: Util.Id.t => string;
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
