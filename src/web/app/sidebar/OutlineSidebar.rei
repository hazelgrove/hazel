type cache;
let create: (~folded: list(Util.Id.t)=?, unit) => cache;
/* Number of individual row views made so far. */
let built: cache => int;
let folded: cache => list(Util.Id.t);
let toggle: (cache, Util.Id.t) => unit;
let view:
  (
    ~zoom: Util.Id.t => Ui_effect.t(unit)=?,
    ~open_cell: Util.Id.t => Ui_effect.t(unit)=?,
    ~rename: Util.Id.t => Ui_effect.t(unit)=?,
    ~overrides: list((string, option(string)))=?,
    ~context: OutlineEdit.context=?,
    ~edit: (list(Util.Id.t), Haz3lcore.EntryEdit.op) => Ui_effect.t(unit)=?,
    ~jump: Util.Id.t => Ui_effect.t(unit),
    ~toggle: Util.Id.t => Ui_effect.t(unit),
    ~path: list(Haz3lcore.Outline.entry),
    ~marks: OutlineTree.t,
    cache,
    Haz3lcore.Outline.t
  ) =>
  Virtual_dom.Vdom.Node.t;
