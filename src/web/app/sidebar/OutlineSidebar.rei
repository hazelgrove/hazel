type cache;
let create: unit => cache;
let view:
  (
    ~inject: Globals.Action.t => Ui_effect.t(unit),
    ~marked: option(Util.Id.t),
    ~marks: OutlineTree.t,
    cache,
    Haz3lcore.Outline.t
  ) =>
  Virtual_dom.Vdom.Node.t;
