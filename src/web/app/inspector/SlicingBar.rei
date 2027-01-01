let view:
  (
    ~globals: Globals.t,
    ~probe: Haz3lcore.Action.probe => Ui_effect.t(unit),
    ~edit: Haz3lcore.Action.t => Ui_effect.t(unit),
    ~refresh: unit => Ui_effect.t(unit),
    ~folds_changed: bool,
    ~reset_folds: unit => Ui_effect.t(unit),
    ~dynamics: Language.Sample.Map.t,
    ~syntax: Haz3lcore.CachedSyntax.t,
    Haz3lcore.ZipperBase.t,
    Language.Statics.Map.t
  ) =>
  Virtual_dom.Vdom.Node.t;
