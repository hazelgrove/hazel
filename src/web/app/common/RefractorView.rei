let mk_data:
  (
    ~tail: option(Util.Id.t)=?,
    ~owner: int,
    ~refractors: Haz3lcore.Zipper.Refractor.Map.t,
    ~syntax: Haz3lcore.CachedSyntax.t,
    ~indicated: option(Haz3lcore.Indicated.piece),
    ~statics: Language.Statics.Map.t,
    ~dynamics: Language.Dynamics.Map.t,
    ~sample_focus: Language.Sample.Focus.t,
    ~editor_active: bool,
    ~read_only: bool,
    ~visible: Globals.VisibleRows.t=?,
    ~refractor_rows: Haz3lcore.Id.Map.t(int)=?,
    unit
  ) =>
  list(ProjectorView.Model.projector_data);
let all:
  (
    Haz3lcore.Action.t => Ui_effect.t(unit),
    Virtual_dom.Vdom.Effect.t(unit),
    FontMetrics.t,
    ~drawer: Util.Id.t => option(Virtual_dom.Vdom.Node.t)=?,
    ~core_settings: Language.CoreSettings.t,
    list(ProjectorView.Model.projector_data),
    list(Haz3lcore.Id.t)
  ) =>
  list(Util.WebUtil.Node.t);

let proofs:
  (
    ~font_metrics: FontMetrics.t,
    ~syntax: Haz3lcore.CachedSyntax.t,
    ~groups: list((Util.Id.t, 'a)),
    ~view: (Util.Id.t, 'a) => option(Util.WebUtil.Node.t)
  ) =>
  list(Util.WebUtil.Node.t);
