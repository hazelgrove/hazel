let measurement_of_term:
  (Haz3lcore.Id.t, Haz3lcore.TermData.t, Haz3lcore.Measured.t) =>
  option(Haz3lcore.Measured.measurement);
let row_range:
  (
    ~refractor_rows: Haz3lcore.Id.Map.t(int),
    Haz3lcore.Id.t,
    Haz3lcore.Measured.measurement
  ) =>
  (int, int);
let mk_data:
  (
    ~refractors: Haz3lcore.Zipper.Refractor.Map.t,
    ~syntax: Haz3lcore.CachedSyntax.t,
    ~indicated: option(Haz3lcore.Indicated.piece),
    ~statics: Language.Statics.Map.t,
    ~dynamics: Language.Dynamics.Map.t,
    ~sample_focus: Language.Sample.Focus.t,
    ~editor_active: bool,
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
    ~core_settings: Language.CoreSettings.t,
    ~visible: Globals.VisibleRows.t=?,
    ~refractor_rows: Haz3lcore.Id.Map.t(int)=?,
    list(ProjectorView.Model.projector_data),
    list(Haz3lcore.Id.t)
  ) =>
  list(Util.WebUtil.Node.t);
