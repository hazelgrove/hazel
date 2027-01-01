let mk_data:
  (
    ~tail: option(Util.Id.t)=?,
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
    ~drawer: Haz3lcore.ProjectorBase.info => option(Util.WebUtil.Node.t),
    ~proofs: list((Util.Id.t, Util.WebUtil.Node.t)),
    ~measured: Haz3lcore.Measured.t,
    ~globals: Globals.t,
    list(ProjectorView.Model.projector_data),
    list(Haz3lcore.Id.t)
  ) =>
  list(Util.WebUtil.Node.t);
