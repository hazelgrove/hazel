type visible_rows = Globals.VisibleRows.t;
let offside_offset: int;
module ViewCache: {
  type entry = {
    statics_map: Language.Statics.Map.t,
    dynamics_map: Language.Dynamics.Map.t,
    sample_focus: Language.Sample.Focus.t,
    stepping: option(Language.Sample.span_ref),
    program_value: bool,
    elaborated: option(Language.Exp.t),
    core_settings: Language.CoreSettings.t,
    settings_version: int,
    open_menu: option((string, Util.Menu.state)),
    status: Haz3lcore.ProjectorBase.View.status,
    model: string,
    view: Haz3lcore.ProjectorBase.View.t,
  };
  let cache: Core.Hashtbl.t(Util.Id.t, entry);
  let lookup:
    (
      Core.Hashtbl.key(Util.Id.t),
      ~statics_map: Language.Statics.Map.t,
      ~dynamics_map: Language.Dynamics.Map.t,
      ~sample_focus: Language.Sample.Focus.t,
      ~stepping: option(Language.Sample.span_ref),
      ~program_value: bool,
      ~elaborated: option(Language.Exp.t),
      ~core_settings: Language.CoreSettings.t,
      ~status: Haz3lcore.ProjectorBase.View.status,
      ~model: string
    ) =>
    option(Haz3lcore.ProjectorBase.View.t);
  let store:
    (
      Core.Hashtbl.key(Util.Id.t),
      ~statics_map: Language.Statics.Map.t,
      ~dynamics_map: Language.Dynamics.Map.t,
      ~sample_focus: Language.Sample.Focus.t,
      ~stepping: option(Language.Sample.span_ref),
      ~program_value: bool,
      ~elaborated: option(Language.Exp.t),
      ~core_settings: Language.CoreSettings.t,
      ~status: Haz3lcore.ProjectorBase.View.status,
      ~model: string,
      ~view: Haz3lcore.ProjectorBase.View.t
    ) =>
    unit;
  /* Drop all views: for what the lookup does not compare. */
  let clear: unit => unit;
  let hits: ref(int);
  let misses: ref(int);
  let log_frame: unit => unit;
};
let filter_by_visibility:
  (option(visible_rows), list('a), 'a => (int, int)) => list('a);
module Model: {
  type status = Haz3lcore.ProjectorBase.View.status;
  type projector_data = {
    p: Haz3lcore.Piece.projector,
    info: Haz3lcore.ProjectorBase.info,
    measurement: Haz3lcore.Measured.measurement,
    offside_base: int,
    status,
    statics_map: Language.Statics.Map.t,
    dynamics_map: Language.Dynamics.Map.t,
    sample_focus: Language.Sample.Focus.t,
    elaborated: option(Language.Exp.t),
  };
  type t = list(projector_data);
  let indication:
    (option(Haz3lcore.Indicated.piece), Util.Id.t) =>
    option(Util.Direction.t);
  let offside_base:
    (~offset: int, Haz3lcore.Measured.measurement, Haz3lcore.Measured.t) => int;
  let mk_status:
    (
      Haz3lcore.Base.projector,
      ~editor_active: bool,
      ~indicated: option(Haz3lcore.Indicated.piece),
      ~selection_ids: list(Util.Id.t),
      ~error: bool,
      ~warning: bool,
      ~id: Util.Id.t,
      ~sort: Haz3lcore.Sort.t
    ) =>
    status;
  let mk:
    (
      ~syntax: Haz3lcore.CachedSyntax.t,
      ~indicated: option(Haz3lcore.Indicated.piece),
      ~statics: Language.Statics.Map.t,
      ~dynamics: Language.Dynamics.Map.t,
      ~sample_focus: Language.Sample.Focus.t,
      ~editor_active: bool,
      ~elaborated: option(Language.Exp.t),
      ~error_ids: list(Util.Id.t),
      ~warning_ids: list(Util.Id.t)
    ) =>
    list(projector_data);
};
/* A segment as plain code, with no projectors or probes. */
let simple_code:
  (
    ~core_settings: Language.CoreSettings.t=?,
    ~background: bool=?,
    ~bare: bool=?,
    ~classes: Util.Id.t => list(string)=?,
    FontMetrics.t,
    Haz3lcore.Sort.t,
    Haz3lcore.Segment.t
  ) =>
  Util.WebUtil.Node.t;
let mk_view:
  (
    Haz3lcore.Action.t => Ui_effect.t(unit),
    Virtual_dom.Vdom.Effect.t(unit),
    FontMetrics.t,
    ~core_settings: Language.CoreSettings.t,
    ~drawers: Haz3lcore.ProjectorBase.View.drawers=?,
    Model.projector_data,
    list(Util.Id.t)
  ) =>
  Haz3lcore.ProjectorBase.View.t;
let split_views:
  (
    Haz3lcore.Action.t => Ui_effect.t(unit),
    Virtual_dom.Vdom.Effect.t(unit),
    FontMetrics.t,
    ~core_settings: Language.CoreSettings.t,
    ~drawers: Haz3lcore.ProjectorBase.View.drawers=?,
    ~skip_inline: bool,
    Model.projector_data,
    list(Util.Id.t)
  ) =>
  (Util.WebUtil.Node.t, option(Util.WebUtil.Node.t));
let by_measurement: (Model.projector_data, Model.projector_data) => int;
let all:
  (
    Haz3lcore.Action.t => Ui_effect.t(unit),
    Virtual_dom.Vdom.Effect.t(unit),
    FontMetrics.t,
    ~core_settings: Language.CoreSettings.t,
    ~visible: visible_rows=?,
    list(Model.projector_data),
    list(Util.Id.t)
  ) =>
  list(Util.WebUtil.Node.t);
let key_handoff:
  (Haz3lcore.Editor.t, Util.Key.t, list(Util.Id.t)) =>
  option(Haz3lcore.Action.project);
