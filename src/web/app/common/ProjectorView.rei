type visible_rows = Globals.VisibleRows.t;
let offside_offset: int;
module ViewCache: {
  type entry = {
    statics_map: Language.Statics.Map.t,
    dynamics_map: Language.Dynamics.Map.t,
    sample_focus: Language.Sample.Focus.t,
    elaborated: option(Language.Exp.t),
    core_settings: Language.CoreSettings.t,
    settings_version: int,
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
      ~elaborated: option(Language.Exp.t),
      ~core_settings: Language.CoreSettings.t,
      ~status: Haz3lcore.ProjectorBase.View.status,
      ~model: string,
      ~view: Haz3lcore.ProjectorBase.View.t
    ) =>
    unit;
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
  let stack_gap: int;
  let offside_base:
    (~offset: int, Haz3lcore.Measured.measurement, Haz3lcore.Measured.t) => int;
  let mk_status:
    (
      Haz3lcore.Base.projector,
      ~editor_active: bool,
      ~indicated: option(Haz3lcore.Indicated.piece),
      ~selection_ids: list(Util.Id.t),
      ~info: Haz3lcore.ProjectorBase.info,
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
      ~elaborated: option(Language.Exp.t)
    ) =>
    list(projector_data);
};
let backing_deco:
  (
    ~font_metrics: FontMetrics.t,
    ~measurement: Haz3lcore.Measured.measurement,
    Haz3lcore.ProjectorCore.t('a)
  ) =>
  Virtual_dom.Vdom.Node.t;
let projector_clss: (~view_error: bool=?, Model.status) => list(string);
let view_wrapper:
  (
    ~inject: Haz3lcore.Action.t => Ui_effect.t(unit),
    ~make_active: Virtual_dom.Vdom.Effect.t(unit),
    ~font_metrics: FontMetrics.t,
    ~measurement: Haz3lcore.Measured.measurement,
    ~status: Model.status,
    ~view_error: bool=?,
    ~idx: int,
    ~kind: Haz3lcore.ProjectorCore.Kind.t,
    ~id: Util.Id.t,
    list(Util.WebUtil.Node.t)
  ) =>
  Virtual_dom.Vdom.Node.t;
let handle:
  (
    int,
    Haz3lcore.ProjectorCore.Kind.t,
    Haz3lcore.ProjectorBase.external_action
  ) =>
  Haz3lcore.Action.t;
let offside_wrapper:
  (FontMetrics.t, int, ~row: int, ~origin_col: int, Util.WebUtil.Node.t) =>
  Virtual_dom.Vdom.Node.t;
let below_wrapper:
  (FontMetrics.t, int, Util.WebUtil.Node.t) => Virtual_dom.Vdom.Node.t;
let simple_code:
  (
    ~background: bool=?,
    ~classes: Util.Id.t => list(string)=?,
    ~is_single_line: bool=?,
    FontMetrics.t,
    'a,
    Haz3lcore.Segment.t
  ) =>
  Util.WebUtil.Node.t;
let text_code: Haz3lcore.Segment.t => Util.WebUtil.Node.t;
let flex_code:
  (
    ~font_metrics: FontMetrics.t,
    ~single_line: bool=?,
    ~background: bool=?,
    ~text_only: bool=?,
    ~classes: Util.Id.t => list(string)=?,
    'a,
    Haz3lcore.Segment.t
  ) =>
  Util.WebUtil.Node.t;
let mk_view:
  (
    Haz3lcore.Action.t => Ui_effect.t(unit),
    FontMetrics.t,
    ~core_settings: Language.CoreSettings.t,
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
let move_dir: Util.Key.t => option(Util.Direction.t);
let key_handoff:
  (Haz3lcore.Editor.t, Util.Key.t, list(Util.Id.t)) =>
  option(Haz3lcore.Action.project);
