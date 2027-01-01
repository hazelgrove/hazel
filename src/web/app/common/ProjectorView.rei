let offside_offset: int;
module ViewCache: {
  /* Drop all views: for what the lookup does not compare. */
  let clear: unit => unit;
  let hits: ref(int);
  let misses: ref(int);
  /* The page is drawn again: views that the last frame did not draw go. */
  let new_frame: unit => unit;
};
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
      ~read_only: bool,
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
      ~read_only: bool,
      ~elaborated: option(Language.Exp.t),
      ~error_ids: list(Util.Id.t),
      ~warning_ids: list(Util.Id.t)
    ) =>
    list(projector_data);
};
let local_action:
  (int, Haz3lcore.Piece.projector, Haz3lcore.ProjectorBase.info, string) =>
  Haz3lcore.Action.t;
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
    ~globals: Globals.t,
    Model.projector_data,
    list(Util.Id.t)
  ) =>
  Haz3lcore.ProjectorBase.View.t;
let projector_clss:
  (~view_error: bool=?, ~id: Util.Id.t, Model.status) => list(string);
let split_views:
  (
    Haz3lcore.Action.t => Ui_effect.t(unit),
    Virtual_dom.Vdom.Effect.t(unit),
    ~globals: Globals.t,
    ~drawer: Haz3lcore.ProjectorBase.info => option(Util.WebUtil.Node.t)=?,
    ~below_line: int => (int, bool)=?,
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
    ~globals: Globals.t,
    ~visible: Globals.VisibleRows.t=?,
    list(Model.projector_data),
    list(Util.Id.t)
  ) =>
  list(Util.WebUtil.Node.t);
let key_handoff:
  (Haz3lcore.Editor.t, Util.Key.t, list(Util.Id.t)) =>
  option(Haz3lcore.Action.project);

let below_wrapper:
  (
    FontMetrics.t,
    int,
    ~rows: option(int),
    ~program_value: bool,
    ~shift: int,
    ~shared: bool,
    Util.WebUtil.Node.t
  ) =>
  Util.WebUtil.Node.t;
