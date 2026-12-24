let seg_settings: (~inline: bool) => ExpToSegment.Settings.t;
/* What projectors show terms and types with, each type by what it is called
   where a ctx is in scope: that of the projected term in [mk_info]. */
let utility_in: Language.Ctx.t => ProjectorBase.utility;
let utility: ProjectorBase.utility;
/* The pinned span's step interval, when a sample resolves it. */
let pinned_interval:
  (~sample_focus: Language.Sample.Focus.t, Language.Dynamics.Map.t) =>
  option((int, int));
let mk_info:
  (
    Piece.projector,
    ~sample_focus: Language.Sample.Focus.t,
    ~statics: Language.Statics.Map.t,
    ~dynamics: Language.Dynamics.Map.t,
    ~elaborated: option(Language.Exp.t)
  ) =>
  ProjectorBase.info;
module ShapeMapSemantics: {
  let from_semantics:
    (
      Language.Sample.Focus.t,
      Language.Statics.Map.t,
      Language.Dynamics.Map.t,
      ~elaborated: option(Language.Exp.t),
      Base.projector
    ) =>
    (ProjectorCore.Shape.t, option(ProjectorBase.error));
  let mk:
    (
      Language.Id.Map.t(Base.projector),
      ZipperBase.Refractor.t,
      Language.Statics.Map.t,
      Language.Dynamics.Map.t,
      ~elaborated: option(Language.Exp.t)
    ) =>
    (
      Language.Id.Map.t(ProjectorCore.Shape.t),
      Language.Id.Map.t(ProjectorBase.error),
    );
};
