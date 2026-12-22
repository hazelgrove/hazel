let seg_settings: (~inline: bool) => ExpToSegment.Settings.t;
let utility: ProjectorBase.utility;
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
      ProjectorBase.View.splice_size,
      Base.projector
    ) =>
    (
      ProjectorCore.Shape.t,
      Language.Id.Map.t(int),
      option(ProjectorBase.error),
    );
  let projector_ids_in: Base.segment => list(Language.Id.t);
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
      Language.Id.Map.t((Language.Id.t, int)),
      Language.Id.Map.t(ProjectorBase.error),
    );
};
