let seg_settings:
  (~inline: bool, ~show_implicit_quantifiers: bool) => ExpToSegment.Settings.t;
/* What a projector converts with, with the "Implicit quantifiers" setting
   on and off. */
let utility_shown: ProjectorBase.utility;
let utility_hidden: ProjectorBase.utility;
/* The pinned span's step interval, when a sample resolves it. */
let pinned_interval:
  (~sample_focus: Language.Sample.Focus.t, Language.Dynamics.Map.t) =>
  option((int, int));
let mk_info:
  (
    ~show_implicit_quantifiers: bool,
    Piece.projector,
    ~sample_focus: Language.Sample.Focus.t,
    ~statics: Language.Statics.Map.t,
    ~dynamics: Language.Dynamics.Map.t,
    ~elaborated: option(Language.Exp.t)
  ) =>
  ProjectorBase.info;
module ShapeMapSemantics: {
  /* A projector's shape, the rows of its splices in it, and its error. */
  let from_semantics:
    (
      ~show_implicit_quantifiers: bool,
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
  /* Every projector's shape, innermost first; each splice's host projector
     and row in it; and the projectors' errors. */
  let mk:
    (
      ~show_implicit_quantifiers: bool,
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
