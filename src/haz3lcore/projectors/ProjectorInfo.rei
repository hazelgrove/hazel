let seg_settings: (~inline: bool) => ExpToSegment.Settings.t;
let utility: ProjectorBase.utility;
/* Whether a refractor is the probe showing the program's value, whose drawer
   is drawn after the program and reserves no rows. */
let is_program_value:
  (
    ~tail: option(Language.Id.t),
    Language.Id.t,
    ProjectorCore.Kind.t,
    string
  ) =>
  bool;
let mk_info:
  (
    ~stepping: option(Language.Sample.span_ref)=?,
    ~tail: option(Language.Id.t)=?,
    ~drawer_rows: Language.Id.Map.t(int)=?,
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
