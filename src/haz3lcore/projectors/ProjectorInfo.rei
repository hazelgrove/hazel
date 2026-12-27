let seg_settings:
  (~inline: bool, ~show_implicit_quantifiers: bool) => ExpToSegment.Settings.t;
/* What projectors show terms and types with, with the "Implicit quantifiers"
   setting on or off, each type by what it is called where a ctx is in scope:
   that of the projected term in [mk_info]. */
let utility_in:
  (~show_implicit_quantifiers: bool, Language.Ctx.t) => ProjectorBase.utility;
/* The two where only what is in scope everywhere is. */
let utility_shown: ProjectorBase.utility;
let utility_hidden: ProjectorBase.utility;
let projection_id: Piece.projector => option(Language.Id.t);
let mk_info:
  (
    ~tail: option(Id.t)=?,
    ~terms: TermMap.t=?,
    ~show_implicit_quantifiers: bool,
    Piece.projector,
    ~sample_focus: Language.Sample.Focus.t,
    ~statics: PageStatics.t,
    ~dynamics: Language.Dynamics.Map.t
  ) =>
  ProjectorBase.info;
module ShapeMapSemantics: {
  let from_semantics:
    (
      ~show_implicit_quantifiers: bool,
      Language.Sample.Focus.t,
      PageStatics.t,
      Language.Dynamics.Map.t,
      Base.projector
    ) =>
    (ProjectorCore.Shape.t, option(ProjectorBase.error));
  let mk:
    (
      ~show_implicit_quantifiers: bool,
      Language.Id.Map.t(Base.projector),
      ZipperBase.Refractor.t,
      PageStatics.t,
      Language.Dynamics.Map.t
    ) =>
    (
      Language.Id.Map.t(ProjectorCore.Shape.t),
      Language.Id.Map.t(ProjectorBase.error),
    );
};
let is_program_value:
  (~tail: option(Id.t), Id.t, ProjectorCore.Kind.t, string) => bool;
