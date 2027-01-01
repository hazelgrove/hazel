let seg_settings:
  (~inline: bool, ~show_implicit_quantifiers: bool) => ExpToSegment.Settings.t;
/* What projectors show terms and types with, with the "Implicit quantifiers"
   setting on or off, each type by what it is called where only what is in scope
   everywhere is: that of the projected term in [mk_info] goes by its own ctx. */
let utility_shown: ProjectorBase.utility;
let utility_hidden: ProjectorBase.utility;
/* The pinned span's step interval, when a sample resolves it. */
let pinned_interval:
  (~sample_focus: Language.Sample.Focus.t, Language.Dynamics.Map.t) =>
  option((int, int));
let mk_info:
  (
    ~test_drawer: bool=?,
    ~stepping: option(Language.Sample.span_ref)=?,
    ~tail: option(Util.Id.t)=?,
    ~drawer_rows: Util.Id.Map.t(int)=?,
    ~show_implicit_quantifiers: bool,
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
      ~show_implicit_quantifiers: bool,
      Language.Sample.Focus.t,
      Language.Statics.Map.t,
      Language.Dynamics.Map.t,
      ~elaborated: option(Language.Exp.t),
      Base.projector
    ) =>
    (ProjectorCore.Shape.t, option(ProjectorBase.error));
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
      Language.Id.Map.t(ProjectorBase.error),
    );
};

let is_program_value:
  (~tail: option(Util.Id.t), Util.Id.t, ProjectorCore.Kind.t, string) => bool;
