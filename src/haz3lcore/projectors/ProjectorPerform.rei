let init:
  (ProjectorCore.Kind.t, Base.segment, ~elaborated: Language.Exp.t) =>
  option(ProjectorBase.syntax);
let go:
  (
    TermData.t,
    Action.project,
    Zipper.t,
    list(Util.Id.t),
    list(Util.Id.t),
    ~elaborated: Language.Exp.t,
    ~root: Language.Sort.t
  ) =>
  Core.result(ZipperBase.t, Action.Failure.t);
let try_place_syntax_projector:
  (
    ~term_data: TermData.t,
    ~elaborated: Language.Exp.t,
    Util.Id.t,
    ProjectorCore.Kind.t,
    Zipper.t
  ) =>
  option(Zipper.t);
let try_toggle_syntax_projector:
  (
    ~term_data: TermData.t,
    ~elaborated: Language.Exp.t,
    Util.Id.t,
    ProjectorCore.Kind.t,
    Zipper.t
  ) =>
  option(Zipper.t);
let try_remove_syntax_projector:
  (~term_data: TermData.t, Util.Id.t, Zipper.t) => option(Zipper.t);
let revalidate_projectors_in_segment:
  (Zipper.t, Base.segment) => (Zipper.t, Base.segment, bool);
