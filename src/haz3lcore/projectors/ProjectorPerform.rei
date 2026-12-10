let seg_root_id: Base.segment => option(Util.Id.t);
let init:
  (ProjectorCore.Kind.t, Base.segment, ~elaborated: Language.Exp.t) =>
  option(ProjectorBase.syntax);
let migrate_refractor: (Util.Id.t, Util.Id.t, Zipper.t) => Zipper.t;
let replace_selection_and_unselect:
  (Base.piece, Util.Direction.t, Zipper.t) => Zipper.t;
let remove: (Base.piece, Util.Direction.t, Zipper.t) => Zipper.t;
let update_piece:
  (Base.projector => Base.projector, Util.Id.t, Base.piece) => Base.segment;
let update:
  (Base.projector => Base.projector, Util.Id.t, ZipperBase.t) => ZipperBase.t;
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
let with_selection_after_term:
  (
    ~term_data: TermData.t,
    Util.Id.t,
    Zipper.t,
    (Util.Direction.t, Zipper.t) => option(Zipper.t)
  ) =>
  option(Zipper.t);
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
