let init:
  (ProjectorCore.Kind.t, Base.segment, ~elaborated: Language.Exp.t) =>
  option(ProjectorBase.syntax);
/* the projector with this id replaced by f's; every piece it does not touch
   stays the same object (ZipperBase.MapPiece) */
let update:
  (Base.projector => Base.projector, Util.Id.t, ZipperBase.t) => ZipperBase.t;
let can_newline_in_string: ZipperBase.t => bool;
let insert_text_in_string:
  (
    ~parts: (string, string)=?,
    ZipperBase.t,
    string,
    ~elaborated: Language.TermBase.exp_t
  ) =>
  option((ZipperBase.t, Uuidm.t, int));
let newline_in_string:
  (ZipperBase.t, ~elaborated: Language.TermBase.exp_t) =>
  option((ZipperBase.t, Uuidm.t, int));
/* One action updates the string, removes the projector, and restores its
 * inner caret, so joining is a single undo step. Resolve by projector ID even
 * if the code caret has moved since the textarea received focus. */
let join_text_lines:
  (ZipperBase.t, Uuidm.t, int, int, Util.Direction.t) => option(ZipperBase.t);
/* Migrate a refractor from one ID to another (if present) */
let migrate_refractor: (Uuidm.t, Uuidm.t, ZipperBase.t) => ZipperBase.t;
/* The order refractor actions index into. */
let refractor_list: ZipperBase.t => list(Uuidm.t);
/* The model that SetModel(idx, kind, _) would replace, resolved as `go`
 * resolves it. */
let model_at:
  (
    ~projector_list: list(Uuidm.t),
    ~projectors: Util.Id.Map.t(Base.projector),
    ZipperBase.t,
    ProjectorCore.Kind.t,
    int
  ) =>
  option(string);
/* What this and the functions below leave is not settled (Settle). */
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
let can_show:
  (ProjectorCore.Kind.t, Base.segment, ~elaborated: Language.Exp.t) => bool;
let revalidate_projectors_in_segment:
  (~elaborated: Language.Exp.t=?, Zipper.t, Base.segment) =>
  (Zipper.t, Base.segment, bool);
