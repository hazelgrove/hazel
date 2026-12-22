type t = {
  segment: Segment.t,
  ghost_marks: list((Id.t, option(int))),
  typed_lens: list(((Id.t, int), int)),
  caret_witnesses: list((Id.t, (Id.t, int, int))),
  assist: list(CanonicalCompletion.insertion),
  ghosted: list(CanonicalCompletion.insertion),
  parsed: MakeTerm.t,
};
let restore_ghost_holes:
  (~marks: list((Id.t, option(int))), ~pre: Segment.t, Segment.t) =>
  Segment.t;
let plain: Zipper.t => t;
let extend_t2:
  (
    ~info_map: Language.Statics.Map.t,
    ~armed: bool,
    Zipper.t,
    list(CanonicalCompletion.insertion)
  ) =>
  list(CanonicalCompletion.insertion);
let ghost_selection:
  (~armed: bool, Zipper.t, list(CanonicalCompletion.insertion)) =>
  list((CanonicalCompletion.insertion, CanonicalCompletion.insertion));
let splice_sort:
  (
    Segment.t,
    list((CanonicalCompletion.insertion, CanonicalCompletion.insertion, 'a))
  ) =>
  list((CanonicalCompletion.insertion, CanonicalCompletion.insertion, 'a));
let tiles_well_formed: Segment.t => bool;
let mk:
  (
    ~info_map: Language.Statics.Map.t,
    ~obligations: list(TypeObligations.t),
    ~armed: bool,
    Zipper.t
  ) =>
  t;
