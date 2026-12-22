[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  site: Language.Id.t,
  present: int,
  expected: int,
  remaining_tys: list(Language.Typ.t),
  commas_at: option(list(int)),
  junctions: bool,
};
let deficit: t => int;
let derive: Language.Statics.Map.t => list(t);
let frame_obligations:
  (Zipper.t, ~info_map: Language.Statics.Map.t, list(t)) => list(t);
let assist_stream_with:
  (
    ~result: CanonicalCompletion.completion_result,
    Zipper.t,
    ~info_map: Language.Statics.Map.t,
    list(t)
  ) =>
  list(CanonicalCompletion.insertion);
let assist_stream:
  (Zipper.t, ~info_map: Language.Statics.Map.t, list(t)) =>
  list(CanonicalCompletion.insertion);
let reify: (list(t), Segment.t) => Segment.t;
let ghost_pieces:
  (Zipper.t, CanonicalCompletion.insertion) => option(Segment.t);
