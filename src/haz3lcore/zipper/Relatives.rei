[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  siblings: Siblings.t,
  ancestors: Ancestors.t,
};
let push: (Util.Direction.t, Piece.t, t) => t;
let prepend: (Util.Direction.t, Segment.t, t) => t;
let pop: (Util.Direction.t, t) => option((Piece.t, t));
let zip: (~sel: Segment.t=?, t) => Segment.t;
let local_missing_shards: t => list(Tile.t);
let parent: (~sel: list(Base.piece)=?, t) => option(Piece.t);
let sort: (~root: Sort.t, t) => Sort.t;
let remold: (t, Sort.t) => t;
let regrout: (Util.Direction.t, t) => t;
let settle: (~was: Segment.t, ~settled: Segment.t=?, ~root: Sort.t, t) => t;
let set_free: (~root: Sort.t, t) => option(t);
let absorb:
  (Ancestor.tile_anc, Siblings.t) => option((Ancestor.t, Siblings.t));
/* Into a projector from outside, beside it on side [d]: the caret at the
   near edge of its first splice in direction [d] (or of the first that
   [pred] takes). None if it has no such splice. */
let enter_projector:
  (
    ~pred: Base.splice => bool=?,
    Util.Direction.t,
    Base.projector,
    Siblings.t,
    Ancestors.t
  ) =>
  option(t);
/* Out of the splice the caret is in, at its [d] edge: into the projector's
   next splice that way, or else out beside the projector. */
let exit_splice: (Util.Direction.t, t) => option(t);
let reassemble: t => t;
