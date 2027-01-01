[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  siblings: Siblings.t,
  ancestors: Ancestors.t,
};
let push: (Util.Direction.t, Piece.t, t) => t;
let prepend: (Util.Direction.t, Segment.t, t) => t;
let pop: (Util.Direction.t, t) => option((Piece.t, t));
/* The facing shard, including an enclosing delimiter at a child boundary.
   Empty gaps can be skipped. A gap holding spaces always stops the search. */
let neighbor: (~skip_gaps: bool, Util.Direction.t, t) => option(Piece.t);
let zip: (~sel: Segment.t=?, t) => Segment.t;
let local_missing_shards: t => list(Tile.t);
let parent: (~sel: list(Base.piece)=?, t) => option(Piece.t);
let sort: (~root: Sort.t, ~skip_labels: bool=?, t) => Sort.t;
let remold: (t, Sort.t) => t;
let regrout:
  (
    ~grout_id: Util.Id.t=?,
    ~protect: option(Util.Id.t => bool),
    Util.Direction.t,
    t
  ) =>
  t;
let settle: (~was: Segment.t, ~settled: Segment.t=?, ~root: Sort.t, t) => t;
let set_free: (~root: Sort.t, t) => option(t);
let absorb: (Ancestor.t, Siblings.t) => option((Ancestor.t, Siblings.t));
let reassemble: (~rescan: bool=?, t) => t;
/* How many tokens and gaps come before the caret, for Segment.split_tokens. */
let tokens_before: t => int;
