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
/* at the caret's own level */
let remold: (t, Sort.t) => t;
/* and at every level around it */
let remold_levels: (t, Sort.t) => t;
/* regrout's sibling half, with the caret window's true boundary shapes */
let regrout_siblings:
  (
    ~caret: CaretBase.t,
    Util.Direction.t,
    ~l_shape: Nib.Shape.t=?,
    ~r_shape: Nib.Shape.t=?,
    ~skip_clean: Piece.t => bool=?,
    Siblings.t
  ) =>
  Siblings.t;
let regrout: (~caret: CaretBase.t, Util.Direction.t, t) => t;
let absorb_shards: (Siblings.t, Ancestor.t) => (Siblings.t, Ancestor.t);
let reassemble: t => t;
