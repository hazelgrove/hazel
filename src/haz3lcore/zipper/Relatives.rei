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
let settle: (~was: t, ~root: Sort.t, Util.Direction.t, t) => t;
let absorb:
  (~since: Segment.since, Ancestor.t, Siblings.t) =>
  option((Ancestor.t, Siblings.t));
type edit =
  | Same_code
  | Edited({
      was: t,
      root: Sort.t,
    });
let reassemble: (~edit: edit, t) => t;
