[@deriving (show({with_path: false}), sexp, yojson, eq)]
type generation = (Ancestor.t, Siblings.t);
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t = list(generation);
let empty: list('a);
let parent: t => option(Ancestor.t);
let sort: (Sort.t, list((Ancestor.t, 'a))) => Sort.t;
let zip_gen: (Segment.t, generation) => Segment.t;
let zip: (Segment.t, t) => Segment.t;
let regrout:
  t => list((Ancestor.t, (list(Base.piece), list(Piece.piece))));
let local_missing_shards: t => list(Tile.t);
