[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = (Segment.t, Segment.t);
let zip: (~sel: Segment.t=?, t) => list(Base.piece);
let prepend: (Util.Direction.t, Segment.t, t) => t;
let concat: list(t) => t;
let remold: (~owed: list(Token.t)=?, t, Sort.t) => t;
let shapes: t => (Nib.Shape.t, Nib.Shape.t);
let push: (Util.Direction.t, Piece.t, t) => t;
let pop: (Util.Direction.t, t) => option((Piece.t, t));
let incomplete_tiles:
  Core.Tuple2.t(list(Piece.piece), list(Piece.piece)) =>
  Core.Tuple2.t(list(Piece.tile), list(Piece.tile));
let local_missing_shards: t => list(Tile.t);
let split_by_matching:
  (Util.Id.t, Core.Tuple2.t(Segment.t, Segment.t)) =>
  Core.Tuple2.t(
    Util.Aba.t(Segment.t, Tile.t),
    Util.Aba.t(Segment.t, Tile.t),
  );
let reassemble:
  Core.Tuple2.t(Tile.segment, Tile.segment) =>
  Core.Tuple2.t(Segment.t, Segment.t);
let rescan: t => t;
/* None when the rescan re-associated nothing */
let rescan_opt: t => option(t);
let regrout:
  (
    ~l_shape: Nib.Shape.t=?,
    ~r_shape: Nib.Shape.t=?,
    ~skip_clean: Piece.t => bool=?,
    t
  ) =>
  (
    (Segment.t, Nib.Shape.t, Segment.Trim.t),
    (Segment.Trim.t, Nib.Shape.t, Segment.t),
  );
let neighbor: (Util.Direction.t, t) => option(Piece.t);
let neighbors: t => (option(Piece.t), option(Piece.t));
let trim_secondary: t => (Segment.t, Segment.t);
let direction_between: t => option(Util.Direction.t);
