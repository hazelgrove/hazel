[@deriving (show({with_path: false}), sexp, yojson)]
type data = {
  skel: Skel.t,
  sort: Sort.t,
  base_seg: Segment.t,
  root_piece: Piece.t,
};
[@deriving (show({with_path: false}), sexp, yojson)]
type t = Util.Id.Map.t(data);
let empty: t;
let mk: (Piece.t, Sort.t, Skel.t, Segment.t) => data;
let root_piece: (Util.Id.t, t) => option(Piece.t);
let root_tile: (Util.Id.t, t) => option(Tile.t);
let sort: (Util.Id.t, t) => Sort.t;
let extremes_opt: (Util.Id.t, t) => option((Base.piece, Base.piece));
let extremes_shards: (Util.Id.t, t) => option((Piece.t, Piece.t));
let extreme_ids: (Util.Id.t, t) => option((Util.Id.t, Util.Id.t));
let extreme_measures:
  (Util.Id.t, t, Measured.t) => option((Measured.Point.t, Measured.Point.t));
let segment: (Util.Id.t, t) => option(Segment.t);
let get_term_rows:
  (Util.Id.t, t, Measured.t) => option((int, list(Segment.t)));
let get_root_id_using_ranges:
  (Base.segment, t, Measured.t) => option(Util.Id.t);
