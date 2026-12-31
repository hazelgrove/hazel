module Point = Util.Point;
[@deriving (show({ with_path: false }), sexp, yojson)]
type measurement = {
  origin: Point.t,
  last: Point.t,
};
module Rows: {
  include (module type of {
    include Util.IntMap;
  });
  type shape = {
    content_start: Util.Point.col,
    content_end: Util.Point.col,
    max_col: Util.Point.col,
  };
  type t = Util.IntMap.t(shape);
  let min_content_start: (list(Util.Point.row), t) => int;
};
let group_by_row: (~measure: 'a => measurement, list('a)) => list(list('a));
module Shards: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type shard = (int, measurement);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = list(shard);
  let split_by_row: t => list(t);
};
type t = {
  tiles: Util.Id.Map.t(Shards.t),
  grout: Util.Id.Map.t(measurement),
  secondary: Util.Id.Map.t(measurement),
  projectors: Util.Id.Map.t(measurement),
  rows: Rows.t,
  piece_rows: list(list(Piece.t)),
};
let empty: t;
let total_rows: t => int;
/* Each row's line number, from the top. None for a row that a projector
   above it runs on into: it takes no number. */
let line_numbers: t => list(option(int));
let find_shards: (~msg: string=?, Tile.t, t) => Shards.t;
let find_w: (~msg: string=?, Secondary.t, t) => measurement;
let find_g: (~msg: string=?, Grout.t, t) => measurement;
let find_shards_opt: (Tile.t, t) => option(Shards.t);
let find_w_opt: (Secondary.t, t) => option(measurement);
let find_g_opt: (Grout.t, t) => option(measurement);
/* A missing piece or endpoint leaves no span to draw. */
let find_p_opt: (Piece.t, t) => option(measurement);
let extent: (Piece.t, Piece.t, t) => option(measurement);
let find_pr_opt: (Base.projector, t) => option(measurement);
let find_p: (~msg: string=?, Piece.t, t) => measurement;
/* Whether the piece has a place on screen. The syntax inside a projector has
   none, and then `find_p` and the like raise. */
let is_laid_out: (Piece.t, t) => bool;
let find_opt_by_id: (Util.Id.t, t) => option(measurement);
let find_by_id: (Util.Id.t, t) => option(measurement);
type row_content_ = {
  start_opt: option(int),
  end_col: int,
};
type measure_acc = {
  seg: Segment.t,
  pos: Point.t,
  map: t,
  row_content: row_content_,
};
module MkDeferredLinebreaks:
  () =>
   {
    let lbs: ref(int);
    let consume: unit => int;
    let update: int => unit;
    let of_projector:
      (Base.projector, Util.Id.Map.t(Util.ProjectorShape.t)) => Point.t;
    let of_secondary: unit => int;
  };
let small_cache_bound: int;
let program_cache_bound: int;
let of_segment:
  (Segment.t, Util.Id.Map.t(ProjectorCore.Shape.t), Util.Id.Map.t(int)) => t;
let of_program_segment:
  (Segment.t, Util.Id.Map.t(ProjectorCore.Shape.t), Util.Id.Map.t(int)) => t;
let start_row_width: (measurement, t) => int;

/* Internal comment newlines reset the column, unlike Point.add. Deferred
   projector rows belong at the first newline and are included in m.last. */
let point_in_token: (measurement, string, int) => Point.t;
