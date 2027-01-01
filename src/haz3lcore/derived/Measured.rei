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
module Shards: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type shard = (int, measurement);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = list(shard);
  let split_by_row:
    (~measurement: 'a => measurement, list('a)) => list(list('a));
};
type line;
type index;
type t = {
  index,
  rows: Rows.t,
  piece_rows: list(Segment.t),
};
let shards: (Util.Id.t, t) => option(Shards.t);
let secondary: (Util.Id.t, t) => option(measurement);
let projector: (Util.Id.t, t) => option(measurement);
let projector_positions: t => list((Util.Id.t, measurement));
let tile_positions: t => list((Util.Id.t, Shards.t));
let tile_count: t => int;
/* An unchanged line retains its identity when another row moves it.
   Only a complete prefix ending in a real newline can match. */
let line_at: (Segment.t, t) => option((line, Segment.t));
let pieces: line => Segment.t;
/* A comment or a drawer can give a single run more than one row. */
let single_row: line => bool;
let for_display:
  (t, Util.Id.Map.t(ProjectorCore.Shape.t), Util.Id.Map.t(int)) => bool;
let empty: t;
/* Extra rows between an anchor and its drawer, for tall projectors. */
let drawer_shift: (int, t) => int;
let with_test_shards: (t, Util.Id.t, option(Shards.t)) => t;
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
/* A missing piece or requested shard leaves no span to draw. */
let find_p_opt: (Piece.t, t) => option(measurement);
let extent: (Piece.t, Piece.t, t) => option(measurement);
let find_pr_opt: (Base.projector, t) => option(measurement);
let find_p: (~msg: string=?, Piece.t, t) => measurement;
/* Whether the piece has a place on screen. The syntax inside a projector has
   none, and then `find_p` and the like raise. */
let is_laid_out: (Piece.t, t) => bool;
let has_id: (Util.Id.t, t) => bool;
let find_opt_by_id: (Util.Id.t, t) => option(measurement);
let find_by_id: (Util.Id.t, t) => option(measurement);
module MkDeferredLinebreaks:
  () =>
   {
    let after_piece: (Util.Id.Map.t(int), Piece.t) => unit;
    let of_projector:
      (Base.projector, Util.Id.Map.t(Util.ProjectorShape.t)) => Point.t;
    let of_secondary: unit => int;
    let consume: unit => int;
  };
let small_cache_bound: int;
let program_cache_bound: int;
let of_segment:
  (Segment.t, Util.Id.Map.t(ProjectorCore.Shape.t), Util.Id.Map.t(int)) => t;
let of_program_segment:
  (
    ~previous: t=?,
    Segment.t,
    Util.Id.Map.t(ProjectorCore.Shape.t),
    Util.Id.Map.t(int)
  ) =>
  t;
let start_row_width: (measurement, t) => int;

/* Internal comment newlines reset the column, unlike Point.add. Deferred
   projector rows belong at the first newline and are included in m.last. */
let point_in_token: (measurement, string, int) => Point.t;
