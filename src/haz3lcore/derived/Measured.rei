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
  let max_content_end: (list(Util.Point.row), t) => int;
};
module Shards: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type shard = (int, measurement);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = list(shard);
  let split_by_row: t => list(t);
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type splice_info = {size: Point.t};
type t = {
  tiles: Util.Id.Map.t(Shards.t),
  grout: Util.Id.Map.t(measurement),
  secondary: Util.Id.Map.t(measurement),
  projectors: Util.Id.Map.t(measurement),
  splices: Util.Id.Map.t(splice_info),
  rows: Rows.t,
  piece_rows: list(list(Piece.t)),
};
let empty: t;
let total_rows: t => int;
let find_shards: (~msg: string=?, Tile.t, t) => Shards.t;
let find_shards_opt: (Tile.t, t) => option(Shards.t);
let find_splice_info: (~msg: string=?, Base.splice, t) => splice_info;
let find_splice_info_opt: (Base.splice, t) => option(splice_info);
let has_splice_info: (Util.Id.t, t) => bool;
let find_splice_placeholder: (Base.splice, t) => measurement;
let find_w: (~msg: string=?, Secondary.t, t) => measurement;
let find_g: (~msg: string=?, Grout.t, t) => measurement;
let find_pr: (~msg: string=?, Base.projector, t) => measurement;
let find_pr_opt: (Base.projector, t) => option(measurement);
let find_p: (~msg: string=?, Piece.t, t) => measurement;
let find_opt_by_id: (Util.Id.t, t) => option(measurement);
let find_by_id_quiet: (Util.Id.t, t) => option(measurement);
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
  (
    ~in_splice: bool=?,
    Segment.t,
    Util.Id.Map.t(ProjectorCore.Shape.t),
    Util.Id.Map.t(int)
  ) =>
  t;
let of_program_segment:
  (Segment.t, Util.Id.Map.t(ProjectorCore.Shape.t), Util.Id.Map.t(int)) => t;
let last_row: t => int;
let start_row_width: (measurement, t) => int;
let segment_bbox:
  (~shape_map: Util.Id.Map.t(ProjectorCore.Shape.t)=?, Segment.t) => Point.t;
let splice_sizes: Segment.t => Util.Id.Map.t(Point.t);
let splice_size_of: (Util.Id.Map.t(Point.t), Util.Id.t) => Point.t;

/* Internal comment newlines reset the column, unlike Point.add. Deferred
   projector rows belong at the first newline and are included in m.last. */
let point_in_token: (measurement, string, int) => Point.t;
