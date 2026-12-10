module Point = Util.Point;
[@deriving (show({with_path: false}), sexp, yojson)]
type measurement = {
  origin: Point.t,
  last: Point.t,
};
let mk_measurement: (Point.t, Point.t) => measurement;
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
  [@deriving (show({with_path: false}), sexp, yojson)]
  type shard = (int, measurement);
  [@deriving (show({with_path: false}), sexp, yojson)]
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
let add_s: (Util.Id.t, int, measurement, t) => t;
let add_g: (Grout.t, measurement, t) => t;
let add_w: (Secondary.t, measurement, t) => t;
let add_pr: (Base.projector, measurement, t) => t;
let add_row: (int, Rows.shape, t) => t;
let add_n_rows: (Point.t, Rows.shape, int, t) => t;
let add_piece_row: (int, list(Piece.t), t) => t;
let add_empty_piece_rows: t => t;
let add_n_empty_piece_rows: (int, t) => t;
let total_rows: t => int;
let find_shards: (~msg: string=?, Tile.t, t) => Shards.t;
let find_w: (~msg: string=?, Secondary.t, t) => measurement;
let find_g: (~msg: string=?, Grout.t, t) => measurement;
let find_pr: (~msg: string=?, Base.projector, t) => measurement;
let find_pr_opt: (Base.projector, t) => option(measurement);
let find_t: (Tile.t, t) => measurement;
let find_p: (~msg: string=?, Piece.t, t) => measurement;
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
let empty_row_content_: row_content_;
let update_row_content_: (row_content_, Point.t, Point.t) => row_content_;
let shape_of_row_content_: (row_content_, int) => Rows.shape;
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
let of_segment_inner:
  (Segment.t, Util.Id.Map.t(ProjectorCore.Shape.t), Util.Id.Map.t(int)) => t;
let small_cache_bound: int;
let of_segment_memo:
  Core.Memo.fn(
    (Segment.t, Util.Id.Map.t(ProjectorCore.Shape.t), Util.Id.Map.t(int)),
    t,
  );
let program_cache_bound: int;
let of_program_memo:
  Core.Memo.fn(
    (Segment.t, Util.Id.Map.t(ProjectorCore.Shape.t), Util.Id.Map.t(int)),
    t,
  );
let of_segment:
  (
    ~indent_level: Util.Id.Map.t(int)=?,
    ~is_single_line: bool=?,
    Segment.t,
    Util.Id.Map.t(ProjectorCore.Shape.t),
    Util.Id.Map.t(int)
  ) =>
  t;
let of_program_segment:
  (Segment.t, Util.Id.Map.t(ProjectorCore.Shape.t), Util.Id.Map.t(int)) => t;
let start_row_width: (measurement, t) => int;
