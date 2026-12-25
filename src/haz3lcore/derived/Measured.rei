module IdTbl: Stdlib.Hashtbl.S with type key = Util.Id.t;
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
  let max_content_end: (list(Util.Point.row), t) => int;
};
module Shards: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type shard = (int, measurement);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = list(shard);
  let split_by_row: t => list(t);
};
/* the measurement of one chunk, rows counted from its own top */
type flat;
/* what a chunk holds, in order: whole pieces, and single shards of the
   tiles a module item splits between its head and foot */
type token =
  | Whole(Piece.t)
  | Shard(Tile.t, int);
type chunk = {
  /* its item's anchor (ItemSpans), derived for a module's head and foot:
     the chunk's stable identity */
  c_anchor: Util.Id.t,
  c_start: int, /* absolute starting row */
  c_height: int,
  c_tokens: list(token), /* the chunk's contents (for chunked views) */
  c_flat: flat,
};
/* measured per chunk of whole lines and composed by row offsets; lookups
   translate chunk rows to absolute ones */
type t = {
  /* the incremental cache that built it (0: none), so per-chunk views can
     be kept per editor */
  owner: int,
  chunks: array(chunk),
  /* piece id -> owning chunk's anchor; a split tile maps to its foot */
  chunk_of_id: Util.Id.Map.t(Util.Id.t),
  /* a tile split between a module's head and foot -> (head, foot) */
  split: Util.Id.Map.t((Util.Id.t, Util.Id.t)),
  /* anchor -> index in [chunks] */
  anchor_index: IdTbl.t(int),
  total_rows: int,
};
/* a tile's shards; None when the tile is not measured, e.g. in a fold */
let find_shards_by_id: (Util.Id.t, t) => option(Shards.t);
let find_shards: (~msg: string=?, Tile.t, t) => Shards.t;
let find_w: (~msg: string=?, Secondary.t, t) => measurement;
let find_g: (~msg: string=?, Grout.t, t) => measurement;
let find_pr: (~msg: string=?, Base.projector, t) => measurement;
let find_pr_opt: (Base.projector, t) => option(measurement);
let find_p: (~msg: string=?, Piece.t, t) => measurement;
let find_opt_by_id: (Util.Id.t, t) => option(measurement);
let find_by_id: (Util.Id.t, t) => option(measurement);
let row_shape: (Point.row, t) => option(Rows.shape);
/* the row's indentation: column of its first non-whitespace */
let row_indent: (Point.row, t) => int;
let min_col_of_rows: (list(Point.row), t) => Point.col;
/* every row's pieces, each row reversed */
let piece_rows: t => list(list(Piece.t));
let tile_count: t => int;
let total_rows: t => int;
/* Each row's line number, from the top. None for a row that a projector
   above it runs on into: it takes no number. */
let line_numbers: t => list(option(int));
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
let of_segment:
  (Segment.t, Util.Id.Map.t(ProjectorCore.Shape.t), Util.Id.Map.t(int)) => t;
let start_row_width: (measurement, t) => int;

/* Internal comment newlines reset the column, unlike Point.add. Deferred
   projector rows belong at the first newline and are included in m.last. */
let point_in_token: (measurement, string, int) => Point.t;
module Partition: {
  /* test hook: bodies partitioned, cumulative */
  let bodies_built: ref(int);
};
/* incremental chunked measurement, memoized per chunk anchor: an edit
   re-measures only chunks whose tokens or shape slices changed */
module Incr: {
  /* one per editor */
  type cache;
  let mk_cache: unit => cache;
  /* test hook: chunks re-measured, cumulative */
  let built: ref(int);
  let of_segment:
    (
      ~root: Sort.t=?,
      ~cache: cache,
      Segment.t,
      Util.Id.Map.t(ProjectorCore.Shape.t),
      Util.Id.Map.t(int)
    ) =>
    t;
};

let program_cache_bound: int;
let program:
  (
    ~root: Sort.t,
    ~previous:
      (Segment.t, Util.Id.Map.t(ProjectorCore.Shape.t), Util.Id.Map.t(int))
        =?,
    Segment.t,
    Util.Id.Map.t(ProjectorCore.Shape.t),
    Util.Id.Map.t(int)
  ) =>
  t;
let of_program_segment:
  (Segment.t, Util.Id.Map.t(ProjectorCore.Shape.t), Util.Id.Map.t(int)) => t;
