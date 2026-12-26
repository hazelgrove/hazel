let by_char: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let by_token: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let local:
  (Action.chunkiness, Util.Direction.t, Zipper.t) => option(Zipper.t);
let jump_to_side_of_id_by_walking:
  (Util.Direction.t, Zipper.t, Util.Id.t) => option(Zipper.t);
exception Not_through_tiles;
let direct_jumps: ref(int);
let jump_to_side_of_id:
  (Util.Direction.t, Zipper.t, Util.Id.t) => option(Zipper.t);
/* (tile_id, shard_idx) precisely identifies a single shard of a tile.
 * Shards of a multi-shard tile share `tile_id` so id alone is
 * ambiguous; `shard_idx` is the shard's index within the tile's label. */
type inner_locator =
  | Shard(Util.Id.t, int)
  | SecondaryId(Util.Id.t);
let inner_locator_of_piece: option(Piece.t) => option(inner_locator);
let canonicalize_inner_unselect:
  (~locator: option(inner_locator), ~target_caret: CaretBase.t, Zipper.t) =>
  Zipper.t;
let jump_to_id_indicated: (Zipper.t, Util.Id.t) => option(Zipper.t);
let jump_to_tile: (Zipper.t, Util.Id.t) => option(Zipper.t);
let to_next_grout: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let skip_refractor_dead_rows:
  (
    ~refractor_rows: Util.Id.Map.t(int),
    ~measured: Measured.t,
    ~dir: int,
    int
  ) =>
  int;
let vertical:
  (
    ~col_target: int,
    ~measured: Measured.t,
    ~refractor_rows: Util.Id.Map.t(int),
    Action.vertical,
    ZipperBase.t
  ) =>
  option(ZipperBase.t);
let to_point:
  (~measured: Measured.t, ~goal: Util.Point.t, Zipper.t) => option(Zipper.t);
/* Out of the splice the caret is in, at its [d] edge. */
let exit_current_splice: (Util.Direction.t, Zipper.t) => option(Zipper.t);
/* Into the projector beside the caret on side [d], if it has splices. */
let enter_neighbor_projector:
  (Util.Direction.t, Zipper.t) => option(Zipper.t);
/* The caret at the far left of the whole program, out of any splice. */
let to_top: Zipper.t => Zipper.t;
/* The caret at a point in a splice's own frame, entering it if need be. */
let jump_to_id_anywhere:
  (~projectors: Util.Id.Map.t(Base.projector), Zipper.t, Util.Id.t) =>
  option(Zipper.t);
let to_splice_point:
  (
    ~measured: Measured.t,
    ~projectors: Util.Id.Map.t(Base.projector),
    ~splice_id: Util.Id.t,
    ~goal: Util.Point.t,
    Zipper.t
  ) =>
  option(Zipper.t);
let to_start: Zipper.t => Zipper.t;
let to_end: Zipper.t => Zipper.t;
let to_linebreak_raw: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let to_linebreak: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let unselect_at_focus: Zipper.t => Zipper.t;
let skip_indent: (~fuel: int=?, Util.Direction.t, Zipper.t) => Zipper.t;
let go:
  (
    ~statics: Language.Statics.Map.t,
    ~problem_ids: Core.Sequence.t(Util.Id.t),
    ~col_target: int,
    ~measured: Measured.t,
    ~refractor_rows: Util.Id.Map.t(int),
    Action.move,
    Zipper.t
  ) =>
  option(Zipper.t);
