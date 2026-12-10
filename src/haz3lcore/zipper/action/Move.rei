let by_char_left: Zipper.t => option(Zipper.t);
let by_char_right: Zipper.t => option(Zipper.t);
let by_char: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let by_token: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let in_skippable_indent: Zipper.t => bool;
let local:
  (Action.chunkiness, Util.Direction.t, Zipper.t) => option(Zipper.t);
let move_until_wrap:
  (Zipper.neighbors => bool, Util.Direction.t, Zipper.t) => option(Zipper.t);
let jump_to_side_of_id_by_walking:
  (Util.Direction.t, Zipper.t, Util.Id.t) => option(Zipper.t);
let has_id_deep: (Util.Id.t, Piece.segment) => bool;
exception Not_through_tiles;
let relatives_beside_id:
  (Util.Direction.t, Util.Id.t, Segment.t) => option(Relatives.t);
let direct_jumps: ref(int);
let jump_to_side_of_id:
  (Util.Direction.t, Zipper.t, Util.Id.t) => option(Zipper.t);
let shard_locator: option(Piece.t) => option((Util.Id.t, int));
let jump_to_shard: (Zipper.t, Util.Id.t, int) => option(Zipper.t);
let canonicalize_inner_unselect:
  (
    ~locator: option((Util.Id.t, int)),
    ~target_caret: CaretBase.t,
    Zipper.t
  ) =>
  Zipper.t;
let jump_to_first_indicated: (Zipper.t, list(Util.Id.t)) => option(Zipper.t);
let jump_to_id_indicated: (Zipper.t, Util.Id.t) => option(Zipper.t);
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
    Zipper.t
  ) =>
  option(Zipper.t);
let to_point:
  (~measured: Measured.t, ~goal: Util.Point.t, Zipper.t) => option(Zipper.t);
let to_start: Zipper.t => Zipper.t;
let to_end: Zipper.t => Zipper.t;
let space_on: (Util.Direction.t, Zipper.t) => bool;
let skip_spaces: (Util.Direction.t, Zipper.t) => Zipper.t;
let to_linebreak_raw: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let to_linebreak: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let to_next_problem:
  (
    ~measured: Measured.t,
    ~problem_ids: Core.Sequence.t(Util.Id.t),
    Util.Direction.t,
    Zipper.t
  ) =>
  option(Zipper.t);
let move_dispatch:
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
let pre_unselect: (Action.move, Zipper.t) => Zipper.t;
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
