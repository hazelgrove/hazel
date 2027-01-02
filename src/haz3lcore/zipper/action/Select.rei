/* Extend the selection by one step of a size */
let local:
  (Action.chunkiness, Util.Direction.t, Zipper.t) => option(Zipper.t);
/* The same, and to the end of the line, for a longer walk of Zipper.extend */
let by:
  (Action.chunkiness, Zipper.step, Util.Direction.t, Zipper.t) =>
  option(Zipper.t);
let by_linebreak:
  (Zipper.step, Util.Direction.t, Zipper.t) => option(Zipper.t);
let tile: (Util.Id.t, Zipper.t) => option(Zipper.t);
let current_tile: Zipper.t => option(Zipper.t);
let whole_piece: Zipper.t => option(Zipper.t);
let shard_range: (Piece.t, Piece.t, Zipper.t) => option(Zipper.t);
let current_term:
  (TermData.t, ~defs_exclude_bodies: bool, ~case_rules: bool, Zipper.t) =>
  option(Zipper.t);
let term:
  (
    ~defs_exclude_bodies: bool,
    ~case_rules: bool,
    TermData.t,
    Util.Id.t,
    Zipper.t
  ) =>
  option(Zipper.t);
let select_enclosing_term:
  (TermData.t, Measured.t, Language.Statics.Map.t, Zipper.t) =>
  option(Zipper.t);
let smart:
  (
    TermData.t,
    Language.Statics.Map.t,
    ~side: Util.Direction.t,
    int,
    Zipper.t
  ) =>
  option(Zipper.t);
let vertical:
  (
    Action.vertical,
    ~col_target: int,
    ~measured: Measured.t,
    ~refractor_rows: Util.Id.Map.t(int),
    ~chunkiness: Action.chunkiness=?,
    Zipper.t
  ) =>
  option(Zipper.t);
let to_point:
  (
    ~chunkiness: Action.chunkiness=?,
    ~measured: Measured.t,
    ~goal: Util.Point.t,
    Zipper.t
  ) =>
  option(Zipper.t);
let to_start: Zipper.t => Zipper.t;
let to_end: Zipper.t => Zipper.t;
let all: Zipper.t => Zipper.t;
let to_linebreak: (Util.Direction.t, Zipper.t) => option(Zipper.t);
