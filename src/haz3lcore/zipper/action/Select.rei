let local: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let piece_max_idx: Piece.t => option(int);
let focus_boundary_piece: Zipper.t => option(Piece.t);
let focus_max_idx: Zipper.t => int;
let enter_token_edge: (Util.Direction.t, int, Zipper.t) => Zipper.t;
let decompose_multi_shard_neighbor: (Util.Direction.t, Zipper.t) => Zipper.t;
let local_by_char: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let grow_by_char: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let shrink_by_char: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let local_smart: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let current_term_id: Zipper.t => option(Util.Id.t);
let tile: (Util.Id.t, Zipper.t) => option(Zipper.t);
let current_tile: Zipper.t => option(Zipper.t);
let containing_rule: Zipper.t => option(Zipper.t);
let piece_matches_shard: (Piece.t, Piece.t) => bool;
let shard_range: (Piece.t, Piece.t, Zipper.t) => option(Zipper.t);
let current_term:
  (TermData.t, ~defs_exclude_bodies: bool, ~case_rules: bool, Zipper.t) =>
  option(Zipper.t);
let term_by_extremes: (Util.Id.t, TermData.t, Zipper.t) => option(Zipper.t);
let term:
  (
    ~defs_exclude_bodies: bool,
    ~case_rules: bool,
    TermData.t,
    Util.Id.t,
    Zipper.t
  ) =>
  option(Zipper.t);
let containing_secondary_run: Zipper.t => option(Zipper.t);
let indicated_token: Zipper.t => option(Zipper.t);
let def_body_indicated:
  (Zipper.t, Language.Statics.Map.t) => option(Util.Id.t);
let parent_is_rule: (Zipper.t, Language.Statics.Map.t) => option(Util.Id.t);
let parent_term_id: (Zipper.t, Language.Statics.Map.t) => option(Util.Id.t);
let is_rule_tile: Piece.piece => bool;
let has_mod_cls:
  (Util.Id.Key.t, Util.Id.Map.t(Language.Statics.Info.t)) => bool;
let is_def_body:
  (Util.Id.t, Util.Id.Key.t, Language.Id.Map.t(Language.Statics.Info.t)) =>
  bool;
let select_as_parent:
  (Util.Id.t, Zipper.t, TermData.t, Language.Statics.Map.t) =>
  option(Zipper.t);
let parent_of_indicated:
  (Zipper.t, TermData.t, Language.Statics.Map.t) => option(Zipper.t);
let escalate_from_term:
  (
    Util.Id.t,
    Util.Id.t,
    Zipper.t,
    TermData.t,
    Language.Id.Map.t(Language.Statics.Info.t)
  ) =>
  option(Zipper.t);
let select_enclosing_term:
  (TermData.t, Measured.t, Language.Statics.Map.t, Zipper.t) =>
  option(Zipper.t);
let smart:
  (TermData.t, Language.Statics.Map.t, int, Zipper.t) => option(Zipper.t);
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
