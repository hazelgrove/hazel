let by_char: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let by_token: (Util.Direction.t, Zipper.t) => option(Zipper.t);
let local:
  (Action.chunkiness, Util.Direction.t, Zipper.t) => option(Zipper.t);
let jump_to_side_of_id_by_walking:
  (Util.Direction.t, Zipper.t, Util.Id.t) => option(Zipper.t);
let projector_path: (Util.Id.t, Segment.t) => option(list(Base.projector));
exception Not_through_tiles;
let direct_jumps: ref(int);
let jump_to_side_of_id:
  (Util.Direction.t, Zipper.t, Util.Id.t) => option(Zipper.t);
let jump_to_id_indicated: (Zipper.t, Util.Id.t) => option(Zipper.t);
let jump_to_tile: (Zipper.t, Util.Id.t) => option(Zipper.t);
let after_completion: (~was: Zipper.t, Zipper.t) => option(Zipper.t);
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
