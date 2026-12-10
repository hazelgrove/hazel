let incomplete_ids: Segment.t => Id.Map.t(unit);
let snapshot: (~enabled: bool, Zipper.t) => option(Id.Map.t(unit));
let first_linebreak: Base.segment => option((Id.t, int));
let min_indent: Segment.t => option(int);
let shift: (int, Segment.t) => Segment.t;
type child_plan =
  | Fix
  | Shift(int)
  | Leave;
let plan_tile: (Segment.t, Tile.t) => list(child_plan);
let find_tiles: (Id.Map.t(unit), Piece.segment) => list(Tile.t);
let apply_plans:
  (
    ~indent_map: Core.Lazy.t(Id.Map.t(int)),
    Id.Map.t(list(child_plan)),
    Segment.t
  ) =>
  list(Piece.piece);
let all_piece_ids: Segment.t => Id.Map.t(unit);
let snapshot_pieces: (~enabled: bool, Zipper.t) => option(Id.Map.t(unit));
let collect_lb_indents: Base.segment => list((Id.t, int));
let set_lb_indents: (Id.Map.t(int), Segment.t) => Segment.t;
let go_region:
  (~before_pieces: option(Id.Map.t(unit)), Zipper.t) => Zipper.t;
let go: (~before: option(Id.Map.t(unit)), Zipper.t) => Zipper.t;
let around:
  (~enabled: bool, Zipper.t, Zipper.t => option(Zipper.t)) =>
  option(Zipper.t);
let around_res:
  (~enabled: bool, Zipper.t, Zipper.t => Core.result(Zipper.t, 'e)) =>
  Core.result(Zipper.t, 'e);
