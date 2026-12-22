[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type anchor_caret = CaretBase.t;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  focus: Util.Direction.t,
  content: Segment.t,
  anchor_caret,
  smart_rounded: bool,
};
let mk:
  (
    ~focus: Util.Direction.t=?,
    ~anchor_caret: CaretBase.t=?,
    ~smart_rounded: bool=?,
    Segment.t
  ) =>
  t;
let selection_ids: t => list(Util.Id.t);
let empty: t;
let toggle_focus: t => t;
let is_empty: t => bool;
let focus_piece: t => option(Piece.t);
let anchor_piece: t => option(Piece.t);
let push: (Piece.t, t) => t;
let push_raw: (Piece.t, t) => t;
let pop: t => option((Piece.t, t));
