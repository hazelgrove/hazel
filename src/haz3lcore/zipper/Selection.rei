[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type buffer =
  | Parsed
  | Unparsed;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type mode =
  | Normal
  | Buffer(buffer);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type anchor_caret = CaretBase.t;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  focus: Util.Direction.t,
  content: Segment.t,
  mode,
  anchor_caret,
  smart_rounded: bool,
};
let mk:
  (
    ~mode: mode=?,
    ~focus: Util.Direction.t=?,
    ~anchor_caret: CaretBase.t=?,
    ~smart_rounded: bool=?,
    Segment.t
  ) =>
  t;
let mk_buffer: (buffer, ~smart_rounded: bool=?, Segment.t) => t;
let is_buffer: t => bool;
let non_empty_parsed_buffer: t => bool;
let buffer_cls: t => string;
let selection_ids: t => list(Util.Id.t);
let empty: t;
let toggle_focus: t => t;
/* Where the anchor is shown, and so what is selected: at its token's outer
   edge while smart_rounded. anchor_caret still has where the selection began,
   which is shown again once the selection is back within that token. */
let shown_anchor: t => CaretBase.t;
let is_empty: t => bool;
let focus_piece: t => option(Piece.t);
let anchor_piece: t => option(Piece.t);
let push: (Piece.t, t) => t;
let push_raw: (Piece.t, t) => t;
let pop: t => option((Piece.t, t));
