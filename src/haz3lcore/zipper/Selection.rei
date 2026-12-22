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
/* Invariant: content is joined, like any other segment (Segment.reassemble):
   the delimiters it has of one form are one tile, however they came to be
   selected. For the tokens at its ends by themselves, use end_piece. */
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
/* The outermost selected token on a side, by itself. This is what the inner
   offset of an end on that side is in. */
let end_piece: (Util.Direction.t, t) => option(Piece.t);
let focus_piece: t => option(Piece.t);
let anchor_piece: t => option(Piece.t);
/* Whether both ends are in, or at the edges of, the same token */
let is_one_token: t => bool;
/* Move one token into or out of the selection at the focus. If it is a
   delimiter, content is no longer joined until rejoin; to extend the
   selection of a zipper, use Zipper.extend, which sees to that. */
let push: (Piece.t, t) => t;
let pop: t => option((Piece.t, t));
let rejoin: t => t;
