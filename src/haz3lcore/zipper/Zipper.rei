include (module type of {
  include ZipperBase;
});
let init: unit => t;
let zip: t => Segment.t;
let unzip: (~direction: Util.Direction.t=?, Segment.t) => t;
let right_sibling_is_space: t => bool;
let in_leading_whitespace: t => bool;
let leading_whitespace_context: t => option((int, Util.Id.t));
let caret_to_start: t => t;
let refresh_ids: t => t;
let hole_markers:
  (~protect: Util.Id.t => bool, ~added: Util.Id.t => bool=?, unit) =>
  (Piece.t => Piece.t, t => t);
let take_manuals: (Segment.t, t) => (Refractor.RefractorList.t, t);
let restore_pinned_hole: (t, Util.Id.t, Segment.t) => Segment.t;
let regrout_segment: (Refractors.t, Segment.t) => Segment.t;
let regrout: (~grout_id: Util.Id.t=?, Util.Direction.t, t) => t;
let remold: (t, ~root: Sort.t) => t;
let remold_regrout: (Util.Direction.t, t, ~root: Sort.t) => t;
let settle:
  (
    ~grout_id: Util.Id.t=?,
    ~was: Segment.t,
    ~settled: Segment.t=?,
    ~root: Sort.t,
    ~d: Util.Direction.t,
    t
  ) =>
  t;
let rescan: t => t;
let clear_buffer: t => t;
let clear_unparsed_buffer: t => t;
let destroy_selection: t => t;
let char_selection_offsets: t => (option(int), option(int));
let has_char_selection: t => bool;
let place: (t, ~root: Sort.t) => Form.Expansion.place;
let typed_piece: (~id: Util.Id.t, Token.t, t, ~root: Sort.t) => Piece.t;
let exposed_pieces: (list(Token.t), t, ~root: Sort.t) => Segment.t;
let exposed: (string, t, ~root: Sort.t) => Segment.t;
let split_char_selection:
  (t, ~root: Sort.t) => (Segment.t, Segment.t, Segment.t);
let normalize_char_selection: (t, ~root: Sort.t) => t;
let normalize_and_destroy_selection: (t, ~root: Sort.t) => t;
let unselect_and_zip: (~erase_buffer: bool=?, t) => Segment.t;
let replace_selection: (Util.Direction.t, Segment.t, t) => t;
/* Moves the focus one token in a direction */
type step = (Util.Direction.t, t) => option(t);
/* Extends the selection by a walk of any number of steps, and joins the forms
   it took apart once at its end. This is the only way to get a step. Inside
   the walk forms may be loose: look only at the tokens next to the caret
   (generalized_neighbors), not at the pieces around it. */
let extend: ((step, t) => option(t), t) => option(t);
let toggle_focus: t => t;
let focus_on: (Util.Direction.t, t) => t;
let directional_unselect: (Util.Direction.t, t) => t;
let unselect: t => t;
let move: (Util.Direction.t, t) => option(t);
/* extend by one step */
let select: (Util.Direction.t, t) => option(t);
let generalized_neighbor: (Util.Direction.t, t) => option(Piece.t);
type neighbors = (option(Piece.t), option(Piece.t));
let generalized_neighbors: t => neighbors;
let neighbor_token: (Util.Direction.t, t) => option(Token.t);
let neighbor_tokens: t => (option(Token.t), option(Token.t));
/* From a token boundary, travel by graphemes of the touching tokens. */
let move_over: (Util.Direction.t, int, t) => option(t);
let do_until_piece: (t => option(t), neighbors => bool, t) => option(t);
let do_until: (t => option(t), neighbors => bool, t) => option(t);
let do_to_extreme: (t => option(t), t) => t;
let linebreak_on: (Util.Direction.t, neighbors) => bool;
let local_missing_shards: t => list(Tile.t);
let missing_shards_hd: t => option(Tile.t);
let next_delimiter: t => option(Token.t);
let find_missing_shard: (~partner: Util.Id.t=?, Token.t, t) => option(Tile.t);
/* These put a segment where the caret is, in place of what is selected. What is
 * around it is as it was until it is settled (Settle). */
let insert_segment: (t, Segment.t) => t;
/* With the caret on the given side of it */
let replace_selected: (Util.Direction.t, Segment.t, t) => t;
/* With it selected */
let replace_and_select: (Util.Direction.t, Segment.t, t) => t;
let adj_pos: (Util.Direction.t, t) => t;
let put_down_no_reassemble: (Segment.t, t) => t;
let put_down_seg: (Util.Direction.t, Segment.t, t) => t;
let delete: (Util.Direction.t, t) => option(t);
let adjacent_monotile: (Util.Direction.t, t) => option(Tile.t);
let adjacent_monotile_id: (Util.Direction.t, t) => option(Util.Id.t);
let adjacent_monotile_or_new_id: (Util.Direction.t, t) => Util.Id.t;
let representative_piece: t => option((Piece.t, Util.Direction.t));
/* The token containing an Inner caret, including a partial selection. */
let caret_token: t => option(string);
/* The same text position inside a comment, including its unfinished end. */
let in_comment: t => option(t);

/* Caret (and any selection) within one string or quoted label, where an
   Enter makes a text box or does nothing. */
let within_string_or_label: t => bool;
/* Whether the caret's row ends (Right) or starts (Left) at the caret, which
   can be inside a token, with or without a selection */
let text_linebreak_on: (Util.Direction.t, t) => bool;
/* Token-wise Home/End remains cheap on code; within multiline tokens
   the caller steps by grapheme so internal line boundaries are reachable. */
let do_until_text_linebreak:
  ((Util.Direction.t, t) => option(t), Util.Direction.t, t) => option(t);
let multiline_step: (Util.Direction.t, t) => bool;
module Caret: {
  let token_offset: (Token.t, int) => int;
  let inner_offset: (int, t) => int;
  let offset: t => int;
  let set: (caret, t) => t;
  let nhbr_max_idx: (Util.Direction.t, t) => option(int);
  let direction: t => option(Util.Direction.t);
  let inner_grapheme_offset: int => int;
  let point: (Measured.t, t) => Util.Point.t;
  type t = ZipperBase.caret;
};
let trim_selected_text: (~printed: Segment.t=?, t, string) => string;
let do_towards_point:
  (
    ~anchor: Measured.Point.t=?,
    ~measured: Measured.t,
    ~force_progress: bool=?,
    (Util.Direction.t, t) => option(t),
    Measured.Point.t,
    t
  ) =>
  option(t);
let drag_anchor_point: (Measured.t, t) => Util.Point.t;
let selection_anchor_point: (Measured.t, t) => option(Util.Point.t);
let set_buffer: (t, ~mode: Selection.buffer, ~content: Segment.t) => t;
