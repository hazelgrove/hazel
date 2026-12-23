include (module type of {
  include ZipperBase;
});
let init: unit => t;
let zip: t => Segment.t;
let unzip: (~direction: Util.Direction.t=?, Segment.t) => t;
let caret_to_start: t => t;
let regrout: (Util.Direction.t, t) => t;
let remold: (t, ~root: Sort.t) => t;
let remold_regrout: (Util.Direction.t, t, ~root: Sort.t) => t;
let rescan_parent_shards: t => option(Relatives.t);
let rescan_reassemble:
  (~with_parent: bool=?, Util.Direction.t, t, ~root: Sort.t) => t;
let clear_unparsed_buffer: t => t;
let destroy_selection: (t, ~root: Sort.t) => t;
let char_selection_offsets: t => (option(int), option(int));
let has_char_selection: t => bool;
let split_char_selection: t => (Segment.t, Segment.t, Segment.t);
let normalize_char_selection: (t, ~root: Sort.t) => t;
let normalize_and_destroy_selection: (t, ~root: Sort.t) => t;
let unselect_and_zip: (~erase_buffer: bool=?, t) => Segment.t;
/* Only shows or selects the segment: to edit, replace_selected and
 * replace_and_select settle what is around it too. */
let replace_selection: (Util.Direction.t, Segment.t, t) => t;
let grow_selection: t => option(t);
let grow_selection_raw: t => option(t);
let shrink_selection: t => option(t);
let toggle_focus: t => t;
let set_focus: (t, Util.Direction.t) => t;
let edited: (t, ~root: Sort.t) => Relatives.edit;
let directional_unselect: (Util.Direction.t, t) => t;
let unselect: t => t;
let move: (Util.Direction.t, t) => option(t);
let select: (Util.Direction.t, t) => option(t);
let generalized_neighbor: (Util.Direction.t, t) => option(Piece.t);
type neighbors = (option(Piece.t), option(Piece.t));
let generalized_neighbors: t => neighbors;
let neighbor_token: (Util.Direction.t, t) => option(Token.t);
let neighbor_tokens: t => (option(Token.t), option(Token.t));
let do_until_piece: (t => option(t), neighbors => bool, t) => option(t);
let do_until: (t => option(t), neighbors => bool, t) => option(t);
let do_to_extreme: (t => option(t), t) => t;
let linebreak_on: (Util.Direction.t, neighbors) => bool;
let do_until_linebreak: (t => option(t), Util.Direction.t, t) => option(t);
let local_missing_shards: t => list(Tile.t);
let missing_shards_hd: t => option(Tile.t);
let find_missing_shard: (Token.t, t) => option(Tile.t);
let insert_segment: (~d: Util.Direction.t=?, t, Segment.t, ~root: Sort.t) => t;
/* Like insert_segment, for text that comes from elsewhere: its delimiters can
 * be those that a form around it waits for. */
let paste_segment: (t, Segment.t, ~root: Sort.t) => t;
/* Put a segment in place of what is selected, with the caret on the given
 * side of it, and what is around it molded for it. */
let replace_selected: (Util.Direction.t, Segment.t, t, ~root: Sort.t) => t;
/* The same, with the segment selected after. */
let replace_and_select: (Util.Direction.t, Segment.t, t, ~root: Sort.t) => t;
let adj_pos: (Util.Direction.t, t) => t;
let put_down_no_reassemble: (Segment.t, t) => t;
let put_down_seg: (Util.Direction.t, Segment.t, t, ~root: Sort.t) => t;
let can_put_down: t => bool;
let put_down_target: (Util.Direction.t, Tile.t, t, ~root: Sort.t) => t;
let put_down: (t, ~root: Sort.t) => option(t);
let delete: (Util.Direction.t, t, ~root: Sort.t) => option(t);
let adjacent_monotile_id: (Util.Direction.t, t) => option(Util.Id.t);
let adjacent_monotile_or_new_id: (Util.Direction.t, t) => Util.Id.t;
let representative_piece: t => option((Piece.t, Util.Direction.t));
/* The token containing an Inner caret, including a partial selection. */
let caret_token: t => option(string);
/* Caret (and any selection) within one string or quoted label, where an
   inserted linebreak would split the token. */
let within_string_or_label: t => bool;
/* Token-wise Home/End remains cheap on code; within multiline comments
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
let selection_anchor_point: (Measured.t, t) => option(Util.Point.t);
let set_buffer: (t, ~mode: Selection.buffer, ~content: Segment.t) => t;
