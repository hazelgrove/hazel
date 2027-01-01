/* Split forms into individual shards before checking runs across children. */
let taken_apart: Segment.t => Segment.t;
/* Only the first shard inherits the form's id when read on its own. */
let own_id: Tile.t => Util.Id.t;

/* Count pieces including gaps, then characters into the indexed piece. */
type place = {
  index: int,
  into: int,
};
let place_in: (int, int, list(Token.t)) => place;
type joined = {
  tokens: Segment.t,
  caret: place,
  is_changed: bool,
};

/* A projector contributes no text. A gap contributes its spaces. */
let run_text: Piece.t => option(string);
let byte_length: Piece.t => int;
/* Read in order. Each call returns the tile starting at the current byte
   offset, if any, then advances by the supplied byte length. */
let original_at: (Segment.t, int) => option(Tile.t);

/* Preserve the character position when replacing [start, stop) with new words. */
let recut_caret: (place, int, int, Segment.t, list(Token.t)) => place;
/* Recut touching tokens at this level only. Probes and intact forms
   separate runs. Use join_run where there is no caret to track. */
let cut_runs:
  (
    ~at_edit: bool=?,
    ~is_probed: Util.Id.t => bool,
    ~caret: place,
    Segment.t
  ) =>
  joined;
let join_run: (~is_probed: Util.Id.t => bool, Segment.t) => Segment.t;
/* Check the whole segment as if all forms were split and no probes present. */
let keeps_tokens: Segment.t => bool;

/* Touching runs examined, for the editing budgets. */
let runs_cut: ref(int);
