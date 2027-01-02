exception Empty_segment;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = Base.segment;
let equiv_mod_grout:
  (~mold_sorts: bool=?, Piece.segment, Piece.segment) => bool;
let empty: list('a);
let cons: ('a, list('a)) => list('a);
let concat: list(list('a)) => list('a);
let fold_right: (('a, 'b) => 'b, list('a), 'b) => 'b;
let rev: list('a) => list('a);
let incomplete_tiles: list(Piece.piece) => list(Piece.tile);
let incomplete_tiles_deep: (~side: Util.Direction.t=?, t) => list(Piece.tile);
let global_missing_shards: t => list(Tile.t);
let convex_grout: list(Piece.piece) => list(Grout.t);
let snoc: (list('a), 'a) => list('a);
let shape_affix: (Util.Direction.t, t, Nib.Shape.t) => Nib.Shape.t;
let tiles_remolded: ref(int);
/* How many pieces `rescan` has looked at, other than each once, to find what a
   form waits for: also for the tests. */
let pieces_searched: ref(int);
let remold: (~shape: Nib.Shape.t=?, t, Sort.t) => t;
let remold_deep: (t, Sort.t) => t;
let last_unclosed: t => option((t, Tile.t, t));
let remold_after: (t, t, Sort.t) => t;
let is_unmolded: Tile.t => bool;
let remold_tile: (Sort.t, Nib.Shape.t, Tile.t) => option(Tile.t);
/* Whether a labeled-tuple `=` takes, as its label, an operand with this shape
   to its left */
let label_fits_after: Nib.Shape.t => bool;
/* A complete definition ending in in, or a written semicolon. */
let ends_item: Piece.t => bool;
/* A declaration already at signature sort starts an item, even after
   a missing separator on the same line. */
let starts_declaration: Piece.t => bool;
let item_hole: Piece.t => bool;
let is_item_gap: (array(Piece.t), int) => bool;
let has_item_gap: t => bool;
/* Apply f to each run between implicit item separators, flagging the runs after the first. */
let map_item_lines: (t, ~f: (bool, t) => t) => t;
/* Whether the next token starts another item. The pieces preceding
   it, most recent first, can have a line break on either side of
   a missing semicolon. */
let at_item: (Form.Expansion.place, t) => Form.Expansion.place;
let after_form: (Form.Expansion.place, Tile.t) => Form.Expansion.place;
let after_item_gap: (Form.Expansion.place, t) => bool;
let skel: (~sort: Sort.t=?, list(Piece.t)) => Skel.t;
module Trim: {
  type seg = t;
  type t;
  let grouts: t => list(Grout.t);
  let ws: t => seg;
  let strip_grout: t => t;
  let regrout: (Nibs.shapes, t) => t;
  let to_seg: t => list(Piece.piece);
};
/* Includes a new wrapper of the very same whitespace or grout. */
let shared_piece: (Piece.t, Piece.t) => bool;
/* The first segment if the second has the same pieces, in memory. */
let shared: (t, t) => t;
/* ~deep=false when each child has already been regrouted.
   An operand hole whose id satisfies [protect] stands as an operand. */
let regrout:
  (
    ~deep: bool=?,
    ~protect: Util.Id.t => bool=?,
    (Nib.Shape.t, Nib.Shape.t),
    t
  ) =>
  list(Piece.piece);
let regrout_affix:
  (
    ~deep: bool=?,
    ~protect: option(Util.Id.t => bool),
    Util.Direction.t,
    t,
    Nib.Shape.t
  ) =>
  (Trim.t, Nib.Shape.t, t);
let split_by_matching: (Util.Id.t, t) => Util.Aba.t(t, Tile.t);
let inner_regrout: (~protect: Util.Id.t => bool=?, list(t)) => list(t);
let reassemble: t => t;
let is_open_case: Piece.t => bool;
let place_inside:
  (~in_case: Lazy.t(bool), Tile.t, int) => Form.Expansion.place;
let opens_as_typed: (Form.Expansion.place, Tile.t) => bool;
let can_take_in: Tile.t => bool;
let member_as_expression: Tile.t => Tile.t;
let member_in: Tile.t => Tile.t;
let take_in: t => option((Tile.t, t));
let count_tokens: t => int;
let split_tokens: (int, t) => (t, t);
/* Split off the suffix of shared tiles and intervening gaps.
   [before] has already had secondary pieces and grout removed. */
let split_unchanged_suffix: (~before: t, t) => (t, t);
/* [joined] sees each token that becomes a shard of a different tile
   when a change of sort makes the enclosing forms read differently. */
let settle:
  (
    ~was: t,
    ~settled: t=?,
    ~keep_tokens: t => bool=?,
    ~joined: (Tile.t, Tile.t) => unit=?,
    t,
    Sort.t
  ) =>
  t;
/* Also whether tokens open other forms than before, so that the pieces inside of
   some form are others. */
let settle_reading:
  (
    ~was: t,
    ~settled: t=?,
    ~keep_tokens: t => bool=?,
    ~joined: (Tile.t, Tile.t) => unit=?,
    ~keep_forms: Tile.t => bool=?,
    t,
    Sort.t
  ) =>
  (t, bool);

let presplit_orphans: t => t;
let starts_sum: t => bool;
let ends_a_type: (~in_exp: bool, ~leading_plus: bool, Tile.t) => bool;
let in_item: Sort.t => Sort.t;
let next_sort: (Sort.t, Tile.t) => Sort.t;

/* Would the last delimiter come from an earlier operator? For an open
   form, `following` is the rest of the slot. */
let is_cut_by: (~following: t=?, FormLabel.t, Tile.t) => bool;
let is_cut_at: (~following: t=?, Form.Expansion.place, Tile.t) => bool;

/* The pieces following a token that opens a different form. */
let release_children: (Sort.t, Tile.t) => t;
let sort_after: (~skip_labels: bool, Sort.t, t) => Sort.t;
/* Returns its input unchanged (physically) if no shard changed.
   [fresh] means every token is new and none already share a tile. */
let rescan: (~fresh: bool=?, t) => t;
let set_free: (~opened: list(Util.Id.t), t, Sort.t) => t;
let take_back: t => t;
let trim_secondary: (Util.Direction.t, t) => t;
let edge_direction_of: (Util.Direction.t, t) => option(Util.Direction.t);
let holes: Base.segment => list(Grout.t);
let keeps_holes: (~before: Base.segment, Base.segment) => bool;
let ids: t => list(Util.Id.t);
let first_string: list(Piece.piece) => Token.t;
let last_string: list(Piece.piece) => Language.Token.t;
let sort_of: (Skel.t, t) => Sort.t;
let root_id: (Skel.t, t) => Util.Id.t;
let tiles: t => list(Tile.t);
let deep_tile_complete: Piece.segment => bool;
let complete_through_children: Tile.t => bool;
let parenthesize: (~sort: Sort.t=?, t) => Piece.t;
let refractor_target:
  (~first: bool, ~file_end: unit => bool, t) => (t, Util.Id.t);
let unparenthesize: t => t;
let split_space_run: t => (list(Piece.t), t);
let find_ctx: (t, Util.Id.t) => option((t, int, Piece.t));
let map_deep: (t => t, Piece.segment) => t;
let exists_deep: (~f: Piece.t => bool, t) => bool;
let holes_before_comments: t => t;
let closing_padding: t => t;
let before_close: t => t;
let without_owed_spaces_here: t => t;
let without_owed_spaces: t => t;
let map_indents: (~f: (Secondary.t, t) => t, t) => t;
let skip_space: Piece.t => bool;
let skip_secondary: Piece.t => bool;
let skip_secondary_and_grout: Piece.t => bool;
let next_content: (~skip: Piece.t => bool, t, int) => option((int, Piece.t));
let prev_content: (~skip: Piece.t => bool, t, int) => option((int, Piece.t));
let is_padded: t => bool;
module IDs: {
  /* Share a renaming across segments, open ancestors and edits. */
  let fresh:
    (
      ~make: unit => Util.Id.t=?,
      ~renaming: ref(Util.Id.Map.t(Util.Id.t)),
      Util.Id.t
    ) =>
    Util.Id.t;
  let map: (Util.Id.t => Util.Id.t, t) => t;
  let replace:
    (
      ~make: unit => Util.Id.t=?,
      ~renaming: ref(Util.Id.Map.t(Util.Id.t))=?,
      Piece.segment
    ) =>
    (t, Util.Id.Map.t(Util.Id.t));
  let all: Piece.segment => list(Util.Id.t);
  let all_piece: Base.piece => list(Util.Id.t);
};
let to_string:
  (
    ~holes: string=?,
    ~concave_holes: string=?,
    ~refractors: list((Util.Id.t, 'a))=?,
    ~refractor_seg_to_seg:
      (list((Util.Id.t, 'a)), Base.segment) =>
      (list((Util.Id.t, 'a)), Base.segment),
    ~projector_to_segment: Base.projector => Base.segment,
    Base.segment
  ) =>
  Language.Token.t;
let has_more_pieces: (~than: int, t) => bool;
module SecondaryCollection: {
  type secondary_runs = Language.IdTagged.IdTag.secondary_runs;
  type secondary_map = Stdlib.Hashtbl.t(Util.Id.t, secondary_runs);
  /* A segment as collection read it: its pieces as an array, and its
     skeleton at sort Exp unless it is nonconvex. */
  type level = {
    seg: t,
    pieces: array(Piece.t),
    skel: option(Skel.t),
  };
  /* By the id of a segment's first piece. */
  type levels = Stdlib.Hashtbl.t(Util.Id.t, level);
  /* Collect just this level, leaving the children to their reader. */
  let read: (~previous: levels=?, levels, t) => level;
  let one_level:
    (~previous: levels, ~levels: levels, t, secondary_map) => level;
  /* Adds every segment it reads to [levels]. */
  let collect: (~levels: levels, t) => secondary_map;
};
let ptr_eq: (t, t) => bool;
