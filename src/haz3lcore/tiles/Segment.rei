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
let incomplete_tiles_deep: t => list(Piece.tile);
let global_missing_shards: t => list(Tile.t);
/* Same walks, sharing the unchanged top-level pieces. */
let incomplete_tiles_incr: t => list(Tile.t);
let global_missing_shards_incr: t => list(Tile.t);
let convex_grout: list(Piece.piece) => list(Grout.t);
let snoc: (list('a), 'a) => list('a);
let shape_affix: (Util.Direction.t, t, Nib.Shape.t) => Nib.Shape.t;
let tiles_remolded: ref(int);
/* How many pieces `rescan` has looked at, other than each once, to find what a
   form waits for: also for the tests. */
let pieces_searched: ref(int);
/* The hole that a slice needs at its end to stand alone, if it ends in an
   `in`, a `;` or an operator, whose operand is in the next slice. */
let end_hole: (~id: unit => Id.t, t) => option(Piece.t);
/* [owed]: the delimiters that the form around the segment still expects right
   after it; none for a whole program, or where the form has its next one */
let remold: (~shape: Nib.Shape.t=?, ~owed: list(Token.t)=?, t, Sort.t) => t;
let remold_deep: (t, Sort.t) => t;
let last_unclosed: t => option((t, Tile.t, t));
let is_unmolded: Tile.t => bool;
let remold_tile: (Sort.t, Nib.Shape.t, Tile.t) => option(Tile.t);
/* Whether a labeled-tuple `=` takes, as its label, an operand with this shape
   to its left */
let label_fits_after: Nib.Shape.t => bool;
/* Calls to [skel], for the editor work budgets. */
let skels_built: ref(int);
let skel: (~sort: Sort.t=?, list(Piece.t)) => Skel.t;
module Trim: {
  type seg = t;
  type t = Util.Aba.t(list(Secondary.t), Grout.t);
  let empty: Util.Aba.t(list('a), 'b);
  let rev:
    Util.Aba.t(list(Secondary.t), Grout.t) =>
    Util.Aba.t(list(Secondary.t), Grout.t);
  let cons_w:
    (Secondary.t, (list(list(Secondary.t)), list('a))) =>
    Util.Aba.t(list(Secondary.t), 'a);
  let cons_g:
    (Grout.t, (list(list('a)), list(Grout.t))) =>
    Util.Aba.t(list('a), Grout.t);
  let ws: t => seg;
  let strip_grout: t => t;
  let merge: t => t;
  let add_grout: (Nib.Shape.t, t) => t;
  let regrout: (Nibs.shapes, t) => t;
  let to_seg: t => list(Piece.piece);
};
let regrout: ((Nib.Shape.t, Nib.Shape.t), t) => list(Piece.piece);
/* regrout, for a segment whose tiles' children are all regrouted already:
   the same result, without going through them again. */
let regrout_top: ((Nib.Shape.t, Nib.Shape.t), t) => list(Piece.piece);
let regrout_affix:
  (~skip_clean: Piece.t => bool=?, Util.Direction.t, t, Nib.Shape.t) =>
  (Trim.t, Nib.Shape.t, t);
/* Any junction in this child segment or below it needs regrouting. */
let stale_in_seg: t => bool;
/* ids seeding the sparse regrout's dirty set; [ancestor] bounds the
   caret-side run, else skipped */
let stale_affix_ids:
  (~ancestor: (Util.Id.t, Nib.Shape.t)=?, Util.Direction.t, t) =>
  Util.Id.Set.t;
let split_by_matching: (Util.Id.t, t) => Util.Aba.t(t, Tile.t);
let inner_regrout: list(t) => list(t);
let reassemble: t => t;
let settle: (~was: t, ~settled: t=?, t, Sort.t) => t;
let presplit_orphans: t => t;
/* Returns its input unchanged (physically) if no shard changed. */
let rescan: t => t;
let set_free: (~before: t=?, ~opened: list(Util.Id.t), t, Sort.t) => t;
/* Reunite the shards of an incomplete form for completion. Preserves
   physical identity unless pieces need to be completed together. */
let take_back: (~sort: Sort.t, t) => t;
let trim_secondary: (Util.Direction.t, t) => t;
let edge_direction_of: (Util.Direction.t, t) => option(Util.Direction.t);
let holes: Base.segment => list(Grout.t);
let ids: t => list(Util.Id.t);
let ids_of_piece: Piece.t => list(Util.Id.t);
let first_string: list(Piece.piece) => Token.t;
let last_string: list(Piece.piece) => Language.Token.t;
let sort_of: (Skel.t, t) => Sort.t;
let root_id: (Skel.t, t) => Util.Id.t;
/* None if the pieces are no single term, as in a partial selection. */
let root_id_opt: t => option(Util.Id.t);
let deep_tile_complete: Piece.segment => bool;
let parenthesize: (~sort: Sort.t=?, t) => Piece.t;
let unparenthesize: t => t;
let split_space_run: t => (list(Piece.t), t);
let find_ctx: (t, Util.Id.t) => option((t, int, Piece.t));
/* the same pieces, by pointer */
let ptr_eq: (t, t) => bool;
/* Same syntax including all IDs, even if rebuilt by an edit. */
let same_pieces: (t, t) => bool;
/* a tile ending in an item's `in` */
let is_in_tile: Piece.t => bool;
/* the sort at which a program with that root sort is read */
let root_sort: Sort.t => Sort.t;
/* the new segment with the old one's pieces where they are equal, and the
   ids of the rest */
let restore_identity_dirty: (t, t) => (t, Util.Id.Set.t);
let map_deep: (t => t, Piece.segment) => t;
let exists_deep: (~f: Piece.t => bool, t) => bool;
let without_owed_spaces: t => t;
let map_indents: (~f: (~blank: bool, Secondary.t, t) => t, t) => t;
let skip_space: Piece.t => bool;
let skip_secondary: Piece.t => bool;
let skip_secondary_and_grout: Piece.t => bool;
let next_content: (~skip: Piece.t => bool, t, int) => option((int, Piece.t));
let prev_content: (~skip: Piece.t => bool, t, int) => option((int, Piece.t));
let is_padded: t => bool;
module IDs: {
  let replace: Piece.segment => (t, Util.Id.Map.t(Util.Id.t));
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
  type child =
    | Skip
    | Read
    | Known(Skel.t);
  type secondary_runs = Language.IdTagged.IdTag.secondary_runs;
  type secondary_map = Util.Id.Map.t(secondary_runs);
  /* A segment as collection read it: its pieces as an array, and its
     skeleton at sort Exp unless it is nonconvex. */
  type level = {
    seg: t,
    pieces: array(Piece.t),
    skel: option(Skel.t),
  };
  /* By the id of a segment's first piece. */
  type levels = Stdlib.Hashtbl.t(Util.Id.t, level);
  /* [levels] receives every level read on the way; [skel] is the top
     level's, if the caller has it. [child_read] can skip a parsed child
     or supply its skeleton while collecting its secondary again.
     [parsed_operand] names a prefix in this segment whose right
     operand already has its secondary, like a skipped child. */
  let collect:
    (
      ~levels: levels,
      ~child_read: (Util.Id.t, t) => child=?,
      ~parsed_operand: Util.Id.t=?,
      ~skel: Skel.t=?,
      t
    ) =>
    secondary_map;
};
