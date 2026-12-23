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
/* the same, from what was found of each unchanged top-level piece before */
let incomplete_tiles_incr: t => list(Piece.tile);
let global_missing_shards: t => list(Tile.t);
/* the same, memoized per top-level piece */
let global_missing_shards_incr: t => list(Tile.t);
let convex_grout: list(Piece.piece) => list(Grout.t);
let snoc: (list('a), 'a) => list('a);
let shape_affix:
  (Util.Direction.t, t, Nib.Shape.t) =>
  (Util.Aba.t(list(Secondary.t), Grout.t), Nib.Shape.t, t);
/* [owed]: the delimiters unfinished forms around the segment still expect */
let remold: (~shape: Nib.Shape.t=?, ~owed: list(Token.t)=?, t, Sort.t) => t;
/* whether a remold of the first into the second changed nothing */
let same_tiles: (t, t) => bool;
let remold_tile: (Sort.t, Nib.Shape.t, Tile.t) => option(Tile.t);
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
let regrout_affix:
  (~skip_clean: Piece.t => bool=?, Util.Direction.t, t, Nib.Shape.t) =>
  (Trim.t, Nib.Shape.t, t);
/* ids seeding the sparse regrout's dirty set; [caret_shape] bounds the
   caret-side run, else skipped */
let stale_affix_ids:
  (~caret_shape: Nib.Shape.t=?, Util.Direction.t, t) => Util.Id.Set.t;
let split_by_matching: (Util.Id.t, t) => Util.Aba.t(t, Tile.t);
let inner_regrout: list(t) => list(t);
let reassemble: Tile.segment => t;
let presplit_orphans: t => t;
let rescan: t => t;
/* also reports whether any token became a shard */
let rescan_converting: t => (t, bool);
let trim_secondary: (Util.Direction.t, t) => t;
let edge_direction_of: (Util.Direction.t, t) => option(Util.Direction.t);
let holes: Base.segment => list(Grout.t);
let ids: t => list(Util.Id.t);
let ids_of_piece: Piece.t => list(Util.Id.t);
let first_string: list(Piece.piece) => Token.t;
let last_string: list(Piece.piece) => Language.Token.t;
let sort_of: (Skel.t, t) => Sort.t;
let root_id: (Skel.t, t) => Util.Id.t;
let deep_tile_complete: Piece.segment => bool;
let parenthesize: (~sort: Sort.t=?, t) => Piece.t;
let unparenthesize: t => t;
let split_space_run: t => (list(Piece.t), t);
let find_ctx: (t, Util.Id.t) => option((t, int, Piece.t));
/* the same pieces, by pointer */
let ptr_eq: (t, t) => bool;
/* the same program, ids included: [ptr_eq] but through the tiles above a
   caret, which every move re-zips as new objects */
let same_program: (t, t) => bool;
/* [ptr_eq], but a secondary may be a new record equal to the old */
let same_pieces: (t, t) => bool;
/* a tile ending in an item's `in` */
let is_in_tile: Piece.t => bool;
/* the segment's items: slices ending at its top-level `in`s and `;`s */
let top_items: t => list(t);
/* the new segment with the old one's pieces where they are equal, and the
   ids of the rest */
let restore_identity_dirty: (t, t) => (t, Util.Id.Set.t);
let map_deep: (t => t, Piece.segment) => t;
let skip_space: Piece.t => bool;
let skip_secondary: Piece.t => bool;
let skip_secondary_and_grout: Piece.t => bool;
let next_content: (~skip: Piece.t => bool, t, int) => option((int, Piece.t));
let prev_content: (~skip: Piece.t => bool, t, int) => option((int, Piece.t));
let is_padded: t => bool;
module IDs: {
  let replace: Piece.segment => t;
  let replace_piece: (~id: Util.Id.t=?, Base.piece) => Piece.t;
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
module SecondaryCollection: {
  type secondary_runs = Language.IdTagged.IdTag.secondary_runs;
  type secondary_map = Util.Id.Map.t(secondary_runs);
  /* a level as collection read it: its pieces, and its Exp-sorted skel
     when it has one */
  type level = {
    l_seg: t,
    l_arr: array(Piece.t),
    l_skel: option(Skel.t),
  };
  /* keyed by each level's first piece */
  type levels = Stdlib.Hashtbl.t(Util.Id.t, level);
  let record: (levels, t, array(Piece.t), option(Skel.t)) => unit;
  /* [levels] receives every level read on the way; [skel] is the top
     level's, if the caller has it; [skip]'s tiles' children are left out */
  let collect:
    (~levels: levels, ~skip: Util.Id.t => bool=?, ~skel: Skel.t=?, t) =>
    secondary_map;
};
