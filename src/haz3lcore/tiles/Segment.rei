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
let convex_grout: list(Piece.piece) => list(Grout.t);
let snoc: (list('a), 'a) => list('a);
let shape_affix: (Util.Direction.t, t, Nib.Shape.t) => Nib.Shape.t;
let tiles_remolded: ref(int);
/* How many pieces `rescan` has looked at, other than each once, to find what a
   form waits for: also for the tests. */
let pieces_searched: ref(int);
let remold: (~shape: Nib.Shape.t=?, t, Sort.t) => t;
let remold_deep: (t, Sort.t) => t;
let remold_after: (t, t, Sort.t) => t;
let is_unmolded: Tile.t => bool;
let remold_tile: (Sort.t, Nib.Shape.t, Tile.t) => option(Tile.t);
/* Whether a labeled-tuple `=` takes, as its label, an operand with this shape
   to its left */
let label_fits_after: Nib.Shape.t => bool;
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
/* For bottom-up completion only. Each tile child must already have
   been regrouted between concave edges. Splices still get a full pass. */
let regrout_level: (Nibs.shapes, t) => t;
let regrout_affix:
  (Util.Direction.t, t, Nib.Shape.t) => (Trim.t, Nib.Shape.t, t);
let split_by_matching: (Util.Id.t, t) => Util.Aba.t(t, Tile.t);
let inner_regrout: list(t) => list(t);
let reassemble: t => t;
let settle: (~was: t, ~settled: t=?, t, Sort.t) => t;
let presplit_orphans: t => t;
let rescan: t => t;
let set_free: (~opened: list(Util.Id.t), t, Sort.t) => t;
let take_back: t => t;
let trim_secondary: (Util.Direction.t, t) => t;
let take_while_secondary: t => (t, t);
let split_at_commas: t => Util.Aba.t(t, Piece.t);
let edge_direction_of: (Util.Direction.t, t) => option(Util.Direction.t);
let holes: Base.segment => list(Grout.t);
/* Every splice in a segment, nested ones too: in tile children, projector
   syntax and other splices' content. */
let splices: Base.segment => list(Base.splice);
/* The splices of a segment's own frame: not those in a projector in it. */
let direct_splices: Base.segment => list(Base.splice);
/* Index the caller's chosen frame, keeping the first splice for each id. */
let index_splices: list(Base.splice) => Util.Id.Map.t(Base.splice);
/* The projectors a segment's own frame draws: not those in a splice or in
   another projector's syntax, which other frames draw. */
let frame_projector_ids: Base.segment => list(Util.Id.t);
let ids: t => list(Util.Id.t);
let first_string: list(Piece.piece) => Token.t;
let last_string: list(Piece.piece) => Language.Token.t;
let sort_of: (Skel.t, t) => Sort.t;
let root_id: (Skel.t, t) => Util.Id.t;
let deep_tile_complete: Piece.segment => bool;
let parenthesize: (~sort: Sort.t=?, t) => Piece.t;
/* Each splice's code as it must be written where its borders do not show:
   in parentheses where it would run into the code beside it. */
let close_splices: t => t;
/* Whether a splice's code would run into the code beside it where the
   splice's borders do not show, so close_splices writes it in parentheses. */
let splice_needs_parens: t => bool;
let unparenthesize: t => t;
let split_space_run: t => (list(Piece.t), t);
let find_ctx: (t, Util.Id.t) => option((t, int, Piece.t));
let map_deep: (t => t, Piece.segment) => t;
let without_owed_spaces: t => t;
let map_indents: (~f: (Secondary.t, t) => t, t) => t;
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
  let collect: t => secondary_map;
};
let ptr_eq: (t, t) => bool;
