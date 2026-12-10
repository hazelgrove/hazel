exception Empty_segment;
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t = Base.segment;
let equiv_mod_grout:
  (~mold_sorts: bool=?, Piece.segment, Piece.segment) => bool;
let piece_equiv_mod_grout: (~mold_sorts: bool, Piece.t, Piece.t) => bool;
let empty: list('a);
let cons: ('a, list('a)) => list('a);
let concat: list(list('a)) => list('a);
let fold_right: (('a, 'b) => 'b, list('a), 'b) => 'b;
let rev: list('a) => list('a);
let incomplete_tiles: list(Piece.piece) => list(Piece.tile);
let incomplete_tiles_deep: t => list(Piece.tile);
let incomplete_tiles_deep_acc: (list(Piece.tile), t) => list(Piece.tile);
let incomplete_tiles_to_missing_shards: list(Tile.t) => list(Tile.t);
let global_missing_shards: t => list(Tile.t);
let tiles: list(Piece.piece) => list(Piece.tile);
let convex_grout: list(Piece.piece) => list(Grout.t);
let snoc: (list('a), 'a) => list('a);
let shape_affix:
  (Util.Direction.t, t, Nib.Shape.t) =>
  (Util.Aba.t(list(Secondary.t), Grout.t), Nib.Shape.t, t);
let remold: (~shape: Nib.Shape.t=?, t, Sort.t) => t;
let remold_tile: (Sort.t, Nib.Shape.t, Tile.t) => option(Tile.t);
let subsort_of: Sort.t => list(Sort.t);
let remold_template: (Sort.t, Nib.Shape.t, t) => t;
let remold_template_uni: (Sort.t, Nib.Shape.t, t) => (t, Nib.Shape.t, t);
let remold_typ: (Nib.Shape.t, t) => t;
let remold_typ_uni: (Nib.Shape.t, t, list(Sort.t)) => (t, Nib.Shape.t, t);
let remold_pat_uni: (Nib.Shape.t, t, list(Sort.t)) => (t, Nib.Shape.t, t);
let remold_pat: (Nib.Shape.t, t) => t;
let remold_tpat_uni: (Nib.Shape.t, t, list(Sort.t)) => (t, Nib.Shape.t, t);
let remold_tpat: (Nib.Shape.t, t) => t;
let remold_exp_uni: (Nib.Shape.t, t, list(Sort.t)) => (t, Nib.Shape.t, t);
let remold_rul: (Nib.Shape.t, t) => t;
let remold_exp: (Nib.Shape.t, t) => t;
let remold_mod_uni: (Nib.Shape.t, t, list(Sort.t)) => (t, Nib.Shape.t, t);
let remold_mod: (Nib.Shape.t, t) => t;
let remold_sig: (Nib.Shape.t, t) => t;
let remold_mpat: (Nib.Shape.t, t) => t;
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
  (Util.Direction.t, t, Nib.Shape.t) => (Trim.t, Nib.Shape.t, t);
let split_by_matching: (Util.Id.t, t) => Util.Aba.t(t, Tile.t);
let inner_regrout: list(t) => list(t);
let reassemble: Tile.segment => t;
let presplit_orphans: t => t;
let rescan: t => t;
let trim_f: (list(Base.piece) => list(Base.piece), Util.Direction.t, t) => t;
let trim_secondary: (Util.Direction.t, t) => t;
let edge_shape_of: (Util.Direction.t, t) => option(Nib.Shape.t);
let edge_direction_of: (Util.Direction.t, t) => option(Util.Direction.t);
let holes: Base.segment => list(Grout.t);
let ids: t => list(Util.Id.t);
let ids_of_piece: Base.piece => list(Util.Id.t);
let first_string: list(Piece.piece) => Token.t;
let last_string: list(Piece.piece) => Language.Token.t;
let sort_of: (Skel.t, t) => Sort.t;
let root_id: (Skel.t, t) => Util.Id.t;
let deep_tile_complete: Piece.segment => bool;
let mk_duo: (Sort.t, t) => Piece.t;
let parenthesize: (~sort: Sort.t=?, t) => Piece.t;
let unparenthesize: t => t;
let split_space_run: t => (list(Piece.t), t);
let find_ctx: (t, Util.Id.t) => option((t, int, Piece.t));
let map_deep: (t => t, Piece.segment) => t;
let skip_space: Piece.t => bool;
let skip_secondary: Piece.t => bool;
let skip_secondary_and_grout: Piece.t => bool;
let next_content: (~skip: Piece.t => bool, t, int) => option((int, Piece.t));
let prev_content: (~skip: Piece.t => bool, t, int) => option((int, Piece.t));
let take_while_secondary: t => (t, t);
let padding_of: t => (t, t);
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
  let collect_before: (t, int) => list(Secondary.t);
  let collect_after: (t, int) => list(Secondary.t);
  let piece_id: (t, int) => option(Util.Id.t);
  let collect_from_seg_direct: (t, secondary_map) => secondary_map;
  let collect_from_seg: (t, secondary_map) => secondary_map;
  let collect_from_skel: (t, Skel.t, secondary_map) => secondary_map;
  let collect: t => secondary_map;
};
let ptr_eq: (t, t) => bool;
