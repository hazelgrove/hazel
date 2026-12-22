exception Empty_shard_affix;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type step = int;

/* A Tile-shaped ancestor: the caret is inside one of a tile's children. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type tile_anc = {
  id: Util.Id.t,
  form: Form.t,
  sort: Sort.t,
  shards: (list(int), list(int)),
  children: (list(Segment.t), list(Segment.t)),
};

/* A Projector-shaped ancestor: the projector context around the splice
   the caret is in. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type proj_anc = {
  id: Util.Id.t,
  kind: ProjectorCore.Kind.t,
  model: string,
  placement: ProjectorCore.Placement.t,
  show_syntax: bool,
  before: Segment.t,
  after: Segment.t,
};

/* A Splice-shaped ancestor: the caret is directly inside a splice. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type splice_anc = {
  id: Util.Id.t,
  sort: Sort.t,
};

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | Tile(tile_anc)
  | Projector(proj_anc)
  | Splice(splice_anc);

let id: t => Util.Id.t;
let is_tile: t => option(tile_anc);
let is_projector: t => option(proj_anc);
let is_splice: t => option(splice_anc);
let label: tile_anc => Label.t;
let mold: tile_anc => Mold.t;
let l_shard: tile_anc => int;
let r_shard: tile_anc => int;
let tile_nibs: tile_anc => (Nib.t, Nib.t);
let nibs: t => (Nib.t, Nib.t);
let zip: (Segment.t, t) => Base.piece;
let sort: t => Sort.t;
let disassemble: t => Siblings.t;
let missing_middle_shards: t => list(Tile.t);
let reassemble:
  (Util.Aba.t(Tile.t, Segment.t), Util.Aba.t(Tile.t, Segment.t)) => t;
