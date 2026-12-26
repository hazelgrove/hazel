exception Empty_shard_affix;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type step = int;
/* A tile around the caret, which is in one of its children. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type tile_anc = {
  id: Util.Id.t,
  form: Form.t,
  sort: Sort.t,
  shards: (list(int), list(int)),
  children: (list(Segment.t), list(Segment.t)),
};
/* A projector around the caret, which is in one of its splices: its syntax
   is [before], that splice, and [after]. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type proj_anc = {
  id: Util.Id.t,
  kind: ProjectorCore.Kind.t,
  model: string,
  before: Segment.t,
  after: Segment.t,
};
/* A splice around the caret, which is in its content. */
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
let is_splice: t => option(splice_anc);
let label: tile_anc => FormLabel.t;
let mold: tile_anc => Mold.t;
let l_shard: tile_anc => int;
let nibs: t => (Nib.t, Nib.t);
/* The piece a frame makes around the segment the caret is in. */
let zip: (Segment.t, t) => Piece.t;
let sort: t => Sort.t;
let disassemble: t => Siblings.t;
let missing_middle_shards: t => list(Tile.t);
let reassemble:
  (Util.Aba.t(Tile.t, Segment.t), Util.Aba.t(Tile.t, Segment.t)) => t;
