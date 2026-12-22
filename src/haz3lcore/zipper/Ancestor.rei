exception Empty_shard_affix;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type step = int;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  id: Util.Id.t,
  form: Form.t,
  sort: Sort.t,
  shards: (list(int), list(int)),
  children: (list(Segment.t), list(Segment.t)),
};
let label: t => Label.t;
let l_shard: t => int;
let nibs: t => (Nib.t, Nib.t);
let zip: (Segment.t, t) => Tile.t;
/* The ancestor again, from its zipped tile after a remold of that tile. Drops
 * the child it was zipped with. */
let unzip: (Tile.t, t) => t;
let sort: t => Sort.t;
let disassemble: t => Siblings.t;
let missing_middle_shards: t => list(Tile.t);
let reassemble:
  (Util.Aba.t(Tile.t, Segment.t), Util.Aba.t(Tile.t, Segment.t)) => t;
