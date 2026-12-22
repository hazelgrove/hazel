type t = {
  seg: Segment.t,
  completed: Segment.t,
  shard_records: list(CanonicalCompletion.shard_record),
  reified: Segment.t,
  orig_ids: Stdlib.Hashtbl.t(Id.t, unit),
};
let collect_ids: Segment.t => Stdlib.Hashtbl.t(Id.t, unit);
let mk: (~obligations: list(TypeObligations.t), Segment.t) => t;
let prefix_of: (t, Id.t, int) => option(Language.IdTagged.IdTag.shard_prefix);
let find_reified: (t, Id.t) => option(Tile.t);
let site_owed_pieces: (t, Id.t) => list(Piece.t);
