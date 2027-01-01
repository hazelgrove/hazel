let reuse: (Piece.segment, Piece.segment) => Segment.t;
let index: Segment.t => Id.Map.t(Piece.t);
/* A temporary index for membership, lookup and restoring a single edit. */
let originals: Segment.t => Hashtbl.t(Util.Id.t, Piece.t);
let restore: (Segment.t, Segment.t) => Segment.t;
