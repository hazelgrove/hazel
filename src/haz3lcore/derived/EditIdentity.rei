let reuse: (Piece.segment, Piece.segment) => Segment.t;
let index: Segment.t => Id.Map.t(Piece.t);
/* Preserve a closed subtree that the transformation cannot target.
   The enclosing tile must have kept its identity, form and shards. */
let restore:
  (~keep_children: Tile.t => bool=?, Segment.t, Segment.t) => Segment.t;
