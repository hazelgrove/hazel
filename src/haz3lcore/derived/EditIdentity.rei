let reuse: (Piece.segment, Piece.segment) => Segment.t;
let index: Segment.t => Id.Map.t(Piece.t);
let restore:
  (~originals: Id.Map.t(Piece.t), Segment.t, Segment.t) => Segment.t;
