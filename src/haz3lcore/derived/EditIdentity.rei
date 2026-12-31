let reuse: (Piece.segment, Piece.segment) => Segment.t;
let index: Segment.t => Id.Map.t(Piece.t);
let restore: (Segment.t, Segment.t) => Segment.t;
