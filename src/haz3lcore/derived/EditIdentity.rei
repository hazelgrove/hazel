let same_content: (Piece.segment, Piece.segment) => bool;
let same_piece: (Base.piece, Base.piece) => bool;
let same_content_children:
  (list(Piece.segment), list(Piece.segment)) => bool;
let same_shape: (Tile.t, Tile.t) => bool;
let reuse: (Piece.segment, Piece.segment) => Segment.t;
let reuse_piece: (Base.piece, Base.piece) => Piece.t;
let index: Segment.t => Id.Map.t(Piece.t);
let restore: (Segment.t, Segment.t) => Segment.t;
