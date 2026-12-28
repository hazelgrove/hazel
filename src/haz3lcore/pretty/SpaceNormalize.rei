let tight_after: list(string);
let tight_before: list(string);
let spaced: (~sort: Sort.t=?, Token.t) => bool;
let joins: (Token.t, Token.t) => bool;
let needs_space:
  (~sort_prev: Sort.t=?, ~sort_next: Sort.t=?, Token.t, Token.t) => bool;
let space: unit => Piece.piece;
let last_token: Piece.t => option(Token.t);
let first_token: Piece.t => option(Token.t);
let go: (~only_joins: bool=?, ~canonicalize: bool=?, Segment.t) => Segment.t;
let normalize_piece:
  (~only_joins: bool=?, ~canonicalize: bool=?, Piece.t) => Piece.t;
/* The rows of a comment follow its first one, as in a reindented program. */
let go_with_comments: (~canonicalize: bool=?, Segment.t) => Segment.t;
