let tight_after: list(string);
let tight_before: list(string);
let spaced: (~sort: Sort.t=?, Token.t) => bool;
let joins: (Token.t, Token.t) => bool;
let needs_space:
  (~sort_prev: Sort.t=?, ~sort_next: Sort.t=?, Token.t, Token.t) => bool;
let space: unit => Piece.piece;
let last_token: Piece.t => option(Token.t);
let first_token: Piece.t => option(Token.t);
/* A token's identity across an edit: its tile's id and shard number */
type token_key = (Id.t, int);
type junction =
  | Between(token_key, token_key) /* sibling pieces */
  | After_shard(token_key) /* a shard and its child's first piece */
  | Before_shard(token_key); /* a child's last piece and the next shard */
let bare_junctions: Segment.t => list(junction);
let go:
  (
    ~canonicalize: bool=?,
    ~skip: Piece.t => bool=?,
    ~kept: junction => bool=?,
    Segment.t
  ) =>
  Segment.t;
/* The rows of a comment follow its first one, as in a reindented program. */
let go_with_comments: (~canonicalize: bool=?, Segment.t) => Segment.t;
