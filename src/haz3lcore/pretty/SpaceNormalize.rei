let tight_after: list(string);
let tight_before: list(string);
let spaced: Token.t => bool;
let needs_space: (Token.t, Token.t) => bool;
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
let normalize_piece:
  (
    ~canonicalize: bool=?,
    ~skip: Piece.t => bool=?,
    ~kept: junction => bool=?,
    Piece.t
  ) =>
  Piece.t;
