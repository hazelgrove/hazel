type t =
  | Op(root)
  | Pre(root, t)
  | Post(t, root)
  | Bin(t, root, t)
[@deriving (show({ with_path: false }), sexp, yojson)]
and root = Util.Aba.t(int, t);
let root: t => root;
exception Input_contains_secondary;
exception Nonconvex_segment;
[@deriving show({ with_path: false })]
type ip = (int, Piece.t);
let mk: (~sort: Sort.t=?, list(ip)) => t;
/* Whether two pieces bind and chain alike, regardless of their ids.
   In particular the spelling of a convex operand token can change. */
let alike: (Piece.t, Piece.t) => bool;
/* A previous skeleton at the same root sort, re-indexed for the new
   level if the pieces still chain and bind the same way. */
let reuse:
  (~prev: option((list(Piece.t), t)), list(Piece.t)) => option(t);
let range: t => (int, int);
