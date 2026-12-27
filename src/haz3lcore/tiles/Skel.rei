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
let pending: (~sort: Sort.t, list(ip)) => list(Piece.t);
let mk: (~sort: Sort.t=?, list(ip)) => t;
let at: (int, t) => option(t);
let range: t => (int, int);
