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
let shapes: (~sort: Sort.t, Piece.t) => (Nib.Shape.t, Nib.Shape.t);
let mk: (~sort: Sort.t=?, list(ip)) => t;
let range: t => (int, int);
