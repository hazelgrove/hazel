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
/* Replacing pieces pairwise under this relation preserves mk.
   The caller still reads the new pieces at every index. */
let same_input: (Piece.t, Piece.t) => bool;
let mk: (~sort: Sort.t=?, list(ip)) => t;
let range: t => (int, int);
