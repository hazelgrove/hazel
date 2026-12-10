type t =
  | Op(root)
  | Pre(root, t)
  | Post(t, root)
  | Bin(t, root, t)
[@deriving (show({with_path: false}), sexp, yojson)]
and root = Util.Aba.t(int, t);
let root: t => root;
exception Input_contains_secondary;
exception Nonconvex_segment;
[@deriving show({with_path: false})]
type ip = (int, Piece.t);
let is_chainable: (Piece.t, Piece.t) => bool;
module Stacks: {
  [@deriving show({with_path: false})]
  type skel = t;
  [@deriving show({with_path: false})]
  type t = {
    output: list(skel),
    shunted: list(ip),
  };
  let empty: t;
  let pop_chain: (~popped: list(ip)=?, list(ip)) => (list(ip), list(ip));
  let shapes: (~sort: Sort.t, Piece.t) => (Nib.Shape.t, Nib.Shape.t);
  let shapes_of_chain:
    (~sort: Sort.t, list(ip)) => option((Nib.Shape.t, Nib.Shape.t));
  let push_output: (~sort: Sort.t, ~prec: Precedence.t=?, t) => t;
  let push_shunted: (~sort: Sort.t, ip, t) => t;
  let finish: (~sort: Sort.t, t) => t;
};
let mk: (~sort: Sort.t=?, list(ip)) => t;
let range: t => (int, int);
