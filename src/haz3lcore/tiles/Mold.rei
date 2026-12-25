[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  out: Sort.t,
  in_: list(Sort.t),
  nibs: Nibs.t,
};
let mk_op: (Sort.t, list(Sort.t)) => t;
let mk_pre: (Language.Precedence.t, Sort.t, list(Sort.t)) => t;
let mk_pre': (Language.Precedence.t, Sort.t, list(Sort.t), Sort.t) => t;
let mk_post: (Language.Precedence.t, Sort.t, list(Sort.t)) => t;
let mk_bin:
  (~l: Sort.t=?, ~r: Sort.t=?, Language.Precedence.t, Sort.t, list(Sort.t)) =>
  t;
let mk_bin':
  (Language.Precedence.t, Sort.t, Sort.t, list(Sort.t), Sort.t) => t;
let nibs: (~index: int, t) => Nibs.t;
let nib_shapes: (~index: int, t) => Nibs.shapes;
let is_infix_op: t => bool;
let is_prefix_op: t => bool;
