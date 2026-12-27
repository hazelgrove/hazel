[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {probe_ids: Util.MerkleSet.t((Util.Id.t, list(Var.t)))};
let empty: t;
let union_all: list(t) => t;
let equal: (t, t) => bool;
let add_self:
  (~is_probed: bool, ~captures: unit => list(Var.t), Util.Id.t, t) => t;
let mark_full: t => t;
