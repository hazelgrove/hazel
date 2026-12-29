[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Var;
include (module type of TermBase.Hyp);
let fresh: term => t;
let rep_id: t => Id.t;
let name: t => option(Var.t);
let hole: list(TermBase.Any.t) => term;
let cls_of_term: Grammar.hyp_term('a) => cls;
let show_cls: cls => string;
