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
/* Whether a name has yet to be written, or what is there is no pattern yet. */
let is_unfinished: t => bool;
let hole: list(TermBase.Any.t) => term;
let cls_of_term: Grammar.hyp_term('a) => cls;
let show_cls: cls => string;
