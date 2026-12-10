[@deriving (show({with_path: false}), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Var
  | Asc;
include (module type of {
  include TermBase.MPat;
});
let fresh: term => t;
let rep_id: t => Id.t;
let names: t => list(Var.t);
let hole: list(TermBase.Any.t) => TermBase.MPat.term;
let cls_of_term: Grammar.mpat_term('a) => cls;
let temp: term => t;
