[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Var;
include (module type of TermBase.TPat);
let fast_equal: (Equality.TPat.t, Equality.TPat.t) => bool;
let equal: (Equality.TPat.t, Equality.TPat.t) => bool;
let rep_id: t => Id.t;
let fresh: term => t;
let rename: (TyVar.t, t) => t;
/* [tp] as the user wrote it: a renamed binder back under its written name. */
let as_written: t => t;
let hole: list(TermBase.Any.t) => TermBase.TPat.term;
let cls_of_term: Grammar.tpat_term('a) => cls;
let temp: term => t;
