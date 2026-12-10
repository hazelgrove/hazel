[@deriving (show({with_path: false}), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | SigLet
  | SigType;
include (module type of {
  include TermBase.Sig;
});
let fresh: term => t;
let rep_id: t => Id.t;
let hole: list(TermBase.Any.t) => TermBase.Sig.term;
let cls_of_term: Grammar.sig_term('a) => cls;
let temp: term => t;
