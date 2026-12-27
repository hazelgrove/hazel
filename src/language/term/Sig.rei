[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | SigLet
  | SigType
  | SigModule;
include (module type of TermBase.Sig);
let fast_equal: (t, t) => bool;
let fast_equal_with_annotations: (t, t) => bool;
let fresh: term => t;
let rep_id: t => Id.t;
let hole: list(TermBase.Any.t) => TermBase.Sig.term;
let cls_of_term: Grammar.sig_term('a) => cls;
let temp: term => t;
