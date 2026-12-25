[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | ModLet
  | ModType
  | ModExp
  | ModuleMod;
include (module type of TermBase.Mod);
let fast_equal: (TermBase.Mod.t, TermBase.Mod.t) => bool;
let equal: (TermBase.Mod.t, TermBase.Mod.t) => bool;
let fast_equal_with_annotations: (TermBase.Mod.t, TermBase.Mod.t) => bool;
let rep_id: t => Id.t;
let fresh: term => t;
let hole: list(TermBase.Any.t) => TermBase.Mod.term;
let cls_of_term: Grammar.mod_term('a) => cls;
let temp: term => t;
