[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | ModLet
  | ModType
  | ModExp
  | ModuleMod
  | ModVal;
include (module type of TermBase.Mod);
let fast_equal: (TermBase.Mod.t, TermBase.Mod.t) => bool;
let equal: (TermBase.Mod.t, TermBase.Mod.t) => bool;
let fast_equal_with_annotations: (TermBase.Mod.t, TermBase.Mod.t) => bool;
let rep_id: t => Id.t;
let fresh: term => t;
let hole: list(TermBase.Any.t) => TermBase.Mod.term;
let cls_of_term: Grammar.mod_term('a) => cls;
let temp: term => t;
let with_def: (t, TermBase.Exp.t) => t;
let is_value_shape: list(t) => bool;
let split_pending: list(t) => (list(t), option((t, list(t))));
let modval_defs: list(t) => list(TermBase.Exp.t);
let with_modval_defs: (list(t), list(TermBase.Exp.t)) => list(t);
let modval_lookup: (list(t), Var.t) => option(TermBase.Exp.t);
let add_modval: (list(t), Var.t, TermBase.Exp.t) => list(t);
