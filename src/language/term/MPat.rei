[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Var
  | Asc;
include (module type of TermBase.MPat);
let fresh: term => t;
let rep_id: t => Id.t;
let names: t => list(Var.t);
let hole: list(TermBase.Any.t) => TermBase.MPat.term;
let cls_of_term: Grammar.mpat_term('a) => cls;
let temp: term => t;

/* The module name pattern as a value pattern, keeping its ids: a module
   binding is a value binding, checked and matched as one. What `module` binds
   is not quantified, though (ImplicitQuantification), so the name is marked, by
   a second id, which is nowhere in the program: [names_module]. */
let to_pat: t => TermBase.Pat.t;
let names_module: TermBase.Pat.t => bool;
