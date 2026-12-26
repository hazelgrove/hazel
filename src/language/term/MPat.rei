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
let hole: list(TermBase.Any.t) => TermBase.MPat.term;
let cls_of_term: Grammar.mpat_term('a) => cls;
/* The module name bound, if the pattern is well formed. */
let name: t => option(Var.t);
/* The id of the name itself, without its annotation. */
let name_id: t => option(Id.t);
/* Whether the name is a hole, which a module could still be bound by. */
let has_hole: t => bool;
let temp: term => t;
/* The module name pattern as a value pattern, keeping its ids: a module
   binding is a value binding, checked and matched as one. */
let to_pat: t => TermBase.Pat.t;
/* Whether [to_pat] made it of a name: what `module` binds is not quantified. */
let is_module_name: TermBase.Pat.t => bool;
/* What to_pat makes of a capitalized name, as that name again; None for any
   other pattern. */
let of_pat: TermBase.Pat.t => option(t);
