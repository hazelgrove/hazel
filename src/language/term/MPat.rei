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
   binding is a value binding, checked and matched as one. An annotation on
   the module name does not quantify (ImplicitQuantification), so the name
   carries an extra id, nowhere in the program: [names_module]. */
let to_pat: t => TermBase.Pat.t;
let names_module: TermBase.Pat.t => bool;
/* Undo to_pat, recognizing also a capitalized name without a marker. */
let of_pat: TermBase.Pat.t => option(t);
/* A copy keeps its written place after an implicit occurrence and
   any module marker last. Without a place the occurrence may be ordinary. */
let renamed_ids:
  (~implicit: unit => Id.t, ~without_place: unit => Id.t=?, IdTagged.t('a)) =>
  list(Id.t);
