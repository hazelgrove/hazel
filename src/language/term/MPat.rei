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

/* What the pattern says of a module: the name that it binds, if it is well
   formed, the pattern of the name alone, and the type annotated. */
type parts = {
  name: option(Var.t),
  name_pat: t,
  typ: option(TermBase.Typ.t),
};
let parts: t => parts;
let name: t => option(Var.t);

let hole: list(TermBase.Any.t) => TermBase.MPat.term;
let cls_of_term: Grammar.mpat_term('a) => cls;
let temp: term => t;

/* The module name pattern as a value pattern, keeping its ids: a module
   binding is a value binding, checked and matched as one. What `module` binds
   is not quantified, though (ImplicitQuantification), so the name is marked, by
   a second id, which is nowhere in the program: [names_module]. */
let to_pat: t => TermBase.Pat.t;
let names_module: TermBase.Pat.t => bool;
/* The ids of a copy, under [id], of a node that had [ids]: a marked name stays
   marked. */
let renamed_ids: (list(Id.t), Id.t) => list(Id.t);

/* Mark a module's let name and distinguish both kinds of module binding
   from an ordinary let that can take a field of its own name. */
let mark_member: TermBase.Pat.t => TermBase.Pat.t;
let binds_whole: TermBase.Pat.t => bool;
