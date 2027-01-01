[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Wild
  | Atom(Atom.cls)
  | ListLit
  | Constructor
  | Cons
  | Var
  | LabelLit
  | Tuple
  | Parens
  | Projector
  | ApFunc
  | ApCons
  | Asc;
include (module type of TermBase.Pat);
let fast_equal: (Equality.Pat.t, Equality.Pat.t) => bool;
let equal: (Equality.Pat.t, Equality.Pat.t) => bool;
let fast_equal_with_annotations: (Equality.Pat.t, Equality.Pat.t) => bool;
let rep_id: t => Util.Id.t;
let term_of: t => TermBase.Pat.term;
let unwrap: t => (term, term => t);
let fresh: term => t;
/* After freshening, derive an inserted cast's id from its new child. */
let keep_inserted_cast: (~original: t, t) => t;
let hole: list(TermBase.Any.t) => TermBase.Pat.term;
let strip_wrappers: t => t;
let ctr_name: Grammar.pat_t('a) => option(Constructor.t);
let cls_of_term: Grammar.pat_term('a) => cls;
/* Strip parentheses, projectors and type annotations at the root. */
let unannotated: t => t;
let is_var: t => option(Var.t);
let get_num_of_vars: t => option(int);
/* The ids p's statics info is stored under: a tuple also owns its
   entries' `=` tiles, as it owns its commas */
let info_ids: t => list(Util.Id.t);
/* In binding order, with the name and its Var pattern at each occurrence. */
let map_bindings: (t, ~f: (Var.t, t) => 'a) => list('a);
let bindings: Grammar.pat_t(IdTagged.IdTag.t) => Binding.s;
/* A position identifies the part matched, including tuple labels.
   A wildcard, hole or constant pattern occupies a position without
   binding a name. */
[@deriving eq]
type position;
let binding_slots: t => list((position, option(Binding.t)));
let bound_vars: t => list(Var.t);
let get_duplicate_bindings: t => list(Var.t);
/* Whether a hole occurs in a binding position of the pattern: one a
   variable could fill. Labels, constructors and annotations are not. */
let has_hole_binder: t => bool;
