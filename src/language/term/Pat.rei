[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Wild
  | ExplicitNonlabel
  | Atom(Atom.cls)
  | ListLit
  | Constructor
  | Cons
  | Var
  | Label
  | TupLabel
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
/* A labeled field `label=value` that elaboration makes up, with ids derived
   from `source`. */
let labeled_field: (~salt: string, ~source: Util.Id.t, string, t) => t;
let hole: list(TermBase.Any.t) => TermBase.Pat.term;
let strip_wrappers: t => t;
let ctr_name: Grammar.pat_t('a) => option(Constructor.t);
let cls_of_term: Grammar.pat_term('a) => cls;
let is_var: t => option(Var.t);
let get_var: t => option(Var.t);
let get_num_of_vars: t => option(int);
let match_tup_label:
  Grammar.pat_t(IdTagged.IdTag.t) => option((LabeledTuple.label, t));
let get_label: t => option(LabeledTuple.label);
let bindings: Grammar.pat_t(IdTagged.IdTag.t) => Binding.s;
let bound_vars: t => list(Var.t);
let get_duplicate_bindings: t => list(Var.t);
