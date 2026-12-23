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
/* Whether a hole occurs in a binding position of the pattern: one a
   variable could fill. Labels, constructors and annotations are not. */
let has_hole_binder: t => bool;
/* Whether a type is written anywhere in the pattern. */
let is_annotated: t => bool;
/* The function-definition sugar `f(args)`, curried `f(args)(more)` or
   either with `: ret`: the name, the argument pattern of each application
   and the return type. The name may carry an ascription. A nullary `f()`
   carries `Id.nullary_ap_flag` on its argument tuple, replaced by a
   deterministic id so the arguments are a well-formed pattern once they
   become a function's. */
let function_sugar: t => option((t, list(t), option(TermBase.Typ.t)));
/* The pattern that names the binding: the function name for the sugar, the
   pattern itself otherwise. */
let binder: t => t;
