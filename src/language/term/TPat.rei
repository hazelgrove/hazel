[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Var
  | Param
  | Tuple
  | Parens;
include (module type of TermBase.TPat);
let fast_equal: (Equality.TPat.t, Equality.TPat.t) => bool;
let equal: (Equality.TPat.t, Equality.TPat.t) => bool;
let rep_id: t => Id.t;
let fresh: term => t;
let rename: (TyVar.t, t) => t;
let hole: list(TermBase.Any.t) => TermBase.TPat.term;
let cls_of_term: Grammar.tpat_term('a) => cls;
let temp: term => t;

/* The pattern with every type variable restored to its written name. */
let to_written: t => t;

/* [tp] with any enclosing parentheses removed. */
let unwrap_parens: t => t;

/* Where the program writes the name that a binder binds (IdTagged.place): in
   any parentheses around it, as in `poly (a), b -> …`. */
let place_of_name: t => option(Id.t);

/* The name a (possibly parameterized, possibly parenthesized) alias head
   binds: `T` for `T`, `T(a, b)` and `(T)`; None for holes and tuples. */
let head_name_of: t => option(TyVar.t);

/* The name the head of a type declaration binds, the type pattern that binds
   it, and the head's parameters. None when it names no alias. */
let head_of: t => option((TyVar.t, t, list(t)));

/* The head of a type declaration with its name and parameters replaced. */
let rename_head: (TyVar.t, list(t), t) => t;

/* Whether a binder list does not say how many it binds. A hole alone, as in
   `poly ? -> …`, is a list not yet written: it stands for any binders, one or
   more, and names none. In `poly ?, ? -> …` each stands for one. Whatever
   matches the binders of two types, or of a type and a `typfun`, or type
   arguments to binders, takes the other side's where one is such a list. */
let binds_any_number: t => bool;

/* The variables bound more than once in a binder list (`poly a, a -> …`)
   or alias head (`type E(a, a) = …`). */
let duplicate_binders: list(t) => list(TyVar.t);
