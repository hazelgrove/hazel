[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Var;

include TermBase.Hyp;

[@for_tests]
let fresh: term => t = IdTagged.fresh;

let rep_id: t => Id.t = IdTagged.rep_id;

[@for_tests]
let hole = (tms: list(TermBase.Any.t)): term =>
  switch (tms) {
  | [] => EmptyHole
  | [_, ..._] => MultiHole(tms)
  };

let name = (h: t): option(Var.t) =>
  switch (h.term) {
  | Var(x) => Some(x)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

let is_unfinished = (h: t): bool =>
  switch (h.term) {
  | EmptyHole => true
  | MultiHole([Pat(p)]) =>
    switch (Pat.unannotated(p).term) {
    | EmptyHole
    | Invalid(_)
    | MultiHole(_) => true
    | Var(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Constructor(_)
    | Cons(_)
    | Tuple(_)
    | LabelLit(_)
    | Ap(_)
    | Parens(_)
    | Projector(_)
    | Qualified(_)
    | TypeParams(_)
    | Asc(_) => false
    }
  /* The reader puts any other pattern into a hole as its only guest. */
  | MultiHole(_)
  | Invalid(_)
  | Var(_) => false
  };

let cls_of_term: Grammar.hyp_term('a) => cls =
  fun
  | Invalid(_) => Invalid
  | EmptyHole => EmptyHole
  | MultiHole(_) => MultiHole
  | Var(_) => Var;

let show_cls: cls => string =
  fun
  | Invalid
  | MultiHole => "Invalid theorem name"
  | EmptyHole => "Theorem name hole"
  | Var => "Theorem name";
