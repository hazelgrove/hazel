[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Var;

include TermBase.Hyp;

let fresh: term => t = IdTagged.fresh;

let rep_id: t => Id.t = IdTagged.rep_id;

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

let cls_of_term: Grammar.hyp_term('a) => cls =
  fun
  | Invalid(_) => Invalid
  | EmptyHole => EmptyHole
  | MultiHole(_) => MultiHole
  | Var(_) => Var;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid fact name"
  | MultiHole => "Broken fact name"
  | EmptyHole => "Fact name hole"
  | Var => "Fact name";
