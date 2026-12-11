[@deriving (show({with_path: false}), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Var;

include TermBase.HypPat;

let fresh: term => t = IdTagged.fresh;

let rep_id: t => Id.t = IdTagged.rep_id;

let hole = (tms: list(TermBase.Any.t)): term =>
  switch (tms) {
  | [] => EmptyHole
  | [_, ..._] => MultiHole(tms)
  };

let cls_of_term: Grammar.hyp_pat_term('a) => cls =
  fun
  | Invalid(_) => Invalid
  | EmptyHole => EmptyHole
  | MultiHole(_) => MultiHole
  | Var(_) => Var;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid hypothesis name"
  | MultiHole => "Broken hypothesis name"
  | EmptyHole => "Empty hypothesis name hole"
  | Var => "Hypothesis name";

let name = (hp: t): option(Var.t) =>
  switch (hp.term) {
  | Var(x) => Some(x)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };
