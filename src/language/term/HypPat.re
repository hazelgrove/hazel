[@deriving (show({with_path: false}), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Var
  | Asc;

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
  | Var(_) => Var
  | Asc(_) => Asc;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid hypothesis name"
  | MultiHole => "Broken hypothesis name"
  | EmptyHole => "Empty hypothesis name hole"
  | Var => "Hypothesis name"
  | Asc => "Hypothesis name with a kind";

let rec name = (hp: t): option(Var.t) =>
  switch (hp.term) {
  | Var(x) => Some(x)
  | Asc(hp, _) => name(hp)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

/* The kind a name is ascribed, as written. */
let kind = (hp: t): option(Var.t) =>
  switch (hp.term) {
  | Asc(_, {term: Var(k), _}) => Some(k)
  | Asc(_)
  | Var(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };
