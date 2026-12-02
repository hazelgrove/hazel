[@deriving (show({with_path: false}), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Var;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid type alias"
  | MultiHole => "Broken type alias"
  | EmptyHole => "Type alias hole"
  | Var => "Type alias";

/* TPat's helpers over a stage's terms */
module Make = (S: Stage.S) => {
  module Tagged = IdTagged.Make(S.Tag);
  module G = Grammar.Make(S);
  module TB = TermBase.Make(S);
  module MT = MapTerm.Make(S);

  include TB.TPat;
  include MT.TPat;

  let rep_id: t => Id.t = IdTagged.rep_id;

  let fresh: term => t = Tagged.fresh;

  let tyvar_of_utpat = ({term, _}: t): option(TypVar.t) =>
    switch (term) {
    | Var(x) => Some(x)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => None
    };

  let hole = (tms: list(TB.Any.t)): TB.TPat.term =>
    switch (tms) {
    | [] => EmptyHole
    | [_, ..._] => MultiHole(tms)
    };

  let cls_of_term: G.tpat_term('a) => cls =
    fun
    | Invalid(_) => Invalid
    | EmptyHole => EmptyHole
    | MultiHole(_) => MultiHole
    | Var(_) => Var;
};

include Make(Stage.Internal);

let fast_equal = Equality.syntactic.tpat;
let equal = fast_equal;

let temp: term => t =
  term => {
    term,
    annotation: IdTag.Internal.temp(),
  };
