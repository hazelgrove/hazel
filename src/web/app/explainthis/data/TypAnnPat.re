open Haz3lcore;
open Example;
open ExplainThisForm;
let p = pat("p");
let typ = typ("ty");
let typann_pat_coloring_ids =
    (~pat_id: Id.t, ~typ_id: Id.t): list((Id.t, Id.t)) => [
  (Piece.id(p), pat_id),
  (Piece.id(typ), typ_id),
];
let typann_pat_form = [p, space(), typeann(), space(), typ];
let typann_pat = (~pat_id: Id.t, ~typ_id: Id.t): form => {
  id: TypAnnPat,
  syntactic_form: typann_pat_form,
  colorings: typann_pat_coloring_ids(~pat_id, ~typ_id),
  expandable_id: None,
  explanation:
    sprintf(
      "Says that the values matched by the [pattern](%s) have the [type](%s). An expression known to have another type is reported as a type error.",
      Id.to_string(pat_id),
      Id.to_string(typ_id),
    ),
  examples: [],
};

let typann = (~pat_id: Id.t, ~typ_id: Id.t): group =>
  singleton(typann_pat(~pat_id, ~typ_id));
