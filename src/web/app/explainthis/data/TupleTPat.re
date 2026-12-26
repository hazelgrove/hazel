open Haz3lcore;
open Example;
open ExplainThisForm;

/* `a, b` as the binder of `poly`, `typfun` or `abs`. */
let tuple_tpat = (~binder_ids: list(Id.t)): form => {
  let n = List.length(binder_ids);
  let (seg, pieces) = tpat_list("a", n);
  {
    id: TupleTPat,
    syntactic_form: seg,
    colorings: zip_colorings(pieces, binder_ids),
    expandable_id: None,
    explanation:
      Printf.sprintf(
        "Binds %s together; all %d type arguments are passed in one application.",
        links("type variable", binder_ids),
        n,
      ),
    examples: [],
  };
};

let tuple_tpats = (~binder_ids: list(Id.t)): group =>
  singleton(tuple_tpat(~binder_ids));
