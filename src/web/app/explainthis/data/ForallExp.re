open Haz3lcore;
open Example;
open ExplainThisForm;

let pat_var = pat("p");
let exp_body = exp("e_body");
let forall_exp_coloring_ids =
    (~pat_id: Id.t, ~body_id: Id.t): list((Id.t, Id.t)) => [
  (Piece.id(pat_var), pat_id),
  (Piece.id(exp_body), body_id),
];
let forall_exp_form = [
  mk_forall([[space(), pat_var, space()]]),
  space(),
  exp_body,
];
let forall_exp = (~pat_id: Id.t, ~body_id: Id.t): form => {
  id: ForallExp,
  syntactic_form: forall_exp_form,
  colorings: forall_exp_coloring_ids(~pat_id, ~body_id),
  expandable_id: None,
  explanation:
    sprintf(
      "The forall expression asserts that for every value of the [*variables*](%s), the [*body*](%s) evaluates to true. This expression does not work at runtime (it would take forever if it did!), but is useful for specifying properties of functions and data types.",
      Id.to_string(pat_id),
      Id.to_string(body_id),
    ),
  examples: [],
};

let forall = (~pat_id: Id.t, ~body_id: Id.t): group =>
  singleton(forall_exp(~pat_id, ~body_id));
