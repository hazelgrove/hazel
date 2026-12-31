open Haz3lcore;
open Example;
open ExplainThisForm;

let name = hyp("t");
let exp_thm = exp("h");
let exp_body = exp("e");
let theorem_exp_coloring_ids =
    (~body_id: Id.t, ~name_id: Id.t, ~thm_id: Id.t): list((Id.t, Id.t)) => [
  (Piece.id(name), name_id),
  (Piece.id(exp_thm), thm_id),
  (Piece.id(exp_body), body_id),
];
let theorem_exp_form = [
  mk_theorem([[space(), name, space()], [space(), exp_thm, space()]]),
  linebreak(),
  exp_body,
];
let theorem_exp = (~name_id: Id.t, ~thm_id: Id.t, ~body_id: Id.t): form => {
  id: TheoremExp,
  syntactic_form: theorem_exp_form,
  colorings: theorem_exp_coloring_ids(~body_id, ~name_id, ~thm_id),
  expandable_id: None,
  explanation:
    sprintf(
      "Gives the [*name*](%s) to a [*statement*](%s) you can cite in later proofs in the [*body*](%s). An expression with that name still needs its own variable binding.",
      Id.to_string(name_id),
      Id.to_string(thm_id),
      Id.to_string(body_id),
    ),
  examples: [],
};

let tests = (~name_id: Id.t, ~thm_id: Id.t, ~body_id: Id.t): group =>
  singleton(theorem_exp(~name_id, ~thm_id, ~body_id));
