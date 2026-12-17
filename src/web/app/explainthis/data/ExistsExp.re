open Haz3lcore;
open Example;
open ExplainThisForm;

let pat = pat("x");
let exp_arg = exp("exp_arg");
let exists_exp_coloring_ids =
    (~pat_id: Id.t, ~body_id: Id.t): list((Id.t, Id.t)) => [
  (Piece.id(pat), pat_id),
  (Piece.id(exp_arg), body_id),
];
let exists_exp_form = [
  mk_exists([[space(), pat, space()]]),
  space(),
  exp_arg,
];
let exists_exp = (~pat_id: Id.t, ~body_id: Id.t): form => {
  id: ExistsExp,
  syntactic_form: exists_exp_form,
  colorings: exists_exp_coloring_ids(~pat_id, ~body_id),
  expandable_id: Some((Piece.id(pat), [exp_arg])),
  explanation:
    sprintf(
      "Asserts that for some total value of the [*variable*](%s) the [*body*](%s) denotes `true`. Like `forall`, it ranges over total values only and states a property rather than computing one, so it does not run.",
      Id.to_string(pat_id),
      Id.to_string(body_id),
    ),
  examples: [
    {
      sub_id: Exists,
      term:
        mk_example("theorem t = exists (k : Int) -> 2 * k == 6 proof ? in 0"),
      message: "The statement of `t` says some Int `k` doubles to 6. Proving it means naming one.",
    },
  ],
};

let exists = (~pat_id: Id.t, ~body_id: Id.t): group =>
  singleton(exists_exp(~pat_id, ~body_id));
