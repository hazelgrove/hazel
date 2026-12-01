open Haz3lcore;
open Example;
open ExplainThisForm;

/* Ported from Nishant's explore-keyword branch. */

let explored = exp("e");
let pf = proof("?");
let explore_exp_coloring_ids =
    (~exp_id: Id.t, ~proof_id: Id.t): list((Id.t, Id.t)) => [
  (Piece.id(explored), exp_id),
  (Piece.id(pf), proof_id),
];
let explore_exp_form = [
  mk_explore_proof([[space(), explored, space()], [space(), pf, space()]]),
];
let explore_exp = (~exp_id: Id.t, ~proof_id: Id.t): form => {
  id: ExploreExp,
  syntactic_form: explore_exp_form,
  colorings: explore_exp_coloring_ids(~exp_id, ~proof_id),
  expandable_id: None,
  explanation:
    sprintf(
      "Opens a stepper on the [*expression*](%s), with no goal to reach. Its [*steps*](%s) rewrite the expression, as a theorem's steps rewrite its statement, and are written here as `explore e proof <steps> end`; `explore e end` has none yet. The expression's free variables are assumed, at the types their uses expect, so it can be explored symbolically. The stepper can turn the explore into a theorem stating that the expression equals where the steps got to. As a program, an explore is `()`.",
      Id.to_string(exp_id),
      Id.to_string(proof_id),
    ),
  examples: [
    {
      sub_id: Explore,
      term:
        mk_example("explore (1 + 2) * x proof from 1 + 2 do step end end"),
      message: "The steps rewrite `(1 + 2) * x` to `3 * x`, with `x` assumed to be an `Int`.",
    },
  ],
};

let tests = (~exp_id: Id.t, ~proof_id: Id.t): group =>
  singleton(explore_exp(~exp_id, ~proof_id));
