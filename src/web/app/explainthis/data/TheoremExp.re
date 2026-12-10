open Haz3lcore;
open Example;
open ExplainThisForm;

let p = pat("p");
let exp_thm = exp("h");
let pf = proof("?");
let exp_body = exp("e");
let theorem_exp_coloring_ids =
    (~body_id: Id.t, ~pat_id: Id.t, ~thm_id: Id.t, ~proof_id: Id.t)
    : list((Id.t, Id.t)) => [
  (Piece.id(p), pat_id),
  (Piece.id(exp_thm), thm_id),
  (Piece.id(pf), proof_id),
  (Piece.id(exp_body), body_id),
];
let theorem_exp_form = [
  mk_theorem([
    [space(), p, space()],
    [space(), exp_thm, space()],
    [space(), pf, space()],
  ]),
  linebreak(),
  exp_body,
];
let theorem_exp =
    (~pat_id: Id.t, ~thm_id: Id.t, ~proof_id: Id.t, ~body_id: Id.t): form => {
  id: TheoremExp,
  syntactic_form: theorem_exp_form,
  colorings: theorem_exp_coloring_ids(~body_id, ~pat_id, ~thm_id, ~proof_id),
  expandable_id: None,
  explanation:
    sprintf(
      "Asserts that the [*statement*](%s) denotes `true`, to be shown by the following [*proof*](%s). The [*name*](%s) labels the theorem and is not a value: it has no type and never evaluates. The [*body*](%s) is ordinary code, so using the theorem's name there is an unbound variable.",
      Id.to_string(thm_id),
      Id.to_string(proof_id),
      Id.to_string(pat_id),
      Id.to_string(body_id),
    ),
  examples: [
    {
      sub_id: Theorem,
      term: mk_example("theorem lem = 1 + 1 == 2 proof ? in 0"),
      message: "The statement `1 + 1 == 2` has an unfinished proof, `?`. The body is the ordinary expression `0`.",
    },
  ],
};

let tests =
    (~pat_id: Id.t, ~thm_id: Id.t, ~proof_id: Id.t, ~body_id: Id.t): group =>
  singleton(theorem_exp(~pat_id, ~thm_id, ~proof_id, ~body_id));
