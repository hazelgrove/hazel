let test_true_ex: ExplainThisForm.example;
let test_false_ex: ExplainThisForm.example;
let exp_body: Haz3lcore.Piece.t;
let test_exp_coloring_ids:
  (~body_id: Haz3lcore.Id.t) => list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let test_exp_form: list(Haz3lcore.Piece.t);
let test_exp: (~body_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let tests: (~body_id: Haz3lcore.Id.t) => ExplainThisForm.group;
