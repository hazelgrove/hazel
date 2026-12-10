let hinted_test_true_ex: ExplainThisForm.example;
let hinted_test_false_ex: ExplainThisForm.example;
let exp_body: Haz3lcore.Piece.t;
let hint: Haz3lcore.Piece.t;
let hinted_test_exp_coloring_ids:
  (~body_id: Haz3lcore.Id.t, ~hint_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let hinted_test_exp_form: list(Haz3lcore.Piece.t);
let hinted_test_exp:
  (~hint_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let tests:
  (~hint_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.group;
