let labeled_example_1: ExplainThisForm.example;
let labeled_example_2: ExplainThisForm.example;
let lab: Haz3lcore.Piece.t;
let e: Haz3lcore.Piece.t;
let labeled_exps_coloring_ids:
  (~label_id: Haz3lcore.Id.t, ~exp_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let labeled_exp_form: list(Haz3lcore.Piece.t);
let labeled_exp:
  (~label_id: Haz3lcore.Id.t, ~exp_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let labeled_exps:
  (~label_id: Haz3lcore.Id.t, ~exp_id: Haz3lcore.Id.t) => ExplainThisForm.group;
