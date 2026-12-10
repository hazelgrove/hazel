let labeled_example_1: ExplainThisForm.example;
let labeled_example_2: ExplainThisForm.example;
let lab: Haz3lcore.Piece.t;
let p: Haz3lcore.Piece.t;
let labeled_pats_coloring_ids:
  (~label_id: Haz3lcore.Id.t, ~pat_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let labeled_pat_form: list(Haz3lcore.Piece.t);
let labeled_pat:
  (~label_id: Haz3lcore.Id.t, ~pat_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let labeled_pats:
  (~label_id: Haz3lcore.Id.t, ~pat_id: Haz3lcore.Id.t) => ExplainThisForm.group;
