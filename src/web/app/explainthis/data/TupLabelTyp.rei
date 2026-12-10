let labeled_example_1: ExplainThisForm.example;
let unlabeled_example: ExplainThisForm.example;
let labeled_example_2: ExplainThisForm.example;
let lab: Haz3lcore.Piece.t;
let p: Haz3lcore.Piece.t;
let labeled_typs_coloring_ids:
  (~label_id: Haz3lcore.Id.t, ~typ_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let labeled_typ_form: list(Haz3lcore.Piece.t);
let labeled_typ:
  (~label_id: Haz3lcore.Id.t, ~typ_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let labeled_typs:
  (~label_id: Haz3lcore.Id.t, ~typ_id: Haz3lcore.Id.t) => ExplainThisForm.group;
