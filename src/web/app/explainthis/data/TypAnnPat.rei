let p: Haz3lcore.Piece.t;
let typ: Haz3lcore.Piece.t;
let typann_pat_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~typ_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let typann_pat_form: list(Haz3lcore.Piece.t);
let typann_pat:
  (~pat_id: Haz3lcore.Id.t, ~typ_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let typann:
  (~pat_id: Haz3lcore.Id.t, ~typ_id: Haz3lcore.Id.t) => ExplainThisForm.group;
