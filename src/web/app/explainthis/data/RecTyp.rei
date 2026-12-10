let tpat: Haz3lcore.Piece.t;
let typ_arg: Haz3lcore.Piece.t;
let rec_typ_coloring_ids:
  (~tpat_id: Haz3lcore.Id.t, ~tbody_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let peano_ex: ExplainThisForm.example;
let rec_typ_form: list(Haz3lcore.Piece.t);
let rec_typ:
  (~tpat_id: Haz3lcore.Id.t, ~tbody_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let rec_:
  (~tpat_id: Haz3lcore.Id.t, ~tbody_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
