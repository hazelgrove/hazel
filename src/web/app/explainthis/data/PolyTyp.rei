let tpat: Haz3lcore.Piece.t;
let typ_arg: Haz3lcore.Piece.t;
let poly_typ_coloring_ids:
  (~tpat_id: Haz3lcore.Id.t, ~tbody_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let poly_typ_form: list(Haz3lcore.Piece.t);
let poly_typ:
  (~tpat_id: Haz3lcore.Id.t, ~tbody_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let poly:
  (~tpat_id: Haz3lcore.Id.t, ~tbody_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
