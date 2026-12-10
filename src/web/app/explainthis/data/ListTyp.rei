let typ_elem: Haz3lcore.Piece.t;
let list_typ_coloring_ids:
  (~elem_id: Haz3lcore.Id.t) => list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let list_typ_form: list(Haz3lcore.Piece.t);
let list_typ: (~elem_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let list: (~elem_id: Haz3lcore.Id.t) => ExplainThisForm.group;
