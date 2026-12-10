let e: Haz3lcore.Piece.t;
let proof_of_typ_coloring_ids:
  (~body_id: Haz3lcore.Id.t) => list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let proof_of_typ_form: list(Haz3lcore.Piece.t);
let proof_of_typ: (~body_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let proof_of: (~body_id: Haz3lcore.Id.t) => ExplainThisForm.group;
