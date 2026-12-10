let typ: Haz3lcore.Piece.t;
let proof_of_exp_coloring_ids:
  (~typ_id: Haz3lcore.Id.t) => list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let proof_of_exp_form: list(Haz3lcore.Piece.t);
let proof_of_exp: (~typ_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let proof_of_exps: (~typ_id: Haz3lcore.Id.t) => ExplainThisForm.group;
