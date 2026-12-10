let tpat: Haz3lcore.Piece.t;
let exp_arg: Haz3lcore.Piece.t;
let forall_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let forall_exp_form: list(Haz3lcore.Piece.t);
let forall_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let forall:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.group;
