let typfunapp_exp_ex: ExplainThisForm.example;
let exp_tfun: Haz3lcore.Piece.t;
let typ: Haz3lcore.Piece.t;
let typfunapp_exp_coloring_ids:
  (~f_id: Haz3lcore.Id.t, ~typ_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let typfunapp_exp_form: list(Haz3lcore.Piece.t);
let typfunapp_exp:
  (~f_id: Haz3lcore.Id.t, ~typ_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let typfunaps:
  (~f_id: Haz3lcore.Id.t, ~typ_id: Haz3lcore.Id.t) => ExplainThisForm.group;
