let tpat: Haz3lcore.Piece.t;
let typ_def: Haz3lcore.Piece.t;
let tyalias_base_exp_coloring_ids:
  (~tpat_id: Haz3lcore.Id.t, ~def_id: Haz3lcore.Id.t) =>
  list((Util.Id.t, Haz3lcore.Id.t));
let tyalias_exp:
  (~tpat_id: Haz3lcore.Id.t, ~def_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let tyalias_exps:
  (~tpat_id: Haz3lcore.Id.t, ~def_id: Haz3lcore.Id.t) => ExplainThisForm.group;
