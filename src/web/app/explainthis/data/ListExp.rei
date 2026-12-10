let list_exp: (~n: int) => ExplainThisForm.form;
let cons1_ex: ExplainThisForm.example;
let cons2_ex: ExplainThisForm.example;
let exp_hd: Haz3lcore.Piece.t;
let exp_tl: Haz3lcore.Piece.t;
let cons_exp_coloring_ids:
  (~hd_id: Haz3lcore.Id.t, ~tl_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let cons_exp:
  (~hd_id: Haz3lcore.Id.t, ~tl_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let exp_xs: Haz3lcore.Piece.t;
let exp_ys: Haz3lcore.Piece.t;
let concat_exp_coloring_ids:
  (~xs_id: Haz3lcore.Id.t, ~ys_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let list_concat_exp:
  (~xs_id: Haz3lcore.Id.t, ~ys_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let listlits: (~n: int) => ExplainThisForm.group;
let listcons:
  (~hd_id: Haz3lcore.Id.t, ~tl_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let listconcats:
  (~xs_id: Haz3lcore.Id.t, ~ys_id: Haz3lcore.Id.t) => ExplainThisForm.group;
