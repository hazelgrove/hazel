let poly_id_ex: ExplainThisForm.example;
let tp: Haz3lcore.Piece.t;
let e: Haz3lcore.Piece.t;
let typfun_var_coloring_ids:
  (~tpat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let typfun_var_form: list(Haz3lcore.Piece.t);
let typfun_var_expandable: Haz3lcore.Piece.piece;
let typfun_var:
  (~tpat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let type_functions_basic:
  (~tpat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.group;
