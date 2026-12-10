let typ_arg: Haz3lcore.Piece.t;
let arrow_typ_coloring_ids:
  (~arg_id: Haz3lcore.Id.t, ~result_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let arrow_typ_id: ExplainThisForm.form_id;
let arrow_typ_form: list(Haz3lcore.Piece.t);
let arrow_typ_explanation:
  (~arg_id: Haz3lcore.Id.t, ~result_id: Haz3lcore.Id.t) => string;
let arrow_typ:
  (~arg_id: Haz3lcore.Id.t, ~result_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let typ_arg1: Haz3lcore.Piece.t;
let typ_arg2: Haz3lcore.Piece.t;
let typ_out: Haz3lcore.Piece.t;
let arrow3_typ_coloring_ids:
  (
    ~arg1_id: Haz3lcore.Id.t,
    ~arg2_id: Haz3lcore.Id.t,
    ~result_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let arrow3_typ_id: ExplainThisForm.form_id;
let arrow3_typ_arrow2: Haz3lcore.Piece.t;
let arrow3_typ_form: list(Haz3lcore.Piece.t);
let arrow3_typ:
  (
    ~arg1_id: Haz3lcore.Id.t,
    ~arg2_id: Haz3lcore.Id.t,
    ~result_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let arrow:
  (~arg_id: Haz3lcore.Id.t, ~result_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let arrow3:
  (
    ~arg1_id: Haz3lcore.Id.t,
    ~arg2_id: Haz3lcore.Id.t,
    ~result_id: Haz3lcore.Id.t,
    ~arg_id: Haz3lcore.Id.t,
    ~arrow_result_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
