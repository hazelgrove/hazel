let if_basic1_exp_ex: ExplainThisForm.example;
let if_basic2_exp_ex: ExplainThisForm.example;
let exp_cond: Haz3lcore.Piece.t;
let exp_then: Haz3lcore.Piece.t;
let exp_else: Haz3lcore.Piece.t;
let if_exp_coloring_ids:
  (
    ~cond_id: Haz3lcore.Id.t,
    ~then_id: Haz3lcore.Id.t,
    ~else_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let if_exp_form: list(Haz3lcore.Piece.t);
let if_exp:
  (
    ~cond_id: Haz3lcore.Id.t,
    ~then_id: Haz3lcore.Id.t,
    ~else_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let ifs:
  (
    ~cond_id: Haz3lcore.Id.t,
    ~then_id: Haz3lcore.Id.t,
    ~else_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
