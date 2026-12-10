let p: Haz3lcore.Piece.t;
let exp_thm: Haz3lcore.Piece.t;
let exp_body: Haz3lcore.Piece.t;
let theorem_exp_coloring_ids:
  (
    ~body_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~thm_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let theorem_exp_form: list(Haz3lcore.Piece.t);
let theorem_exp:
  (
    ~pat_id: Haz3lcore.Id.t,
    ~thm_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let tests:
  (
    ~pat_id: Haz3lcore.Id.t,
    ~thm_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
