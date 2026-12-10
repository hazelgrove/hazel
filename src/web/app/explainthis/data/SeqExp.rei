let seq_basic_exp_ex: ExplainThisForm.example;
let seq_test_exp_ex: ExplainThisForm.example;
let exp1: Haz3lcore.Piece.t;
let exp2: Haz3lcore.Piece.t;
let seq_exp_coloring_ids:
  (~exp1_id: Haz3lcore.Id.t, ~exp2_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let seq_exp_form: list(Haz3lcore.Piece.t);
let seq_exp:
  (~exp1_id: Haz3lcore.Id.t, ~exp2_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let seqs:
  (~exp1_id: Haz3lcore.Id.t, ~exp2_id: Haz3lcore.Id.t) => ExplainThisForm.group;
