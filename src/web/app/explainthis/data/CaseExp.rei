let case_example_wild_simple: ExplainThisForm.example;
let case_example_wild_tuple: ExplainThisForm.example;
let case_example_int: ExplainThisForm.example;
let case_example_bool: ExplainThisForm.example;
let exp_scrut: Haz3lcore.Piece.t;
let case_exp_coloring_ids:
  (~scrut_id: Haz3lcore.Id.t) => list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let case_exp_case: Haz3lcore.Piece.t;
let case_exp: (~scrut_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let case: (~scrut_id: Haz3lcore.Id.t) => ExplainThisForm.group;
