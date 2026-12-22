let bind_basic_exp_ex: ExplainThisForm.example;
let exp_c: Haz3lcore.Base.piece;
let exp_body: Haz3lcore.Base.piece;
let pat_p: Haz3lcore.Base.piece;
let bind_exp_coloring_ids:
  (~pat_id: Uuidm.t, ~cmd_id: Uuidm.t) => list((Uuidm.t, Uuidm.t));
let bind_exp_form: list(Haz3lcore.Base.piece);
let bind_exp: (~pat_id: Uuidm.t, ~cmd_id: Uuidm.t) => ExplainThisForm.form;
let binds: (~pat_id: Uuidm.t, ~cmd_id: Uuidm.t) => ExplainThisForm.group;
