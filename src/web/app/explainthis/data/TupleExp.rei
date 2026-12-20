let tuple_exp_explanation: (~n: int) => string;
let tuple_extensions:
  (~x_id: Haz3lcore.Id.t, ~y_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let tuples: (~n: int) => ExplainThisForm.group;
let tuples2:
  (~exp1_id: Haz3lcore.Id.t, ~exp2_id: Haz3lcore.Id.t, ~n: int) =>
  ExplainThisForm.group;
let tuples3:
  (
    ~exp1_id: Haz3lcore.Id.t,
    ~exp2_id: Haz3lcore.Id.t,
    ~exp3_id: Haz3lcore.Id.t,
    ~n: int
  ) =>
  ExplainThisForm.group;
