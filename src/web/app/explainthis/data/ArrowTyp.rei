let arrow_typ_explanation:
  (~arg_id: Haz3lcore.Id.t, ~result_id: Haz3lcore.Id.t) => string;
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
