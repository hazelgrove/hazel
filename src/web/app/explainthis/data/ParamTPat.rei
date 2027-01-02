/* `T(a, b)`, a parameterized alias head in `type T(a, b) = …`. */
let param_tpats:
  (~head_id: Haz3lcore.Id.t, ~param_ids: list(Haz3lcore.Id.t)) =>
  ExplainThisForm.group;
