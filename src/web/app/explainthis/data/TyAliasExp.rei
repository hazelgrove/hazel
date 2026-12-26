let tyalias_exps:
  (~tpat_id: Haz3lcore.Id.t, ~def_id: Haz3lcore.Id.t) => ExplainThisForm.group;
/* `type T(a, b) = def`, a parameterized alias. */
let param_tyalias_exps:
  (
    ~head_id: Haz3lcore.Id.t,
    ~param_ids: list(Haz3lcore.Id.t),
    ~def_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
