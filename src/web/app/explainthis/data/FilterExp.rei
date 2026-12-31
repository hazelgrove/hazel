let filter_exp:
  (
    ~act: Language.FilterAction.t,
    ~act_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let filter_unresolved_exp:
  (~cond_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let filter_action_exps: Language.FilterAction.t => ExplainThisForm.group;
let wildcard_exps: Language.Wildcard.t => ExplainThisForm.group;
