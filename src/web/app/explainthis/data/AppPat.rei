let curried_args_phrase: list(Haz3lcore.Id.t) => string;
let curried_funaps:
  (~x_id: Haz3lcore.Id.t, ~arg_ids: list(Haz3lcore.Id.t)) =>
  ExplainThisForm.group;
let conaps:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let funaps:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) => ExplainThisForm.group;
