let funaps:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let conaps:
  (~name: string, ~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let deferredaps:
  (
    ~x_id: Haz3lcore.Id.t,
    ~supplied_id: option(Haz3lcore.Id.t),
    ~deferred_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let livelitaps:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) => ExplainThisForm.group;
