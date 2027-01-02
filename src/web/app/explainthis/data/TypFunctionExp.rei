/* `typfun a, b -> body`, one (name, id) per binder. */
let typ_funs:
  (~binders: list((string, Haz3lcore.Id.t)), ~body_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
