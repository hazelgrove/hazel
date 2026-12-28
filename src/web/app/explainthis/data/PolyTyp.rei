/* `poly a, b -> body`, one (name, id) per binder. */
let poly:
  (~binders: list((string, Haz3lcore.Id.t)), ~tbody_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
