let apply_override:
  (~overrides: list((string, option(string))), ContextualAction.t) =>
  ContextualAction.t;
let initialize:
  (
    ~overrides: list((string, option(string)))=?,
    list(ContextualAction.t)
  ) =>
  unit;
let open_with:
  (~overrides: list((string, option(string))), list(ContextualAction.t)) =>
  unit;
