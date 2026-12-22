let open_command_palette: unit => unit;
/* The action with the key that runs it, given the Shortcuts slide's table */
let apply_override:
  (~overrides: list((string, option(string))), ContextualAction.t) =>
  ContextualAction.t;
let initialize:
  (
    ~overrides: list((string, option(string)))=?,
    list(ContextualAction.t)
  ) =>
  unit;
