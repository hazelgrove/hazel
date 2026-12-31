let open_command_palette: unit => unit;
let initialize:
  (
    ~overrides: list((string, option(string)))=?,
    list(ContextualAction.t)
  ) =>
  unit;
