let open_command_palette: unit => unit;
/* The action with the key that runs it, given the Shortcuts slide's table */
let apply_override:
  (~overrides: list((string, option(string))), ContextualAction.t) =>
  ContextualAction.t;
/* The palette's items for these actions, as ninja-keys takes them */
let data:
  (
    ~overrides: list((string, option(string)))=?,
    list(ContextualAction.t)
  ) =>
  Js_of_ocaml.Js.Unsafe.any;
/* Gives the page's palette its items */
let initialize:
  (
    ~overrides: list((string, option(string)))=?,
    list(ContextualAction.t)
  ) =>
  unit;
