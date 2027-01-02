let open_command_palette: unit => unit;
/* Whether an action's key, pressed in this event, runs the action: not if the
   event comes from a probe, a projector's text or a dropdown and the action
   makes no sense there. */
let accepts:
  (ShortcutAction.t, Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.keyboardEvent)) =>
  bool;
/* The action with the key that runs it, given the Shortcuts slide's table */
let apply_override:
  (~overrides: list((string, option(string))), ContextualAction.t) =>
  ContextualAction.t;
/* Whether a chord belongs to one of the actions on this cursor. */
let has_shortcut:
  (
    ~overrides: list((string, option(string))),
    list(ContextualAction.t),
    string
  ) =>
  bool;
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
