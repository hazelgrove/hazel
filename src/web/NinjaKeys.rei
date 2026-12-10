let elem: unit => Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element);
let open_command_palette: unit => unit;
let of_contextual_action:
  ContextualAction.t =>
  Js_of_ocaml.Js.t({
    .
    handler: Js_of_ocaml.Js.readonly_prop(unit => unit),
    hotkey: Js_of_ocaml.Js.readonly_prop(Js_of_ocaml.Js.optdef(string)),
    id: Js_of_ocaml.Js.readonly_prop(string),
    mdIcon: Js_of_ocaml.Js.readonly_prop(Js_of_ocaml.Js.optdef(string)),
    section: Js_of_ocaml.Js.readonly_prop(Js_of_ocaml.Js.optdef(string)),
    title: Js_of_ocaml.Js.readonly_prop(string),
  });
let apply_override:
  (~overrides: list((string, option(string))), ContextualAction.t) =>
  ContextualAction.t;
let initialize:
  (
    ~overrides: list((string, option(string)))=?,
    list(ContextualAction.t)
  ) =>
  unit;
