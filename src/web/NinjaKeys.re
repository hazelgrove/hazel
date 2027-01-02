open Js_of_ocaml;
open Util;

/*
 Configuration of the command palette using the https://github.com/ssleptsov/ninja-keys web component.
 */

let elem = () => JsUtil.get_elem_by_id("ninja-keys");

let open_command_palette = (): unit => {
  Js.Unsafe.meth_call(
    elem(),
    "open",
    [||] // Can't use ##.open because open is a reserved keyword
  );
};

let of_contextual_action =
    (~overrides, action: ContextualAction.t)
    : {
        .
        "handler": Js.readonly_prop(unit => unit),
        "id": Js.readonly_prop(string),
        "mdIcon": Js.readonly_prop(Js.optdef(string)),
        "hotkey": Js.readonly_prop(Js.optdef(string)),
        "title": Js.readonly_prop(string),
        "section": Js.readonly_prop(Js.optdef(string)),
      } => {
  let binding = ShortcutAction.hotkey(~overrides, action.id);
  [%js
   {
     val id = action.label;
     val title = action.label;
     val mdIcon = Js.Optdef.option(action.mdIcon);
     val hotkey = Js.Optdef.option(binding);
     val section = Js.Optdef.option(action.section);
     val handler =
       () => {
         switch (action.update_action) {
         | Some(effect) =>
           Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn(effect)
         | None => print_endline("Could not find action for " ++ action.label)
         };
       }
   }
  ];
};

/* The page refreshes the palette on every cursor change. Resolve
   shortcuts on the way in so the next keystroke keeps the override. */
let initialize =
    (
      ~overrides: list((string, option(string)))=[],
      actions: list(ContextualAction.t),
    ) => {
  let opts =
    actions |> List.map(~f=of_contextual_action(~overrides)) |> Array.of_list;
  Js.Unsafe.set(elem(), "data", Js.array(opts));
};
