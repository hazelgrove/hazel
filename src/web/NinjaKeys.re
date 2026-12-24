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

/* Whether an action's key, pressed in this event, runs the action: not if the
   event comes from a probe and the action makes no sense there. */
let accepts =
    (action: ShortcutAction.t, evt: Js.t(Dom_html.keyboardEvent)): bool =>
  !JsUtil.from_probe(evt) || ShortcutAction.works_in_probe(action);

let of_contextual_action =
    (action: ContextualAction.t)
    : {
        .
        "accepts": Js.readonly_prop(Js.t(Dom_html.keyboardEvent) => bool),
        "handler": Js.readonly_prop(unit => unit),
        "id": Js.readonly_prop(string),
        "mdIcon": Js.readonly_prop(Js.optdef(string)),
        "hotkey": Js.readonly_prop(Js.optdef(string)),
        "title": Js.readonly_prop(string),
        "section": Js.readonly_prop(Js.optdef(string)),
      } => {
  [%js
   {
     val id = action.label;
     val title =
       switch (action.description) {
       | Some(description) => action.label ++ ": " ++ description
       | None => action.label
       };
     val mdIcon = Js.Optdef.option(action.mdIcon);
     val hotkey = Js.Optdef.option(action.hotkey);
     val section = Js.Optdef.option(action.section);
     val accepts = accepts(action.id);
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

/* The Shortcuts config slide wins over the
   ShortcutAction registry defaults. An action the config leaves Unbound maps to
   None here, which CLEARS the default rather than falling back to it.

   Overrides are applied on the way in rather than mutated afterwards: this
   function is called from Page.View.view on every cursor change, so any
   post-hoc mutation of `data` would be overwritten on the next keystroke. */
let apply_override =
    (
      ~overrides: list((string, option(string))),
      action: ContextualAction.t,
    )
    : ContextualAction.t => {
  ...action,
  hotkey: ShortcutAction.hotkey(~overrides, action.id),
};

let data =
    (
      ~overrides: list((string, option(string)))=[],
      actions: list(ContextualAction.t),
    )
    : Js.Unsafe.any =>
  actions
  |> List.map(~f=apply_override(~overrides))
  |> List.map(~f=of_contextual_action)
  |> Array.of_list
  |> Js.array
  |> Js.Unsafe.inject;

let initialize = (~overrides=?, actions: list(ContextualAction.t)) =>
  Js.Unsafe.set(elem(), "data", data(~overrides?, actions));
