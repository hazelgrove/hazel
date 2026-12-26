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

/* Both palettes hand these fields to the web component. An OCaml
   string or closure is opaque to JavaScript under wasm_of_ocaml. */
type item = {
  .
  "handler": Js.readonly_prop(Js.callback(unit => unit)),
  "id": Js.readonly_prop(Js.t(Js.js_string)),
  "title": Js.readonly_prop(Js.t(Js.js_string)),
  "mdIcon": Js.readonly_prop(Js.optdef(Js.t(Js.js_string))),
  "hotkey": Js.readonly_prop(Js.optdef(Js.t(Js.js_string))),
  "section": Js.readonly_prop(Js.optdef(Js.t(Js.js_string))),
  "keywords": Js.readonly_prop(Js.optdef(Js.t(Js.js_string))),
};

let item =
    (~id, ~title, ~section=?, ~mdIcon=?, ~hotkey=?, ~keywords=?, run): item => {
  let text = s => Js.Optdef.option(Option.map(s, ~f=Js.string));
  [%js
   {
     val id = Js.string(id);
     val title = Js.string(title);
     val mdIcon = text(mdIcon);
     val hotkey = text(hotkey);
     val section = text(section);
     val keywords = text(keywords);
     val handler = Js.wrap_callback(_ => run())
   }
  ];
};

let of_contextual_action = (action: ContextualAction.t) =>
  item(
    ~id=action.label,
    ~title=action.label,
    ~mdIcon=?action.mdIcon,
    ~hotkey=?action.hotkey,
    ~section=?action.section,
    () =>
    switch (action.update_action) {
    | Some(effect) =>
      Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn(effect)
    | None => print_endline("Could not find action for " ++ action.label)
    }
  );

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
    : ContextualAction.t =>
  switch (List.Assoc.find(overrides, action.label, ~equal=String.equal)) {
  | Some(hotkey) => {
      ...action,
      hotkey,
    }
  | None => action
  };

let initialize =
    (
      ~overrides: list((string, option(string)))=[],
      actions: list(ContextualAction.t),
    ) => {
  let opts =
    actions
    |> List.map(~f=apply_override(~overrides))
    |> List.map(~f=of_contextual_action)
    |> Array.of_list;
  Js.Unsafe.set(elem(), "data", Js.array(opts));
};
