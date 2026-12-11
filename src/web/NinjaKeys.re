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

/* The actions the latest view gave, each handler's own looked up here when
   it runs */
let current: ref(list(ContextualAction.t)) = ref([]);

let of_contextual_action =
    (action: ContextualAction.t)
    : {
        .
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
     val title = action.label;
     val mdIcon = Js.Optdef.option(action.mdIcon);
     val hotkey = Js.Optdef.option(action.hotkey);
     val section = Js.Optdef.option(action.section);
     val handler =
       () => {
         /* the action as the latest view made it, not as it was when the
            palette's data was last set (initialize) */
         let latest =
           switch (
             List.find_opt(
               (a: ContextualAction.t) => a.label == action.label,
               current^,
             )
           ) {
           | Some(a) => a
           | None => action
           };
         switch (latest.update_action) {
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
    : ContextualAction.t =>
  switch (List.assoc_opt(action.label, overrides)) {
  | Some(hotkey) => {
      ...action,
      hotkey,
    }
  | None => action
  };

let last_shown:
  ref(
    option(
      list((string, option(string), option(string), option(string))),
    ),
  ) =
  ref(None);

let initialize =
    (
      ~overrides: list((string, option(string)))=[],
      actions: list(ContextualAction.t),
    ) => {
  let actions = List.map(apply_override(~overrides), actions);
  current := actions;
  /* (^ticket(998)) set the palette's data only when what it shows changes:
     setting it makes ninja-keys flatten its data and unbind and bind every
     hotkey again, and this runs at every page view, each frame of a livelit's
     animation (Gnome Dig: about 2.5 ms a frame) */
  let shown =
    List.map(
      (a: ContextualAction.t) => (a.label, a.hotkey, a.section, a.mdIcon),
      actions,
    );
  if (last_shown^ != Some(shown)) {
    last_shown := Some(shown);
    let opts = actions |> List.map(of_contextual_action) |> Array.of_list;
    Js.Unsafe.set(elem(), "data", Js.array(opts));
  };
};
