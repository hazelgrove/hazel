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

let accepts =
    (action: ShortcutAction.t, evt: Js.t(Dom_html.keyboardEvent)): bool =>
  (!JsUtil.from_probe(evt) || ShortcutAction.works_in_probe(action))
  && (
    !(JsUtil.from_text_projector(evt) || JsUtil.from_dropdown(evt))
    || ShortcutAction.works_in_field(action)
  );

let of_contextual_action =
    (~redo_alias, action: ContextualAction.t)
    : {
        .
        "accepts": Js.readonly_prop(Js.t(Dom_html.keyboardEvent) => bool),
        "handler": Js.readonly_prop(unit => unit),
        "id": Js.readonly_prop(string),
        "mdIcon": Js.readonly_prop(Js.optdef(string)),
        "alias": Js.readonly_prop(Js.optdef(string)),
        "hotkey": Js.readonly_prop(Js.optdef(Js.t(Js.js_string))),
        "title": Js.readonly_prop(string),
        "section": Js.readonly_prop(Js.optdef(string)),
      } => {
  [%js
   {
     val id = action.label;
     val title = action.label;
     val mdIcon = Js.Optdef.option(action.mdIcon);
     val alias =
       Js.Optdef.option(
         Poly.equal(action.id, ShortcutAction.Redo) ? redo_alias : None,
       );
     val hotkey = Js.Optdef.option(Option.map(action.hotkey, ~f=Js.string));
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

/* The recorder uses physical keys for Option on a Mac. Literal + and *
   have to bypass the hotkeys-js pattern parser on every platform. */
let direct_chord = (evt: Js.t(Dom_html.keyboardEvent)) => {
  let key = Key.mk(KeyDown, evt);
  let name =
    switch (key.sys, key.alt, key.key) {
    | (Mac, Down, D(k)) => Key.option_name(~code=key.code, k)
    | (_, _, D(("+" | "*") as name)) => Some(name)
    | (_, _, D(_) | U(_)) => None
    };
  name
  |> Option.map(~f=name => {
       ShortcutAction.S.(Js.string(string_of_chord(mods_of(key), name)))
     })
  |> Js.Optdef.option;
};

let data =
    (
      ~overrides: list((string, option(string)))=[],
      actions: list(ContextualAction.t),
    )
    : Js.Unsafe.any => {
  /* Ctrl+Y is an alias only while Redo still has its PC default and
     the user has not given Ctrl+Y to another command. */

  let redo_alias =
    ! Util.Os.is_mac^
    && Option.equal(
         String.equal,
         ShortcutAction.hotkey(~overrides, Redo),
         ShortcutAction.default_hotkey(Redo),
       )
    && !
         List.exists(ShortcutAction.all, ~f=a =>
           Option.exists(
             ShortcutAction.hotkey(~overrides, a),
             ~f=String.Caseless.equal("ctrl+y"),
           )
         )
      ? Some("ctrl+y") : None;
  let items =
    actions
    |> List.map(~f=apply_override(~overrides))
    |> List.map(~f=of_contextual_action(~redo_alias))
    |> Array.of_list
    |> Js.array;
  Js.Unsafe.set(items, "mac", Js.bool(Util.Os.is_mac^));
  Js.Unsafe.set(items, "directChord", Js.wrap_callback(direct_chord));
  Js.Unsafe.inject(items);
};

let initialize = (~overrides=?, actions: list(ContextualAction.t)) =>
  Js.Unsafe.set(elem(), "data", data(~overrides?, actions));
