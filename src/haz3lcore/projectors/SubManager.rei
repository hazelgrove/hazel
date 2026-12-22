/* Manages subscriptions (Hazel Sub values, BuiltinsADT) for Hazel apps. */
type context = {inject: Language.DHExp.t => Ui_effect.t(unit)};
/* A live subscription, released by `cleanup`. */
type sub_handle;
/* A KeyEvent value (BuiltinsADT.Event.key) from a DOM keyboard event. */
let key_event_of_js:
  Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.keyboardEvent) => Language.DHExp.t;
let subscribe: (context, Language.DHExp.t) => list(sub_handle);
let cleanup: list(sub_handle) => unit;
