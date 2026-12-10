module Effect = Bonsai.Effect;
module type Config = {
  let menu_class: string;
  let supports_keys: bool;
  let scroll_into_view: bool;
  let close_on_scroll: bool;
};
let has_ancestor_with_class:
  (Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element), string) => bool;
module Make:
  (Config) =>
   {
    let close_effect: ref(option(unit => Effect.t(unit)));
    let on_key: ref(option(string => option(Effect.t(unit))));
    let is_active: ref(bool);
    let opened_at: ref(float);
    let listener_attached: ref(bool);
    let execute_close: unit => unit;
    let scroll_selected_into_view: unit => unit;
    let setup: unit => unit;
    let sync:
      (
        ~menu_open: bool,
        ~on_close: unit => Effect.t(unit),
        ~handle_key: string => option(Effect.t(unit))=?,
        unit
      ) =>
      unit;
  };
