let close_effect: ref(option(unit => MenuListener.Effect.t(unit)));
let on_key: ref(option(string => option(MenuListener.Effect.t(unit))));
let is_active: ref(bool);
let opened_at: ref(float);
let listener_attached: ref(bool);
let execute_close: unit => unit;
let scroll_selected_into_view: unit => unit;
let setup: unit => unit;
let sync:
  (
    ~menu_open: bool,
    ~on_close: unit => MenuListener.Effect.t(unit),
    ~handle_key: string => option(MenuListener.Effect.t(unit))=?,
    unit
  ) =>
  unit;
