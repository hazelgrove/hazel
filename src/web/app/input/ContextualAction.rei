type t = {
  id: option(ShortcutAction.t),
  update_action: option(Virtual_dom.Vdom.Effect.t(unit)),
  hotkey: option(string),
  label: string,
  mdIcon: option(string),
  section: option(string),
};
let of_shortcut:
  (~action: Virtual_dom.Vdom.Effect.t(unit)=?, ShortcutAction.t) => t;
let of_dynamic:
  (
    ~action: Virtual_dom.Vdom.Effect.t(unit),
    ~section: ShortcutAction.section,
    ~mdIcon: string,
    string
  ) =>
  t;
