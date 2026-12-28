type t = {
  id: ShortcutAction.t,
  update_action: option(Virtual_dom.Vdom.Effect.t(unit)),
  label: string,
  mdIcon: option(string),
  section: option(string),
};
let of_shortcut:
  (~action: Virtual_dom.Vdom.Effect.t(unit)=?, ShortcutAction.t) => t;
