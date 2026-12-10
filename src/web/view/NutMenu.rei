type setting_item = {
  name: string,
  active: bool,
  setting: Settings.Update.t,
  tooltip: option(string),
};
let item_group: (string, list(Util.WebUtil.Node.t)) => Util.WebUtil.Node.t;
let item_class: string;
let dismissed_class: string;
let dismiss: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.mouseEvent) => unit;
let submenu:
  (~tooltip: string, ~icon: Util.WebUtil.Node.t, list(Util.WebUtil.Node.t)) =>
  Virtual_dom.Vdom.Node.t;
type choice = {
  c_label: string,
  c_tooltip: string,
  c_active: bool,
  c_set: Virtual_dom.Vdom.Effect.t(unit),
};
type row =
  | Toggle(setting_item)
  | Choice(string, string, list(choice))
  | Action(string, string, Virtual_dom.Vdom.Effect.t(unit));
type section = {
  s_name: string,
  s_rows: list(row),
};
let toggle: (string, bool, Settings.Update.t, string) => row;
let semantics: (~globals: Globals.t) => section;
let value_display: (~globals: Globals.t) => section;
let stepper: (~globals: Globals.t) => section;
let code_display: (~globals: Globals.t) => section;
let editing: (~globals: Globals.t) => section;
let developer: (~globals: Globals.t) => section;
