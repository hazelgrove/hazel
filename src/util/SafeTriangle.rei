/* Hover-menu safe-triangle tracking: keeps a dropdown open while the cursor
   moves diagonally from trigger to menu, with Virtual_dom handler and CSS
   class-toggling wrappers. */

module Config: {
  let debug: ref(bool);
  let padding: ref(float);
  let apex_padding: ref(float);
  let default_direction:
    ref(
      [
        | `Above
        | `Below
        | `Left
        | `Right
      ],
    );
  let show_delay: ref(float);
  let debug_color: ref(string);
  let debug_border_color: ref(string);
};

type direction = [
  | `Above
  | `Below
  | `Left
  | `Right
];

type point = {
  x: float,
  y: float,
};

type rect = {
  top: float,
  left: float,
  bottom: float,
  right: float,
};

let is_in_safe_zone: point => bool;
let activate:
  (~exit_point: point, ~menu_rect: rect, ~menu_direction: direction=?, unit) =>
  unit;
let deactivate: unit => unit;

module Handlers: {
  type instance_state;
  let make_instance:
    (
      ~on_show: unit => unit,
      ~on_hide: unit => unit,
      ~show_delay: float=?,
      ~skip_delay: unit => bool=?,
      unit
    ) =>
    instance_state;
  let trigger_attrs:
    (
      instance_state,
      ~menu_elem_id: string,
      ~direction: direction=?,
      ~on_activate: option(unit => unit)=?,
      unit
    ) =>
    list(Virtual_dom.Vdom.Attr.t);
  let menu_attrs:
    (instance_state, ~menu_elem_id: string) => list(Virtual_dom.Vdom.Attr.t);
};

module CSSDropdown: {
  let trigger_attrs:
    (~on_activate: option(unit => unit)=?, string) =>
    list(Virtual_dom.Vdom.Attr.t);
  let menu_attrs: string => list(Virtual_dom.Vdom.Attr.t);
};
