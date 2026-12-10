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
type active_state = {
  menu_rect: rect,
  triangle: (point, point, point),
};
let point_in_triangle: (point, point, point, point) => bool;
let compute_triangle:
  (~exit_point: point, ~menu_rect: rect, ~direction: direction) =>
  (point, point, point);
module Debug: {
  let overlay_id: string;
  let remove_overlay: unit => unit;
  let create_svg_element:
    string => Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element);
  let show_overlay: ((point, point, point), rect) => unit;
};
let current: ref(option(active_state));
let is_in_safe_zone: point => bool;
let activate:
  (~exit_point: point, ~menu_rect: rect, ~menu_direction: direction=?, unit) =>
  unit;
let deactivate: unit => unit;
let point_of_mouse_event:
  Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.mouseEvent) => point;
let rect_of_element: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => rect;
module Handlers: {
  type instance_state = {
    mutable is_over_trigger: bool,
    mutable is_over_menu: bool,
    mutable check_timeout: option(Js_of_ocaml.Dom_html.timeout_id),
    mutable show_timeout: option(Js_of_ocaml.Dom_html.timeout_id),
    on_show: unit => unit,
    on_hide: unit => unit,
    show_delay: float,
    skip_delay: unit => bool,
  };
  let make_instance:
    (
      ~on_show: unit => unit,
      ~on_hide: unit => unit,
      ~show_delay: float=?,
      ~skip_delay: unit => bool=?,
      unit
    ) =>
    instance_state;
  let clear_timeout: instance_state => unit;
  let clear_show_timeout: instance_state => unit;
  let schedule_hide_check:
    (
      instance_state,
      ~menu_elem: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element),
      ~direction: direction,
      point
    ) =>
    unit;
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
  let active_class: string;
  let active_id: ref(option(string));
  let instances: Core.Hashtbl.t(string, Handlers.instance_state);
  let set_class: (string, bool) => unit;
  let get_instance: string => Handlers.instance_state;
  let trigger_attrs:
    (~on_activate: option(unit => unit)=?, string) =>
    list(Virtual_dom.Vdom.Attr.t);
  let menu_attrs: string => list(Virtual_dom.Vdom.Attr.t);
};
