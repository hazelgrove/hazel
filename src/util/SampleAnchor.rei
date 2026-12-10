let default_selector: string;
let selector_for:
  (~scope: option(string), ~sample_id: option(int)) => string;
type anchor = {
  primary: string,
  fallback: string,
  top: float,
  left: float,
  right: float,
};
let pending: ref(option(anchor));
let find: string => option(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element));
let find_anchor:
  anchor => option(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element));
let rect_of:
  Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => (float, float, float);
let capture: (~scope: string=?, ~sample_id: int=?, unit) => unit;
let scroll_horizontally:
  Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => unit;
let consume: unit => unit;
