/* Virtual_dom shorthands and small widgets shared across the UI. */

module Node = Virtual_dom.Vdom.Node;
module Attr = Virtual_dom.Vdom.Attr;
/* Reapply a controlled boolean even when the model has not changed. */
let bool_property: (string, bool) => Attr.t;
/* Preserve the current focus through mousedown. */
let keep_focus: Attr.t;
/* Hints for extensions on the editor and Hazel's textareas. */
let writing_assistant_opt_out: Attr.t;
let clss: list(string) => Attr.t;
let div_c: (string, ~key: string=?, list(Node.t)) => Node.t;
let span_c: (string, ~key: string=?, list(Node.t)) => Node.t;
let div_empty: Node.t;
let unless:
  (bool, Virtual_dom.Vdom.Effect.t(unit)) => Virtual_dom.Vdom.Effect.t(unit);
let range:
  (~attrs: list(Attr.t)=?, ~min: string=?, ~max: string=?, string) => Node.t;
module TextArea: {
  type t = Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.textAreaElement);
  let get: string => Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.textAreaElement);
  let caret_at_start: t => bool;
  let caret_at_end: t => bool;
  let is_last_pos: string => bool;
  let is_first_pos: string => bool;
  let set_caret_to_start: t => unit;
  let set_caret_to_end: t => unit;
};
module EmptyHole: {
  let path_convex: list(SvgUtil.Path.cmd);
  let path_concave: list(SvgUtil.Path.cmd);
};
let empty_hole_svg: (~attrs: list(Attr.t)=?, unit) => Node.t;
