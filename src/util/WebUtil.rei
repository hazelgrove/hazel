/* Virtual_dom shorthands and small widgets shared across the UI. */

module Node = Virtual_dom.Vdom.Node;
module Attr = Virtual_dom.Vdom.Attr;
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
  [@deriving (show({with_path: false}), sexp, yojson)]
  type pos = {
    row: int,
    col: int,
  };
  [@deriving (show({with_path: false}), sexp, yojson)]
  type rel =
    | First
    | Middle
    | Last;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type rel_pos = {
    rows: rel,
    cols: rel,
  };
  let get: string => Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.textAreaElement);
  let content: t => string;
  let lines: t => list(string);
  let caret_pos: t => pos;
  let rel: (int, int) => rel;
  let caret_rel_pos: t => rel_pos;
  let caret_at_start: t => bool;
  let caret_at_end: t => bool;
  let is_last_pos: string => bool;
  let is_first_pos: string => bool;
  let set_caret_to_start: t => unit;
  let set_caret_to_end: t => unit;
};
module EmptyHole: {
  let s_y: float;
  let s_x: float;
  let tip_width: float;
  let tr_bl_north: list(SvgUtil.Path.cmd);
  let tl_br_north: list(SvgUtil.Path.cmd);
  let tr_bl_south: list(SvgUtil.Path.cmd);
  let tl_br_south: list(SvgUtil.Path.cmd);
  let bl_tr_north: list(SvgUtil.Path.cmd);
  let bl_tr_south: list(SvgUtil.Path.cmd);
  let br_tl_north: list(SvgUtil.Path.cmd);
  let br_tl_south: list(SvgUtil.Path.cmd);
  let left_tip_path_convex: list(SvgUtil.Path.cmd);
  let right_tip_path_convex: list(SvgUtil.Path.cmd);
  let left_tip_path_concave: list(SvgUtil.Path.cmd);
  let right_tip_path_concave: list(SvgUtil.Path.cmd);
  let path:
    (list(SvgUtil.Path.cmd), list(SvgUtil.Path.cmd)) =>
    list(SvgUtil.Path.cmd);
  let path_convex: list(SvgUtil.Path.cmd);
  let path_concave: list(SvgUtil.Path.cmd);
};
let empty_hole_svg: (~attrs: list(Attr.t)=?, unit) => Node.t;
