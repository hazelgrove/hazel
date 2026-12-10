type target =
  | Editor
  | Cell
  | Probe(Util.Id.t);
let schedule: Util.Id.t => unit;
let schedule_editor: unit => unit;
let schedule_cell: unit => unit;
let execute: unit => bool;
let expect_blur: unit => unit;
let install_press_tracking: unit => unit;
let focus_no_scroll: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => unit;
let keep_focus: unit => unit;
