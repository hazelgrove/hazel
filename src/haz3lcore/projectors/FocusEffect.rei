type target =
  | Editor
  | Cell
  | Probe(Util.Id.t);
let scheduled: ref(option(target));
let schedule: Util.Id.t => unit;
let schedule_editor: unit => unit;
let schedule_cell: unit => unit;
let execute: unit => bool;
let kept: ref(option(string));
let blur_expected: ref(bool);
let pressed_elsewhere: ref(bool);
let expect_blur: unit => unit;
let install_press_tracking: unit => unit;
let focus_no_scroll: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => unit;
let keep_focus: unit => unit;
