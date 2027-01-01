/* UI history metadata, separate from the program and projector provenance. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type snapshot =
  | EditorFocus
  | TextAreaFocus(string, int, int, string);
type target =
  | Editor
  | Cell
  | Probe(Util.Id.t)
  | StayProbe(Util.Id.t)
  | TextArea(string, int, int, string)
  | TextAreaEdge(string, Util.Direction.t)
  | EditorIfMissing(Util.Id.t)
  | Stay(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element));
/* Focus this projector's element after the next render, in the cell that is
   selected then. */
let schedule: Util.Id.t => unit;
/* Restore dropped focus unless another control has taken it. A probe
   that moves between slots must be looked up again after rendering. */
let schedule_stay: (~probe: Util.Id.t=?, unit) => unit;
/* Whether focus is on this projector, which the given element is part of: on
   anything in it, or on its double in another cell that draws it too. */
let is_on:
  (Util.Id.t, Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)) => bool;
let schedule_editor: unit => unit;
let schedule_cell: unit => unit;
let schedule_textarea: (Util.Id.t, int) => unit;
let schedule_textarea_edge: (Util.Id.t, Util.Direction.t) => unit;
/* Undo can remove a focused projector; return keyboard control to its editor. */
let schedule_editor_if_missing: Uuidm.t => unit;
let capture: unit => option(snapshot);
let scheduled: ref(option(target));
let restore: option(snapshot) => unit;
let execute: unit => bool;
let expect_blur: unit => unit;
let install_press_tracking: unit => unit;
let focus_no_scroll: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => unit;
let remember_textarea: Uuidm.t => unit;
let keep_focus: unit => unit;

let before_textarea_input: Uuidm.t => unit;
let reject_textarea_input: (Util.Id.t, string) => unit;
let after_textarea_input: unit => unit;

let input_focus: ref(option(snapshot));
