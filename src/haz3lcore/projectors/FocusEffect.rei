/* UI history metadata, separate from the program and projector provenance. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type snapshot =
  | EditorFocus
  /* A stable page element marked history-focus may have been remounted. */
  | PageFocus(string, list(string))
  | TextAreaFocus(string, int, int, string)
  /* the DOM id of a probe, or of the probe around the focused fold */
  | ProbeFocus(string);
type target =
  | Editor
  | Cell
  | Probe(Util.Id.t)
  | TextArea(string, int, int, string)
  | EditorIfMissing(Util.Id.t)
  | Found(unit => option(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)))
  | Stay(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element));
/* Focus this projector's element after the next render, in the cell that is
   selected then. */
let schedule: Util.Id.t => unit;
/* Keep focus where it is now, even if the render moves that element. */
let schedule_stay: unit => unit;
/* Whether focus is on this projector, which the given element is part of: on
   anything in it, or on its double in another cell that draws it too. */
let is_on:
  (Util.Id.t, Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)) => bool;
let schedule_editor: unit => unit;
let schedule_cell: unit => unit;
let schedule_textarea: (Util.Id.t, int) => unit;
/* Undo can remove a focused projector; return keyboard control to its editor. */
let schedule_editor_if_missing: Uuidm.t => unit;
/* For an element without an id of its own: the function runs on the new DOM. */
let schedule_found:
  (unit => option(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element))) => unit;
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
let after_textarea_input: unit => unit;

let input_focus: ref(option(snapshot));

let page_selection:
  unit => list(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element));
let select_page: list(string) => unit;
