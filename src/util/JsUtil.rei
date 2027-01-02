/* Wrappers over browser APIs: element lookup, focus, scrolling, the
   clipboard, file download and upload, local storage, the URL, and timing.
   Everything here is effectful. Most of it needs a DOM; the timestamps also
   work in the worker. */

/** Raises if no element has that id; see `get_elem_by_id_opt`. */
let get_elem_by_id: string => Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element);
let get_elem_by_id_opt:
  string => option(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element));
/** A projector's element, by its id, in the selected cell: two cells may draw
    the same projector. What a click selects counts from the next render. */
let get_elem_in_selected_cell:
  string => option(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element));
let get_child_with_class:
  (Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element), string) =>
  option(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element));
/** Wall-clock time, in milliseconds since the Unix epoch. */
let timestamp: unit => float;
/** `performance.now()`: milliseconds since page load, sub-millisecond and
    monotonic. For measuring durations, not for dates. */
let precise_timestamp: unit => float;
/** Formats a `timestamp` in the browser's locale. */
let print_timestamp: float => string;
let download_string_file:
  (~filename: string, ~content_type: string, ~contents: string) => unit;
let download_json: (string, Yojson.Safe.t) => unit;
let read_file:
  (Js_of_ocaml.Js.t(#Js_of_ocaml.File.blob), option(string) => unit) => unit;
let reset_file_input: string => unit;
let confirm: string => bool;
let focus_page: unit => unit;
let install_text_selection_guards: unit => unit;
let active_cell_id: string;
/** Whether an active cell was found to focus. */
let focus_active_cell: unit => bool;
let focus_active_editor: unit => unit;
let copy_text: string => unit;
let show_copy_toast: unit => unit;
let write_clipboard: string => Ui_effect.t(unit);
let read_clipboard: unit => Ui_effect.t(string);
let find_ancestor_with_class:
  (Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element), string) =>
  option(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element));
let adjust_scroll:
  (Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element), float) => unit;
/** The computed `overflow-<axis>` of an element, axis "X" or "Y". */
let computed_overflow:
  (Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element), string) => string;
module CodeScroll: {
  let class_name: string;
  let containing:
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) =>
    option(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element));
  let visible_x:
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => (float, float);
  let scroll_by:
    (Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element), float) => unit;
};
type reveal =
  | Minimal
  | WithMargin;
/** Scroll just enough to show the element. WithMargin reserves up to
    10% at each end. If the element cannot fit, show its start. */
let reveal_delta:
  (reveal, ~viewport: (float, float), ~element: (float, float)) => float;
let caret_in_view: unit => bool;
let connected: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => bool;
let scroll_cursor_into_view_if_needed:
  (~row_height: float, reveal, unit) => unit;
let by_class:
  (Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element), string) =>
  Js_of_ocaml.Js.t(Js_of_ocaml.Dom.nodeList(Js_of_ocaml.Dom_html.element));
let main_scroll_top: unit => float;
let set_main_scroll_top: float => unit;
/** `when_browser_ready(boot)` hands `boot` to the browser check in
    index.html (`window.__hazelWhenReady`), which runs it at once on a
    supported browser or once its warning was dismissed, and otherwise when
    the user clicks "Try Hazel anyway". Without that gate (e.g. a page that
    lacks the check), runs `boot` at once. */
let when_browser_ready: (unit => unit) => unit;
module Fragment: {
  let get_current: unit => option(string);
};
let setPointerCapture:
  (Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element), int) => unit;
let releasePointerCapture:
  (Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element), int) => unit;
let hasPointerCapture:
  (Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element), int) => bool;
let set_css_custom_property: (string, string) => unit;
/** Scrolls #main by `dy` px, carrying the sub-pixel remainder. */
let scroll_main_by: float => unit;
let sync_at_bottom_class:
  Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.event) => unit;
/** `delay(ms, f)` runs `f` after `ms` milliseconds. */
let delay: (float, unit => unit) => unit;
/** Watch the sample bar's size for scroll compensation and breadcrumbs. */
let setup_focus_bar_scroll_compensation: unit => unit;
/** Available width at the last layout, including when the bar has no height. */
let focus_bar_width: unit => int;
let set_local_storage: (string, string) => unit;
let get_local_storage: string => option(string);
let on_window_blur: (unit => unit) => unit;
let prompt: (string, string) => option(string);
let font_metrics_from_specimen: unit => (float, float);
/* A scroll of the same pane uses its last origin until the post-layout read. */
let code_viewport_geometry:
  (~scrolled: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)=?, unit) =>
  option((float, float));
/* Size reports and zoom changes share the font measurement. */
let watch_font:
  (Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element), AfterLayout.read) => unit;
/** Runs `f` when the page is hidden or unloaded (tab switch, close, reload). */
let on_page_leave: (unit => unit) => unit;
module QueryParams: {
  let get_param: string => option(string);
  let remove_params: list(string) => unit;
  /* `None` removes the param */
  let set_param: (string, option(string)) => unit;
};
/** The sample container that owns keyboard focus, including focus in a child. */
let focused_probe:
  unit => option(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element));
let focused_probe_id: unit => option(Id.t);
/** Whether an event comes from a focused probe, or from something in it. */
let from_probe: Js_of_ocaml.Js.t(#Js_of_ocaml.Dom_html.event) => bool;
/** Whether an event comes from the text field of a projector. */
let from_text_projector:
  Js_of_ocaml.Js.t(#Js_of_ocaml.Dom_html.event) => bool;
/** Whether an event comes from a dropdown. */
let from_dropdown: Js_of_ocaml.Js.t(#Js_of_ocaml.Dom_html.event) => bool;
/** If a color's text field has the focus, runs the browser's own editing
    command ("undo" or "redo") in it. Returns whether it has the focus. */
let run_in_color_text: string => bool;
let navigate_probes:
  (
    ~skip_unaligned: bool=?,
    [
      | `Down
      | `Up
    ]
  ) =>
  option(Id.t);
