open Js_of_ocaml;

/* Run after layout, before paint. Scroll first so all positions include
   the scroll. Run every read before any of the writes they return.
   Schedule and watch from outside a pass (after_display or an event). */

type write = unit => unit;
type read = unit => write;

/* gets the elements it watches whose border box changed size (each first
   once watched, unless 0×0); it reads, as part of a pass */
type watcher = list(Js.t(Dom_html.element)) => write;

/* [read] runs after the next layout, before that frame's paint */
let schedule: read => unit;

/* Make a request function. Several calls before one pass queue one read. */
let once: (read, unit) => unit;
/* Like [once], for scrolls which must precede all measurements. */
let scroll: (unit => unit, unit) => unit;

/* registers a watcher, for [watch] and [unwatch] */
let watcher: watcher => int;
/* An element can have several watchers */
let watch: (int, Js.t(Dom_html.element)) => unit;
let unwatch: (int, Js.t(Dom_html.element)) => unit;
