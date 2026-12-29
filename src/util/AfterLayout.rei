open Js_of_ocaml;

/* Between layout and paint, put each anchor in place before measuring
   anything that follows it. There is one pass, in this order:

   1. Place. Measure displays and reserve room for their new positions
      in the same batch. A narrower code box can clamp scrollLeft.
   2. Compensate. Measure the movement of drawers and the sample bar
      together, then scroll to cancel it.
   3. Scroll to the requested targets in order. A step to the next
      sample now sees it in its new place.
   4. Measure menus and glides at their final positions and apply
      those writes together.

   Within a batch, size watchers read first, then explicit requests,
   then all writes. Only a change in Place can force a second layout
   before the final reads. Scrolling changes coordinates without
   invalidating layout. Register dependent reads before the pass,
   never from a write, which would leave them a frame behind.

   One exception to waiting for layout is the breadcrumb width.
   SampleFocusBar.view reads clientWidth during render to choose
   which calls to include. Its height still belongs in Compensate. */

/* One rectangle per element within a read batch. Writes and scrolls
   can move it, so later batches and callers outside a batch read afresh. */
let bounds: Js.t(Dom_html.element) => Js.t(Dom_html.clientRect);

type write = unit => unit;
type read = unit => write;
type change =
  | Place
  | Compensate;

/* Gets the elements whose border box changed size, including a first
   report unless the box is 0×0. */
type watcher = list(Js.t(Dom_html.element)) => write;

/* Like a size watcher in the chosen batch, coalesced per pass. */
let prepare: (change, read, unit) => unit;

/* [read] runs in the final batch before this frame's paint. */
let schedule: read => unit;

/* Make a request function. Several calls before one pass queue one read. */
let once: (read, unit) => unit;
/* Like [once], for scrolls between placement and the final reads. */
let scroll: (unit => unit, unit) => unit;

/* Register a size watcher for [watch] and [unwatch]. */
let watcher: (change, watcher) => int;
/* An element can have several watchers */
let watch: (int, Js.t(Dom_html.element)) => unit;
let unwatch: (int, Js.t(Dom_html.element)) => unit;
