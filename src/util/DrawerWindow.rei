/* Which part of a probe's drawer to draw, in Many mode: the samples that show
   and a few beside them, and in each only the rows that show and a few more;
   and all of the focused sample, once the focus rests (see DrawerWindow.re). */

/* From `first` up to, but not including, `past`. */
[@deriving (show({ with_path: false }), eq)]
type range = {
  first: int,
  past: int,
};

[@deriving (show({ with_path: false }), eq)]
type window = {
  /* By their place in the drawer, from the left. */
  samples: range,
  /* Of data, without the header. */
  rows: range,
};

[@deriving (show({ with_path: false }), eq)]
type t = {
  window,
  /* The id of a sample to draw with all its rows. */
  whole: option(int),
};

/* What to draw of this probe's drawer. */
let get: Id.t => t;

/* The rows to draw of a sample, by its place and its id. */
let rows_drawn: (t, ~index: int, ~sample: int, ~focused: bool) => range;

/* The attribute that marks the element with a drawer's samples: one child
   each, with `data-sample-id`, and `live` on the focused one. */
let attr: Id.t => Virtual_dom.Vdom.Attr.t;

/* What to draw once this shows, given what is drawn: the same as long as that
   covers it. */
let follow: (~shows: window, window) => window;

/* Follow the page's scrolling and focus. Call on every frame, after what
   scrolls. Whether anything changed, and so the page has to be rendered
   again. */
let update: (~row_height: float) => bool;
