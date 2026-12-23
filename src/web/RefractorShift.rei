/* Keeps the caret, or the probe that owns the keyboard, where it stands on
   screen when probe drawers above it change height. */

/* What is measured on screen: the focused probe, or the caret's code. */
type anchor =
  | Probe
  | Code;

/* The rows that drawers above the locus row grew by. */
let above_locus_delta_rows:
  (
    ~prev: Haz3lcore.Id.Map.t(int),
    ~curr: Haz3lcore.Id.Map.t(int),
    ~measured: Haz3lcore.Measured.t,
    ~locus_row: int
  ) =>
  int;

/* How far down to scroll #main, when the anchor has moved down the screen by
   `moved` px and drawers above the caret grew by `delta_rows`. */
let shift:
  (
    ~anchor: anchor,
    ~moved: float,
    ~delta_rows: unit => int,
    ~row_height: float
  ) =>
  float;

/* Call before each render, with what is about to be drawn: measures, if
   drawers changed height, where the locus stands. */
let before_render:
  (~editor_key: string, ~refractor_rows: Haz3lcore.Id.Map.t(int)) => unit;

/* Call after each render, ahead of anything else that scrolls #main. */
let update:
  (
    ~editor_key: string,
    ~font_metrics: FontMetrics.t,
    ~refractor_rows: Haz3lcore.Id.Map.t(int),
    ~measured: Haz3lcore.Measured.t,
    Haz3lcore.Zipper.t
  ) =>
  unit;
