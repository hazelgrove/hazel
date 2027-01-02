/* Keeps the caret, or the probe that owns the keyboard, where it stands on
   screen when probe drawers above it change height. */

/* What is measured on screen: the focused probe, or the caret's code. */
type anchor =
  | Probe
  | Code;

/* How many rows further down the caret stands in the code than it would with
   the previous drawers' rows. */
let above_locus_delta_rows:
  (
    ~prev_rows: Haz3lcore.Id.Map.t(int),
    ~syntax: Haz3lcore.CachedSyntax.t,
    Haz3lcore.Zipper.t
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

/* Call before each render, with the drawer rows about to be drawn, those of
   the selected cell (`own`) and of all cells on the page. Measure only
   before the first change until layout. Changing editors cancels it. */
let before_render:
  (
    ~editor_key: string,
    ~own: Haz3lcore.Id.Map.t(int),
    ~cells: list(Haz3lcore.Id.Map.t(int))
  ) =>
  unit;

/* AfterLayout compensates from the first measurement to the latest
   render before following a caret or a sample. */
let update:
  (
    ~editor_key: string,
    ~font_metrics: FontMetrics.t,
    ~syntax: Haz3lcore.CachedSyntax.t,
    ~cells: list(Haz3lcore.Id.Map.t(int)),
    Haz3lcore.Zipper.t
  ) =>
  unit;
