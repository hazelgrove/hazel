/* Caret reveal without forced layout while typing: a reveal after a pause
   reads the editor's place in its scroll container after layout; reveals
   within a burst are arithmetic plus a scrollTop write. Sideways, in a cell's
   code box, each reveal reads after layout. */

/* trigger band, fraction of viewport height */
let margin_ratio: float;

/* the caret's row, and its span from the left of its code container, given
   when it renders */
let publish: (~row: int, ~row_height: float, ~x: (float, float)) => unit;

/* scrolls the published caret clear of the margins, if it isn't */
let reveal: unit => unit;

/* The arithmetic, exposed for tests. */

/* scroll delta keeping the row out of the margin band of a viewport
   [height] tall, else 0 */
let band_delta:
  (~editor_top: float, ~scroll_top: float, ~height: float, int, float) => float;
/* content-space y of the editor's row 0, read off the caret's rect */
let anchor_of:
  (~caret_top: float, ~cont_top: float, ~scroll_top: float, int, float) =>
  float;
