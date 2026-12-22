/* Measures drawers once rendered, so each reserves at least the rows it
   takes. */

/* Reports the editor's visible width in columns whenever #main resizes. */
let watch_width: (~report: int => unit) => unit;
/* Run after each display: reads new or resized drawers and reports every
   drawer's rows when they differ from `known`. `reveal` runs after layout, if
   no drawer changed rows in the frame. */
let update:
  (
    ~row_height: float,
    ~known: Haz3lcore.Id.Map.t(int),
    ~report: Haz3lcore.Id.Map.t(int) => unit,
    ~reveal: option(unit => unit)
  ) =>
  unit;
