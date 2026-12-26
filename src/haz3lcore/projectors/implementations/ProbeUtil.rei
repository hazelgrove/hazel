/* A value cut to fit a budget of display columns, for any view that shows one
   on a line. The view keeps the budget; the functions below give the budget
   for a drag to a width, or for one step wider or narrower. */

/** The value printed whole, and the columns it takes. */
let seg_of_exp: (ProjectorBase.utility, Language.Exp.t) => (Segment.t, int);

/** The abbreviated value, and its length as the abbreviation counts it. Printed
    it may be longer (see TableCore.column_widths). */
let abbreviate:
  (ProjectorBase.utility, int, Language.Exp.t) => (Language.Exp.t, int);

/** The abbreviated value printed, and the columns it takes. */
let abbreviated_seg_of:
  (ProjectorBase.utility, int, Language.Exp.t) => (Segment.t, int);

/** The largest number from `lo` to `hi` that passes, or `lo` if none above it
    does. `pass` must fail at every number above one where it fails. */
let last_passing: (int => bool, int, int) => int;

/** The greatest budget found at which the value takes at most `~width`
    columns. */
let budget_for_width:
  (ProjectorBase.utility, ~width: int, Language.Exp.t) => int;

/** The least budget that shows more, or fewer, columns than `~budget` does. */
let wider_budget: (ProjectorBase.utility, ~budget: int, Language.Exp.t) => int;
let narrower_budget:
  (ProjectorBase.utility, ~budget: int, Language.Exp.t) => int;
