/* A value cut to fit a budget of display columns, for any view that shows one
   on a line. The view keeps the budget; the functions below give the budget
   for a drag to a width, or for one step wider or narrower. */

/** The value printed whole, and the columns it takes. */
let seg_of_exp: (ProjectorBase.utility, Language.Exp.t) => (Segment.t, int);

/** The abbreviated value and its printed width. */
let abbreviate:
  (ProjectorBase.utility, int, Language.Exp.t) => (Language.Exp.t, int);

/** The abbreviated value printed, and the columns it takes. */
let abbreviated_seg_of:
  (ProjectorBase.utility, int, Language.Exp.t) => (Segment.t, int);

/** The classes for the tokens of a value that was printed: those of an
    operation without a result are drawn as an error. */
let error_classes: (Language.Exp.t, Language.Id.t) => list(string);

/** The abbreviated value printed, its columns and these classes. */
let marked_seg_of:
  (ProjectorBase.utility, int, Language.Exp.t) =>
  (Segment.t, int, Language.Id.t => list(string));

/** A budget at which the value takes at most `~width`
    columns. */
let budget_for_width:
  (ProjectorBase.utility, ~width: int, Language.Exp.t) => int;

/** A budget that shows more, or fewer, columns than `~budget` does. */
let wider_budget: (ProjectorBase.utility, ~budget: int, Language.Exp.t) => int;
let narrower_budget:
  (ProjectorBase.utility, ~budget: int, Language.Exp.t) => int;
