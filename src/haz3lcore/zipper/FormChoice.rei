/* How many forms were chosen again, for the performance budgets. */
let forms_chosen: ref(int);
/* The program after an edit, with the form of each delimiter chosen again
 * where typing the delimiter would give another one than it did in `was`, the
 * program before. What is inside the forms of `copied`, which the edit put in,
 * is where it was. */
let after_edit:
  (~copied: Segment.t=?, ~was: Zipper.t, ~root: Language.Sort.t, Zipper.t) =>
  Zipper.t;
