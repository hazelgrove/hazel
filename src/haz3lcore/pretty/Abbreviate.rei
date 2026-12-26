open Language;
/* Shortens a term, typically a value, to fit a width budget for display,
   eliding what doesn't fit with an ellipsis. */

/** Pass the same inline renderer used to show the result. Returns the
    abbreviated value, its segment and the columns it takes. `~available` defaults to
    12 columns. */
let abbreviate_exp:
  (~render: Exp.t => (Segment.t, int), ~available: int=?, Exp.t) =>
  (Exp.t, Segment.t, int);
let abbreviate_pat:
  (~render: Pat.t => (Segment.t, int), ~available: int=?, Pat.t) =>
  (Pat.t, int);

/* Whether the first characters of a decimal show its size */
let shows_size: string => bool;
/** A number's text cut to `width` columns, so that it still shows its size */
let shorten_number: (~width: int, string) => string;

/* Exported for Test_Abbreviate. */
let abbreviate_typ:
  (~render: Typ.t => (Segment.t, int), ~available: int=?, Typ.t) =>
  (Typ.t, int);
module AbbrevBudget: {
  let split_evenly: (~total: int, ~parts: int) => list(int);
};
/* What stands for something left out, alone or before a count. */
let flat_ellipses: string;
