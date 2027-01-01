open Language;
/* Shortens a term, typically a value, to fit a width budget for display,
   eliding what doesn't fit with an ellipsis. */

/** Pass the same inline renderer used to show the result. Returns the
    abbreviated value, its segment and the columns it takes. `~available` defaults to
    12 columns. Match the renderer’s implicit quantifier setting (default true). */
let abbreviate_exp:
  (
    ~show_implicit_quantifiers: bool=?,
    ~render: Exp.t => (Segment.t, int),
    ~available: int=?,
    Exp.t
  ) =>
  (Exp.t, Segment.t, int);

/** The same probe value without a width limit, including runtime names. */
let full_value: (~show_implicit_quantifiers: bool=?, Exp.t) => Exp.t;

/** The value with ids of their own for what is in its failed operations, so
    that these can be drawn as errors and nothing else is. */
let own_error_ids: Exp.t => Exp.t;

/* Whether the first characters of a decimal show its size */
let shows_size: string => bool;
/** A number's text cut to `width` columns, so that it still shows its size */
let shorten_number: (~width: int, string) => string;

/* These two are exported for the tests. */
let abbreviate_pat:
  (~render: Pat.t => (Segment.t, int), ~available: int=?, Pat.t) =>
  (Pat.t, int);
let abbreviate_typ:
  (~render: Typ.t => (Segment.t, int), ~available: int=?, Typ.t) =>
  (Typ.t, int);
/* What stands for something left out, alone or before a count. */
let flat_ellipses: string;
