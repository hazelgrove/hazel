/* The type at which the coverage of a match is checked: that of the value matched,
   normalized, where each `?` is what the elaborated patterns say of that place.
   Where they contradict each other it stays `?`, and only a wildcard, a variable
   or a hole covers it. */
let of_patterns: (Ctx.t, Typ.t, list(Pat.t)) => Typ.t;
/* That type, for an example of a missing case, where the patterns contradict each
   other: with what the first of them says there, then the second, and so on, and
   whether each pattern is one of that type. None where nothing contradicts. */
let at_each_arm:
  (Ctx.t, Typ.t, list(Pat.t)) => Sequence.t((Typ.t, list(bool)));
