/* The type at which the coverage of a match is checked: that of the value matched,
   normalized, where each `?` is what the elaborated patterns say of that place.
   Where they contradict each other it stays `?`, and only a wildcard, a variable
   or a hole covers it. */
let of_patterns: (Ctx.t, Typ.t, list(Pat.t)) => Typ.t;
