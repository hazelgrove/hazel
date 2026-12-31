/* What a pattern that matches binds. `through_hole`: it has a hole, and matches
   with `_` for it. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type found = {
  bindings: list(Environment.binding(Exp.t)),
  through_hole: bool,
};

/* IndetMatch: undecided for another reason than a hole that stands for a
   pattern. The value is not finished, or a label is not known. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type match_result = Unboxing.unboxed(found);
type sample_closures = list((CallStack.t, int, int) => Sample.t);
type matches_and_samples = {
  matches: match_result,
  samples: sample_closures,
};
let matches: (Sample.targets, Pat.t, DHExp.t) => matches_and_samples;

type taken = {
  pat: Pat.t,
  body: DHExp.t,
  bindings: list(Environment.binding(Exp.t)),
  samples: sample_closures,
};
/* The branch that a value takes. `let` and `fun` have one branch. None if no
   branch matches, or if it is not decided which. */
let take_branch:
  (Sample.targets, DHExp.t, list((Pat.t, DHExp.t))) => option(taken);
