[@deriving (show({ with_path: false }), sexp, yojson)]
type match_result = Unboxing.unboxed(list(Environment.binding(Exp.t)));
let ( let* ):
  (Unboxing.unboxed('a), 'a => Unboxing.unboxed('b)) => Unboxing.unboxed('b);
type sample_closures = list((CallStack.t, int, int) => Sample.t);
type matches_and_samples = {
  matches: match_result,
  samples: sample_closures,
};
let matches: (Sample.targets, Pat.t, DHExp.t) => matches_and_samples;

/* The value with what the pattern does not take of it cast to what the pattern
   asks: a tuple of its size and labels. For a value that does not match: its
   type may have said less than that, or nothing, and then no error says why.
   The cast that fails does. None if that is not why, or if no value has been
   reached yet. A value that is no tuple is cast to a pattern of one labeled
   entry, and so put into it, as statics does where it knows the type, only if
   the pattern `is_only`, with no other rule for the value. */
let cast_to_asked: (~is_only: bool, Pat.t, DHExp.t) => option(DHExp.t);
