[@deriving (show({ with_path: false }), sexp, yojson)]
type match_result = Unboxing.unboxed(list(Environment.binding(Exp.t)));
let ( let* ):
  (Unboxing.unboxed('a), 'a => Unboxing.unboxed('b)) => Unboxing.unboxed('b);
type sample_closures = list((CallStack.t, int, int) => Sample.t);
type matches_and_samples = {
  matches: match_result,
  samples: sample_closures,
};
let matches:
  (~close_type: Typ.t => Typ.t=?, Sample.targets, Pat.t, DHExp.t) =>
  matches_and_samples;
