[@deriving (show({with_path: false}), sexp, yojson)]
type match_result = Unboxing.unboxed(list(Environment.binding(Exp.t)));
let ( let* ):
  (Unboxing.unboxed('a), 'a => Unboxing.unboxed('b)) => Unboxing.unboxed('b);
let combine_result: (match_result, match_result) => match_result;
type sample_closures = list((CallStack.t, int, int) => Sample.t);
let match_pattern:
  ((Pat.t, DHExp.t) => match_result, Pat.t, DHExp.t) => match_result;
let record_sample:
  (
    ref(sample_closures),
    Util.Id.t,
    option(Sample.capture_spec),
    DHExp.t,
    match_result
  ) =>
  unit;
let matches_inner:
  (Sample.targets, ref(sample_closures), Pat.t, DHExp.t) => match_result;
type matches_and_samples = {
  matches: match_result,
  samples: sample_closures,
};
let matches: (Sample.targets, Pat.t, DHExp.t) => matches_and_samples;
