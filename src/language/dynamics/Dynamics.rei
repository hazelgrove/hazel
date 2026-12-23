module Info: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    samples: list(Sample.t),
    sample_focus: Sample.Focus.t,
    pinned_interval: option((int, int)),
    /* how this line picks a sample when it has none on the sightline */
    below: Sample.Selection.below,
  };
  /* The samples that the pin leaves. */
  let samples_shown: (option(Util.Id.t), t) => list(Sample.t);
  let most_aligned_sample: (option(Util.Id.t), t) => option(Sample.t);
};
module Map: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Sample.Map.t;
  let empty: t;
  let mk: t => t;
  let lookup: (Util.Id.Key.t, t) => option(list(Sample.sample));
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  probe_map: Sample.Map.t,
  test_results: TestResults.t,
  theorems: list((Util.Id.t, string, Environment.t(Exp.t), Exp.t)),
};
/* The run that samples come from. That a sample is missing means something
   only once a run of the program as it now is has finished. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type run =
  /* no result of this program: it is still to run or running (the samples are
     the last program's, or streamed so far), or it is never run */
  | Unsettled
  /* it timed out or failed: samples are missing that a longer run would have */
  | Stopped
  /* with these probes */
  | Finished(Sample.targets);
