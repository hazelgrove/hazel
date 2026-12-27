module Info: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    /* a probe's samples, all of them */
    samples: list(Sample.t),
    /* what its line shows, and what the others and the focus bar do */
    line: Shown.line,
    shown: Shown.t,
  };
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
