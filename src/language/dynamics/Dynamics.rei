module Info: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    samples: list(Sample.t),
    sample_focus: Sample.Focus.t,
    pinned_interval: option((int, int)),
  };
  let is_in: t => option(Sample.t);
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
  runtime_errors: Util.Id.Map.t(InvalidOperationError.t),
  theorems: list((Util.Id.t, string, Environment.t(Exp.t), Exp.t)),
};
