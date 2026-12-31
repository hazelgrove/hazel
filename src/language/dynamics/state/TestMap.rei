[@deriving (show({ with_path: false }), sexp, yojson)]
type instance_report = {
  exp: DHExp.t,
  status: TestStatus.t,
  hint: option(string),
};
/* A site with no calls in a grading report is indeterminate. */
let joint_status: list(instance_report) => TestStatus.t;

/* A failed site can also contain a timeout. */
let has_timeout: list(instance_report) => bool;

/* A test, and what each evaluation of it gave, in order. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type report = (Util.Id.t, list(instance_report));

let hints: list(report) => list(option(string));
let lookup: (Util.Id.t, list(report)) => option(list(instance_report));
/* The tests an evaluation has run, in the order in which each was last
   evaluated. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t;

let empty: t;

/* Adds what a test gave, which moves the test to the end of `to_list`. */
let extend: ((Util.Id.t, instance_report), t) => t;

/* Retain the reports since entry but mark their probe history as discarded. */
let rollback: (~before: t, t) => t;

/* append(first, last): the same as extending `first` with everything in
   `last`, in order, but in time proportional to the smaller of the two. */
let append: (t, t) => t;

/* Goes through all of the reports. */
let to_list: t => list(report);

/* In the live evaluator log only, true marks a call inside a rollback.
   Displayed and serialized reports contain just the results. */
let with_rollbacks: t => list((Util.Id.t, list((instance_report, bool))));
