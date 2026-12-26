[@deriving (show({ with_path: false }), sexp, yojson)]
type instance_report = {
  exp: DHExp.t,
  status: TestStatus.t,
  hint: option(string),
};
let joint_status: list(instance_report) => TestStatus.t;

/* A test, and what each evaluation of it gave, in order. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type report = (Util.Id.t, list(instance_report));

let hints: list(report) => list(option(string));
let lookup: (Util.Id.t, list(report)) => option(list(instance_report));
let count_status: (TestStatus.t, list(report)) => int;

/* Tests in evaluation order. An unused type abstraction registers each
   test with no reports, displayed as indeterminate. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t;

let empty: t;
let delayed: (Exp.t, t) => t;

/* Adds what a test gave, which moves the test to the end of `to_list`. */
let extend: ((Util.Id.t, instance_report), t) => t;

/* append(first, last): the same as extending `first` with everything in
   `last`, in order, but in time proportional to the smaller of the two. */
let append: (t, t) => t;

/* Goes through all of the reports. */
let to_list: t => list(report);
