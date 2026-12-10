[@deriving (show({with_path: false}), sexp, yojson)]
type instance_report = {
  exp: DHExp.t,
  status: TestStatus.t,
  hint: string,
};
let get_status: instance_report => TestStatus.t;
let joint_status: list(instance_report) => TestStatus.t;
let get_hint: instance_report => string;
let joint_hints: list(instance_report) => list(string);
[@deriving (show({with_path: false}), sexp, yojson)]
type report = (Util.Id.t, list(instance_report));
[@deriving (show({with_path: false}), sexp, yojson)]
type t = list(report);
let hints: list(report) => list(string);
let empty: t;
let lookup: (Util.Id.t, Core.List.Assoc.t(Util.Id.t, 'a)) => option('a);
let extend:
  ((Util.Id.t, 'a), Core.List.Assoc.t(Util.Id.t, list('a))) =>
  list((Util.Id.t, list('a)));
let count: list('a) => int;
let count_status: (TestStatus.t, list(('a, list(instance_report)))) => int;
