open Util;

/* FIXME: Make more obvious names. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type instance_report = {
  exp: DHExp.t,
  status: TestStatus.t,
  hint: option(string),
};

let get_status: instance_report => TestStatus.t = report => report.status;

let joint_status: list(instance_report) => TestStatus.t =
  fun
  | [] => Indet /* A grading site that the student's run never reached. */
  | reports => TestStatus.join_all(List.map(~f=get_status, reports));

let has_timeout = reports =>
  List.exists(reports, ~f=(r: instance_report) =>
    Poly.equal(r.status, Timeout)
  );

let get_hint: instance_report => option(string) = report => report.hint;

let joint_hints: list(instance_report) => list(option(string)) = reports =>
  List.map(~f=get_hint, reports);

[@deriving (show({ with_path: false }), sexp, yojson)]
type report = (Id.t, list(instance_report));

let hints: list(report) => list(option(string)) = reports =>
  joint_hints(List.concat_map(~f=snd, reports));

let lookup = (id, reports: list(report)) =>
  List.Assoc.find(reports, id, ~equal=Id.equal);

/* Every report, in order, each with its test. The evaluator joins two of these
   at every level of a program, so joining has to cost what the smaller one
   holds: hence neither a list nor grouped by test, which `to_list` does once at
   the end. */
type event =
  | Call(Id.t, instance_report)
  | Rollback(int);
type t = Fdeque.t(event);

let empty: t = Fdeque.empty;

let extend = ((id, report), map: t): t =>
  Fdeque.enqueue_back(map, Call(id, report));

/* Nested scopes share the outer deadline, so only calls can have been
   added since entry. The timeout itself will be recorded afterwards. */
let rollback = (~before, tests) => {
  let n = Fdeque.length(tests) - Fdeque.length(before);
  n == 0 ? tests : Fdeque.enqueue_back(tests, Rollback(n));
};

let append = (first: t, last: t): t =>
  Fdeque.length(first) <= Fdeque.length(last)
    ? Fdeque.Back_to_front.fold(first, ~init=last, ~f=Fdeque.enqueue_front)
    : Fdeque.fold(last, ~init=first, ~f=Fdeque.enqueue_back);

let group = (map: t, ~f) => {
  /* From the end, where the first report met of a test is its last.
     A rollback covers exactly the preceding n calls, across sites. */
  let (order, instances, _) =
    Fdeque.Back_to_front.fold(
      map,
      ~init=([], Id.Map.empty, 0),
      ~f=((order, instances, remaining), event) =>
      switch (event) {
      | Rollback(n) => (order, instances, n)
      | Call(id, report) =>
        let later = Id.Map.find(instances, id);
        let entry = f(report, ~rolled_back=remaining > 0);
        (
          Option.is_none(later) ? [id, ...order] : order,
          Id.Map.set(
            instances,
            ~key=id,
            ~data=[entry, ...Option.value(later, ~default=[])],
          ),
          Int.max(0, remaining - 1),
        );
      }
    );
  List.map(order, ~f=id => (id, Id.Map.find_exn(instances, id)));
};

let to_list = map => group(map, ~f=(report, ~rolled_back as _) => report);

let with_rollbacks = map =>
  group(map, ~f=(report, ~rolled_back) => (report, rolled_back));

let of_list = (reports: list(report)): t =>
  List.concat_map(reports, ~f=((id, instances)) =>
    List.map(instances, ~f=report => Call(id, report))
  )
  |> Fdeque.of_list;

/* Shown and serialized as the list. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type as_list = list(report);

let pp = (fmt, map: t) => pp_as_list(fmt, to_list(map));
let show = (map: t): string => show_as_list(to_list(map));
let sexp_of_t = (map: t): Sexp.t => sexp_of_as_list(to_list(map));
let t_of_sexp = (sexp: Sexp.t): t => of_list(as_list_of_sexp(sexp));
let yojson_of_t = (map: t): Yojson.Safe.t =>
  yojson_of_as_list(to_list(map));
let t_of_yojson = (json: Yojson.Safe.t): t =>
  of_list(as_list_of_yojson(json));
