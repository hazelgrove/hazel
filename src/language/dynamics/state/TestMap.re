open Util;

/* FIXME: Make more obvious names. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type instance_report = {
  exp: DHExp.t,
  status: TestStatus.t,
  hint: option(string),
};

let get_status: instance_report => TestStatus.t = report => report.status;

let joint_status: list(instance_report) => TestStatus.t = reports =>
  TestStatus.join_all(List.map(~f=get_status, reports));

let get_hint: instance_report => option(string) = report => report.hint;

let joint_hints: list(instance_report) => list(option(string)) = reports =>
  List.map(~f=get_hint, reports);

[@deriving (show({ with_path: false }), sexp, yojson)]
type report = (Id.t, list(instance_report));

let hints: list(report) => list(option(string)) = reports =>
  joint_hints(List.concat_map(~f=snd, reports));

let lookup = (id, reports: list(report)) =>
  List.Assoc.find(reports, id, ~equal=Id.equal);

let count_status = (status, reports: list(report)) =>
  List.count(reports, ~f=((_, instances)) =>
    Poly.equal(status, joint_status(instances))
  );

/* Every report, in order, each with its test. The evaluator joins two of these
   at every level of a program, so joining has to cost what the smaller one
   holds: hence a JoinList and not grouped by test, which `to_list` does once at
   the end. */
type t = JoinList.t((Id.t, instance_report));

let empty: t = JoinList.empty;

let extend = (report: (Id.t, instance_report), map: t): t =>
  JoinList.add_last(map, report);

let append = JoinList.append;

let to_list = (map: t): list(report) => {
  /* From the end, where the first report met of a test is its last. */
  let (order, instances) =
    JoinList.fold_rev(
      map,
      ~init=([], Id.Map.empty),
      ~f=((order, instances), (id, report)) => {
        let later = Id.Map.find(instances, id);
        (
          Option.is_none(later) ? [id, ...order] : order,
          Id.Map.set(
            instances,
            ~key=id,
            ~data=[report, ...Option.value(later, ~default=[])],
          ),
        );
      },
    );
  List.map(order, ~f=id => (id, Id.Map.find_exn(instances, id)));
};

let of_list = (reports: list(report)): t =>
  List.concat_map(reports, ~f=((id, instances)) =>
    List.map(instances, ~f=report => (id, report))
  )
  |> JoinList.of_list;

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
