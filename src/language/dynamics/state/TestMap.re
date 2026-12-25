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

module Places = Map.Make_tree(Int);

/* The evaluator joins two of these at every level of a program, so joining
   has to cost what the smaller one holds. Hence a place for each test, not a
   list: whichever side is larger keeps its places, and the other's tests go
   in before the first or after the last of them. Fdeque for the same reason:
   the instances of a test that both sides ran are joined from either end. */
type t = {
  /* The tests in order. The numbers mean nothing but their order. */
  order: Places.t(Id.t),
  /* Of each test, its place in `order`, and its instances in order. */
  tests: Id.Map.t((int, Fdeque.t(instance_report))),
};

let empty: t = {
  order: Places.empty,
  tests: Id.Map.empty,
};

let count = ({ order, _ }: t): int => Places.length(order);

let join_instances = (first, last) =>
  Fdeque.length(first) <= Fdeque.length(last)
    ? List.fold_right(Fdeque.to_list(first), ~init=last, ~f=(report, last) =>
        Fdeque.enqueue_front(last, report)
      )
    : Fdeque.fold(last, ~init=first, ~f=Fdeque.enqueue_back);

let put = (id: Id.t, place: int, instances, { order, tests }: t): t => {
  order: Places.set(order, ~key=place, ~data=id),
  tests: Id.Map.set(tests, ~key=id, ~data=(place, instances)),
};

/* Instances that ran after all of `map`: their test goes to the end. */
let add_last = (id: Id.t, instances, { order, tests } as map: t): t => {
  let next =
    Option.value_map(Places.max_elt(order), ~default=0, ~f=((last, _)) =>
      last + 1
    );
  switch (Id.Map.find(tests, id)) {
  | None => put(id, next, instances, map)
  | Some((at, earlier)) =>
    put(
      id,
      next,
      join_instances(earlier, instances),
      {
        order: Places.remove(order, at),
        tests,
      },
    )
  };
};

/* Instances that ran before all of `map`: a test that `map` has too stays
   where it is, as its last instance is there. */
let add_first = (id: Id.t, instances, { order, tests } as map: t): t =>
  switch (Id.Map.find(tests, id)) {
  | None =>
    let previous =
      Option.value_map(Places.min_elt(order), ~default=0, ~f=((first, _)) =>
        first - 1
      );
    put(id, previous, instances, map);
  | Some((at, later)) => put(id, at, join_instances(instances, later), map)
  };

let extend = ((id, report): (Id.t, instance_report), map: t): t =>
  add_last(id, Fdeque.singleton(report), map);

let append = (first: t, last: t): t => {
  let instances = (map, id) => snd(Id.Map.find_exn(map.tests, id));
  count(first) <= count(last)
    ? Places.fold_right(
        first.order, ~init=last, ~f=(~key as _, ~data as id, acc) =>
        add_first(id, instances(first, id), acc)
      )
    : Places.fold(last.order, ~init=first, ~f=(~key as _, ~data as id, acc) =>
        add_last(id, instances(last, id), acc)
      );
};

let to_list = ({ order, tests }: t): list(report) =>
  List.map(
    Places.data(order),
    ~f=id => {
      let (_, instances) = Id.Map.find_exn(tests, id);
      (id, Fdeque.to_list(instances));
    },
  );

let of_list = (reports: list(report)): t =>
  List.fold(reports, ~init=empty, ~f=(map, (id, instances)) =>
    add_last(id, Fdeque.of_list(instances), map)
  );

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
