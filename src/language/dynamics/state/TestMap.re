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
  switch (reports) {
  | [] => Indet
  | _ => TestStatus.join_all(List.map(~f=get_status, reports))
  };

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
   holds: hence neither a list nor grouped by test, which `to_list` does once at
   the end. */
type t = Fdeque.t((Id.t, option(instance_report)));

let empty: t = Fdeque.empty;

let extend = ((id, report), map: t): t =>
  Fdeque.enqueue_back(map, (id, Some(report)));

let append = (first: t, last: t): t =>
  Fdeque.length(first) <= Fdeque.length(last)
    ? Fdeque.Back_to_front.fold(first, ~init=last, ~f=Fdeque.enqueue_front)
    : Fdeque.fold(last, ~init=first, ~f=Fdeque.enqueue_back);

/* Closures over the same program body share its sites, never its reports.
   A body can change at the same id after an edit. Use the body itself as
   a weak key so the answer goes away with the old program. */
let delayed = {
  let known = PhysMemo.create();
  let rec delayed = (body: Exp.t, map: t): t => {
    let tests = PhysMemo.find_or_add(known, body, ~compute=() => sites(body));
    phys_equal(tests, empty)
      ? map : phys_equal(map, empty) ? tests : append(map, tests);
  }
  and sites = (body: Exp.t): t => {
    let found = ref(empty);
    let f_exp = (continue, e: Exp.t) =>
      switch (e.term) {
      | TypFun(_, inner, _) =>
        /* Also populate the cache of the nested abstraction. Otherwise
           every enclosing abstraction walks its body again. */
        found := delayed(inner, found^);
        e;
      | Test(_)
      | HintedTest(_) =>
        found := Fdeque.enqueue_back(found^, (Exp.rep_id(e), None));
        continue(e);
      | _ => continue(e)
      };
    ignore(Exp.map_term(~f_exp, ~f_typ=(_, ty) => ty, body));
    found^;
  };
  delayed;
};

let to_list = (map: t): list(report) => {
  /* From the end, where the first report met of a test is its last. */
  let (order, instances) =
    Fdeque.Back_to_front.fold(
      map,
      ~init=([], Id.Map.empty),
      ~f=((order, instances), (id, report)) => {
        let later = Id.Map.find(instances, id);
        (
          Option.is_none(later) ? [id, ...order] : order,
          Id.Map.set(
            instances,
            ~key=id,
            ~data=Option.to_list(report) @ Option.value(later, ~default=[]),
          ),
        );
      },
    );
  List.map(order, ~f=id => (id, Id.Map.find_exn(instances, id)));
};

let of_list = (reports: list(report)): t =>
  List.concat_map(reports, ~f=((id, instances)) =>
    switch (instances) {
    | [] => [(id, None)]
    | _ => List.map(instances, ~f=report => (id, Some(report)))
    }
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
