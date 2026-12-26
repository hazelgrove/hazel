open Util;
open Haz3lcore;
open Language;

type t = {
  paths: EntryPath.t,
  error_ids: option(list(Id.t)),
  results: option(TestResults.t),
  complete: bool,
  counts: Id.Map.t(int),
  statuses: Id.Map.t(TestStatus.t),
};
let empty = {
  paths: EntryPath.empty,
  error_ids: None,
  results: None,
  complete: false,
  counts: Id.Map.empty,
  statuses: Id.Map.empty,
};

let owner = (paths, id) => List.last(EntryPath.of_piece(paths, id));

let count = (paths, ids) =>
  List.fold(ids, ~init=Id.Map.empty, ~f=(counts, id) =>
    switch (owner(paths, id)) {
    | None => counts
    | Some(entry) =>
      Id.Map.update(counts, entry.id, ~f=n => 1 + Option.value(n, ~default=0))
    }
  );

let request =
    (
      ~source,
      ~paths,
      ~statics: CachedStatics.t,
      ~evaluation: EvalResult.Model.t,
      old,
    ) => {
  /* While statics are deferred the old error ids survive, but completion
     is absent. A worker may also supply the answer for an older source. */
  /* Unzipping at a member and zipping again reconstructs its ancestors.
     Compare full syntax including ids, as CachedStatics.for_zipper does. */
  let checked =
    Option.exists(statics.completion, ~f=c =>
      phys_equal(c.source, source) || Poly.compare(c.source, source) == 0
    );
  let error_ids = checked ? Some(statics.error_ids) : None;
  /* EvalResult keeps the previous dynamics until the first batch arrives,
     and on failure. A partial run replaces just the tests it has reached. */
  let (complete, results) =
    if (checked
        && Option.exists(
             EvalResult.Model.get_elaboration(evaluation),
             ~f=phys_equal(statics.elaborated),
           )) {
      switch (Calc.get_value(evaluation.result)) {
      | ResultOk(_) => (true, EvalResult.Model.test_results(evaluation))
      | ResultPending(_)
          when
            Option.is_some(Calc.get_saved(None, evaluation.streaming_state)) => (
          false,
          EvalResult.Model.test_results(evaluation),
        )
      | ResultPending(_)
      | ResultFail(_) => (false, None)
      };
    } else {
      (false, None);
    };
  let same = phys_equal(paths, old.paths);
  if (same
      && Option.equal(phys_equal, error_ids, old.error_ids)
      && Option.equal(phys_equal, results, old.results)
      && Bool.equal(complete, old.complete)) {
    old;
  } else {
    /* A tile can keep its id through an edit. Only the same entry
       (unchanged pieces) may inherit an older answer. */
    let retain = marks =>
      same
        ? marks
        : Id.Map.filter_keys(marks, ~f=id =>
            switch (owner(paths, id), owner(old.paths, id)) {
            | (Some(now), Some(then_)) => phys_equal(now, then_)
            | _ => false
            }
          );
    let counts =
      switch (error_ids) {
      | None => retain(old.counts)
      | Some(ids) => count(paths, ids)
      };
    let statuses = complete ? Id.Map.empty : retain(old.statuses);
    let statuses =
      switch (results) {
      | None => statuses
      | Some(r) =>
        /* TestResults has already joined all instances of each test. */
        List.fold2_exn(
          r.test_map, r.statuses, ~init=statuses, ~f=(m, (id, _), status) =>
          Id.Map.set(m, ~key=id, ~data=status)
        )
      };
    {
      paths,
      error_ids,
      results,
      complete,
      counts,
      statuses,
    };
  };
};

let rec errors = (t, ~folded, entry: Outline.entry) => {
  let here = Option.value(Id.Map.find(t.counts, entry.id), ~default=0);
  folded
    ? List.fold(entry.children, ~init=here, ~f=(n, child) =>
        n + errors(t, ~folded, child)
      )
    : here;
};

let test = (t, id) => Id.Map.find(t.statuses, id);
