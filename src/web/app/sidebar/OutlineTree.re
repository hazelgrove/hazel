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

let same_signs = (a, b) =>
  phys_equal(a, b)
  || Id.Map.equal(Int.equal, a.counts, b.counts)
  && Id.Map.equal(Poly.equal, a.statuses, b.statuses);

let owner = (paths, id) => List.last(EntryPath.of_piece(paths, id));

/* Use the editor's own error site, including for a term a projector
   folds away. Multiple errors can land at the same visible piece. */
let count = (~measured, ~info_map, paths, ids) =>
  List.fold(ids, ~init=Id.Map.empty, ~f=(counts, id) =>
    switch (
      Option.bind(
        ErrorSites.located(~info_map, ~measured, id),
        ~f=owner(paths),
      )
    ) {
    | None => counts
    | Some(entry) =>
      Id.Map.update(counts, entry.id, ~f=n => 1 + Option.value(n, ~default=0))
    }
  );

let request =
    (
      ~syntax: CachedSyntax.t,
      ~paths,
      ~statics: CachedStatics.t,
      ~evaluation: EvalResult.Model.t,
      old,
    ) => {
  /* EvalResult records the settings of the current request even as
     it keeps the previous run. A disabled check or run is final. */
  let settings = Calc.get_saved(CoreSettings.on, evaluation.cached_settings);
  /* While statics are deferred the old error ids survive, but completion
     is absent. A worker may also supply the answer for an older source. */
  /* Compare the roots the parser already gave us. On Backspace it can
     return an earlier parse even though the pieces were reassembled.
     With an unfinished program (different parses) or a copied answer,
     compare full syntax including ids as CachedStatics.for_zipper does. */
  let checked =
    settings.statics
    && Option.exists(statics.completion, ~f=c =>
         phys_equal(statics.term, syntax.term)
         || phys_equal(c.source, syntax.segment)
         || Poly.compare(c.source, syntax.segment) == 0
       );
  let error_ids =
    !settings.statics ? Some([]) : checked ? Some(statics.error_ids) : None;
  /* EvalResult keeps the previous dynamics until the first batch arrives,
     and on failure. A partial run replaces just the tests it has reached. */
  let (complete, results) =
    if (!settings.statics || !settings.dynamics) {
      (true, None);
    } else if (checked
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
      | Some(ids) =>
        count(
          ~measured=syntax.measured,
          ~info_map=statics.info_map,
          paths,
          ids,
        )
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
