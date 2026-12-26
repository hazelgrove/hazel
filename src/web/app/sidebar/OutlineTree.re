open Util;
open Haz3lcore;
open Language;

type t = {
  paths: EntryPath.t,
  error_ids: option(list(Id.t)),
  results: option(TestResults.t),
  complete: bool,
  checked_counts: Id.Map.t(int),
  structural_counts: Id.Map.t(int),
  statuses: Id.Map.t(TestStatus.t),
};
let empty = {
  paths: EntryPath.empty,
  error_ids: None,
  results: None,
  complete: false,
  checked_counts: Id.Map.empty,
  structural_counts: Id.Map.empty,
  statuses: Id.Map.empty,
};

let same_signs = (a, b) =>
  phys_equal(a, b)
  || Id.Map.equal(Int.equal, a.checked_counts, b.checked_counts)
  && Id.Map.equal(Int.equal, a.structural_counts, b.structural_counts)
  && Id.Map.equal(Poly.equal, a.statuses, b.statuses);

let owner = (paths, id) => List.last(EntryPath.of_piece(paths, id));

/* Share the Problems panel's error sites and its de-duplication.
   A missing operator or delimiter belongs to the current pieces even
   while we are still waiting for a check. Only checker marks can come from an earlier edition. */
let count =
    (
      ~checked,
      paths,
      problems: ProblemCollection.problem_collection,
      retained,
    ) => {
  let add = (counts, id) =>
    switch (owner(paths, id)) {
    | None => counts
    | Some(entry) =>
      Id.Map.update(counts, entry.id, ~f=n => 1 + Option.value(n, ~default=0))
    };
  let on_error =
      ((counts, structural) as acc, site: ProblemCollection.located_problem) => {
    let id = site.problem.id;
    switch (site.problem.source) {
    | Structural(_) => (counts, add(structural, id))
    | FromInfo(_) when checked =>
      Option.value_map(site.nearest_measured_id(id), ~default=acc, ~f=shown =>
        (add(counts, shown), structural)
      )
    | FromInfo(_)
    | FromProjector(_) => acc
    };
  };
  List.fold(problems.groups, ~init=(retained, Id.Map.empty), ~f=(acc, group) =>
    List.fold(
      group.problems_by_category, ~init=acc, ~f=(acc, (cat, problems)) =>
      switch (cat) {
      | Syntax
      | Static => List.fold(problems, ~init=acc, ~f=on_error)
      | Hole
      | Warning
      | Projector => acc
      }
    )
  );
};

let request =
    (
      ~syntax: CachedSyntax.t,
      ~paths,
      ~problems,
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
    let retained =
      Option.is_none(error_ids) ? retain(old.checked_counts) : Id.Map.empty;
    let (checked_counts, structural_counts) =
      count(~checked, paths, problems, retained);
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
      checked_counts,
      structural_counts,
      statuses,
    };
  };
};

let rec errors = (t, ~folded, entry: Outline.entry) => {
  let at_row = counts =>
    Option.value(Id.Map.find(counts, entry.id), ~default=0);
  let here = at_row(t.checked_counts) + at_row(t.structural_counts);
  folded
    ? List.fold(entry.children, ~init=here, ~f=(n, child) =>
        n + errors(t, ~folded, child)
      )
    : here;
};

let test = (t, id) => Id.Map.find(t.statuses, id);
