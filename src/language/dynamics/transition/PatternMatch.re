open Util;
open Unboxing;

[@deriving (show({ with_path: false }), sexp, yojson)]
type match_result = unboxed(list(Environment.binding(Exp.t)));

let ( let* ) = Unboxing.( let* );

let combine_result = (r1: match_result, r2: match_result): match_result =>
  switch (r1, r2) {
  | (DoesNotMatch, _)
  | (_, DoesNotMatch) => DoesNotMatch
  | (IndetMatch, _)
  | (_, IndetMatch) => IndetMatch
  | (Matches(env1), Matches(env2)) => Matches(env1 @ env2)
  };

/* Sample closures take call_stack, step_start, and step_end.
 * Collected during pattern matching when patterns are targeted. */
type sample_closures = list((CallStack.t, int, int) => Sample.t);

/* Match a list literal pattern against a scrutinee. For an indeterminate
   `Cons`, compare elements one by one via `combine_result` so a definite
   mismatch in the known prefix overrides an indeterminate tail instead of
   short-circuiting on tail length inside `Unboxing.unbox(ListLitn _)`. */
let rec match_list_lit =
        (
          recur: (Pat.t, DHExp.t) => match_result,
          ps: list(Pat.t),
          d: DHExp.t,
        )
        : match_result =>
  switch (ps, DHExp.term_of(d)) {
  | ([], Cons(_)) => DoesNotMatch
  | ([p, ...ps], Cons(x', xs', _)) =>
    combine_result(
      recur(p, x'),
      match_list_lit(recur, ps, Ascriptions.transition_multiple(xs')),
    )
  /* Non-Cons scrutinees (ListLit, holes, casts, etc.) go through Unboxing. */
  | (_, _) =>
    let* s' = Unboxing.unbox(ListLitn(List.length(ps)), d);
    List.map2_exn(ps, s', ~f=recur)
    |> List.fold_left(~f=combine_result, ~init=Matches([]));
  };

/* Core pattern matching logic - just a switch on pattern structure */
let match_pattern =
    (recur: (Pat.t, DHExp.t) => match_result, dp: Pat.t, d: DHExp.t)
    : match_result =>
  switch (DHPat.term_of(dp)) {
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild => Matches([])
  | Atom(c) =>
    let V(_, kind) = Atom.unpack(c);
    let* d' = Unboxing.unbox(Atom(kind), d);
    Atom.equal(c, Atom.repack(kind, d')) ? Matches([]) : DoesNotMatch;
  | ListLit(xs) => match_list_lit(recur, xs, d)
  | Cons(x, xs) =>
    let* (x', xs') = Unboxing.unbox(Cons, d);
    combine_result(recur(x, x'), recur(xs, xs'));
  | Constructor(ctr, _) =>
    let* () = Unboxing.unbox(SumNoArg(ctr), d);
    Matches([]);
  | Qualified(_)
  | TypeParams(_) => IndetMatch
  | Ap(c, p2) =>
    switch (Pat.ctr_name(c)) {
    | Some(ctr) =>
      let* d2 = Unboxing.unbox(SumWithArg(ctr), d);
      recur(p2, d2);
    | None => IndetMatch
    }
  | Var(x) => Matches([(x, d)])
  | LabelLit(name) =>
    let* name' = Unboxing.unbox(Label, d);
    LabeledTuple.equal_label(name, name') ? Matches([]) : DoesNotMatch;
  | Tuple(ps) =>
    let* entries = Unboxing.unbox(TupleEntriesN(List.length(ps)), d);
    let line_up = entries =>
      TupleEntry.line_up_all(
        List.map(ps, ~f=TupleEntry.term_claim),
        List.map(entries, ~f=TupleEntry.value_claim),
      );
    let in_place = entries =>
      List.map2_exn(ps, entries, ~f=(p, entry) =>
        recur(TupleEntry.value(p), TupleEntry.value(entry))
      )
      |> List.fold(~init=Matches([]), ~f=combine_result);
    /* Statics arranges the entries of a pattern as those of the value's type,
       where it knows it. Where it did not, names alone may give the order. */
    let by_name =
      TupleEntry.in_order_of_names(
        ~place=TupleEntry.term_claim,
        ~entry=TupleEntry.value_claim,
        ps,
        entries,
      );
    switch (line_up(entries), by_name) {
    | (Fit(_), _) => in_place(entries)
    /* While it is not known whether the labels fit, neither is the match. */
    | (MayFit(_), _) => IndetMatch
    | (Misfit, Some(entries)) => in_place(entries)
    | (Misfit, None) =>
      /* Other entries that fit only in another order are left waiting, as by
         a cast: to match or not would give another result than with the type
         known. */
      switch (
        line_up(
          TupleEntry.arrange(
            ~place=TupleEntry.term_claim,
            ~entry=TupleEntry.value_claim,
            ps,
            entries,
          ),
        )
      ) {
      | Fit(_)
      | MayFit(_) => IndetMatch
      | Misfit =>
        switch (ps, entries) {
        /* (_=3) is written without a label, so it may be the value of the
           entry a, which the type would say: the match waits, as for a value
           that is no tuple. (b=3) has its label, which is not a. */
        | ([p], [entry])
            when
              Option.is_some(TupleEntry.known_label_name(p))
              && Option.is_some(TupleEntry.unlabeled_value(entry)) =>
          IndetMatch
        | (_, _) => DoesNotMatch
        }
      }
    };
  | Parens(p)
  | Projector(_, p) => recur(p, d)
  | Asc(p, t1) => recur(p, Ascriptions.cast(d, t1))
  };

/* Record a sample closure if this pattern is targeted and matched */
let record_sample =
    (
      sample_closures: ref(sample_closures),
      pat_id: Id.t,
      maybe_spec: option(Sample.capture_spec),
      d: DHExp.t,
      result: match_result,
    )
    : unit =>
  switch (maybe_spec, result) {
  | (Some(spec), Matches(env)) =>
    sample_closures :=
      List.cons(
        (call_stack: CallStack.t, step_start: int, step_end: int) =>
          Sample.mk(
            ~step_start,
            ~step_end,
            pat_id,
            d,
            Environment.of_bindings(env),
            call_stack,
            spec,
          ),
        sample_closures^,
      )
  | _ => ()
  };

/* Main matching function - coordinates pattern matching and sample recording */
let rec matches_inner =
        (
          targets: Sample.targets,
          sample_closures: ref(sample_closures),
          dp: Pat.t,
          d: DHExp.t,
        )
        : match_result => {
  let d = Ascriptions.transition_multiple(d);
  let pat_id = Pat.rep_id(dp);
  let maybe_spec = Id.Map.find(targets, pat_id);
  let recur = matches_inner(targets, sample_closures);

  let result = match_pattern(recur, dp, d);
  record_sample(sample_closures, pat_id, maybe_spec, d, result);
  result;
};

type matches_and_samples = {
  matches: match_result,
  samples: sample_closures,
};

let matches =
    (targets: Sample.targets, dp: Pat.t, d: DHExp.t): matches_and_samples => {
  let sample_closures = ref([]);
  let result = matches_inner(targets, sample_closures, dp, d);
  {
    matches: result,
    samples: sample_closures^,
  };
};
