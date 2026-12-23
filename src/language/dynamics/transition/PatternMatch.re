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

/* Core pattern matching logic - just a switch on pattern structure */
let match_pattern =
    (recur: (Pat.t, DHExp.t) => match_result, dp: Pat.t, d: DHExp.t)
    : match_result =>
  switch (DHPat.term_of(dp)) {
  /* Until it is filled, it is not known whether a value matches a pattern
     hole, empty or not: rules MMEHole and MMHole of "Live Pattern Matching
     with Typed Holes" (Yuan et al., OOPSLA 2023). */
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => IndetMatch
  | Wild => Matches([])
  | ExplicitNonlabel =>
    raise(
      Failure(
        "PatternMatch ExplicitNonlabel should not show up since these are removed during elaboration",
      ),
    )
  | Atom(c) =>
    let V(_, kind) = Atom.unpack(c);
    let* d' = Unboxing.unbox(Atom(kind), d);
    Atom.equal(c, Atom.repack(kind, d')) ? Matches([]) : DoesNotMatch;
  | ListLit(xs) =>
    let* s' = Unboxing.unbox(ListLitn(List.length(xs)), d);
    List.map2_exn(xs, s', ~f=recur)
    |> List.fold_left(~f=combine_result, ~init=Matches([]));
  | Cons(x, xs) =>
    let* (x', xs') = Unboxing.unbox(Cons, d);
    combine_result(recur(x, x'), recur(xs, xs'));
  | Constructor(ctr, _) =>
    let* () = Unboxing.unbox(SumNoArg(ctr), d);
    Matches([]);
  | Ap(c, p2) =>
    switch (Pat.ctr_name(c)) {
    | Some(ctr) =>
      let* d2 = Unboxing.unbox(SumWithArg(ctr), d);
      recur(p2, d2);
    | None => IndetMatch
    }
  | Var(x) => Matches([(x, d)])
  | Label(name) =>
    let* name' = Unboxing.unbox(Label, d);
    LabeledTuple.equal_label(name, name') ? Matches([]) : DoesNotMatch;
  | TupLabel(_, x) =>
    switch (Pat.get_label(dp), Exp.match_tup_label(d)) {
    /* Until the pattern has a label, it is not known whether it is the
       value's; an entry that cannot match still decides. */
    | (None, Some((_, x'))) => combine_result(IndetMatch, recur(x, x'))
    | (None, None)
    | (Some(_), _) =>
      let* x' = Unboxing.unbox(TupLabel(dp), d);
      recur(x, x');
    }
  | Tuple(ps) =>
    let* ds = Unboxing.unbox(Tuple(List.length(ps)), d);
    List.map2_exn(ps, ds, ~f=recur)
    |> List.fold_left(~f=combine_result, ~init=Matches([]));
  | Parens(p)
  | Projector(_, p) => recur(p, d)
  | Asc(p, t1) =>
    recur(p, Ascriptions.transition_multiple(Asc(d, t1) |> DHExp.fresh))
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
