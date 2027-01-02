open Util;
open Unboxing;

[@deriving show({ with_path: false })]
type found = {
  bindings: list(Environment.binding(Exp.t)),
  through_hole: bool,
};

[@deriving show({ with_path: false })]
type match_result = unboxed(found);

let ( let* ) = Unboxing.( let* );

let matches_with = (bindings): match_result =>
  Matches({
    bindings,
    through_hole: false,
  });

let combine_result = (r1: match_result, r2: match_result): match_result =>
  switch (r1, r2) {
  | (DoesNotMatch, _)
  | (_, DoesNotMatch) => DoesNotMatch
  | (IndetMatch, _)
  | (_, IndetMatch) => IndetMatch
  | (Matches(f1), Matches(f2)) =>
    Matches({
      bindings: f1.bindings @ f2.bindings,
      through_hole: f1.through_hole || f2.through_hole,
    })
  };

/* Even an undecided head may be followed by a definite mismatch. */
let with_tail = (head: match_result, tail) =>
  switch (head) {
  | DoesNotMatch => DoesNotMatch
  | IndetMatch
  | Matches(_) => combine_result(head, tail())
  };

/* Sample closures take call_stack, step_start, and step_end.
 * Collected during pattern matching when patterns are targeted. */
type sample_closures = list((CallStack.t, int, int) => Sample.t);

/* Each pattern entry needs a distinct value entry. If a candidate is taken,
   try moving its current pattern to another candidate (an augmenting path). */
let can_pair_entries = (ps, entries, ~fits) => {
  let n = List.length(ps);
  let candidates =
    List.map(ps, ~f=p =>
      List.filter_mapi(entries, ~f=(j, e) => Option.some_if(fits(p, e), j))
    )
    |> Array.of_list;
  let owner = Array.create(~len=n, None);
  List.for_alli(
    ps,
    ~f=(i, _) => {
      let visited = Array.create(~len=n, false);
      let rec place = p => {
        let available = j => Option.is_none(owner[j]);
        let move = j =>
          if (visited[j]) {
            false;
          } else {
            visited[j] = true;
            Option.for_all(owner[j], ~f=place);
          };
        /* Prefer a free entry before displacing any earlier match. */
        let choices = candidates[p];
        let free = List.find(choices, ~f=available);
        let slot =
          switch (free) {
          | Some(_) => free
          | None => List.find(choices, ~f=move)
          };
        switch (slot) {
        | None => false
        | Some(j) =>
          owner[j] = Some(p);
          true;
        };
      };
      place(i);
    },
  );
};

/* Core pattern matching logic - just a switch on pattern structure.
   `may_match` is asked of parts that need not go together. */
let match_pattern =
    (
      recur: (Pat.t, DHExp.t) => match_result,
      ~may_match: (Pat.t, DHExp.t) => bool,
      dp: Pat.t,
      d: DHExp.t,
    )
    : match_result =>
  switch (DHPat.term_of(dp)) {
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) =>
    Matches({
      bindings: [],
      through_hole: true,
    })
  | Wild => matches_with([])
  | Atom(c) =>
    let V(_, kind) = Atom.unpack(c);
    let* d' = Unboxing.unbox(Atom(kind), d);
    Atom.equal(c, Atom.repack(kind, d')) ? matches_with([]) : DoesNotMatch;
  | ListLit(xs) =>
    /* A cons spine can expose a contradiction before its length is known.
       Keep the length check for materialized lists. */
    let rec literal = (ps, value) =>
      switch (ps, DHExp.term_of(value)) {
      | ([p, ...ps], Cons(x, tail, _)) =>
        with_tail(recur(p, x), () =>
          literal(ps, Ascriptions.transition_multiple(tail))
        )
      | ([], _)
      | ([_, ..._], _) =>
        let* values = Unboxing.unbox(ListLitn(List.length(ps)), value);
        List.map2_exn(ps, values, ~f=recur)
        |> List.fold_left(~f=combine_result, ~init=matches_with([]));
      };
    literal(xs, d);
  | Cons(x, xs) =>
    let* (x', xs') = Unboxing.unbox(Cons, d);
    with_tail(recur(x, x'), () => recur(xs, xs'));
  | Constructor(ctr, _) =>
    let* () = Unboxing.unbox(SumNoArg(ctr), d);
    matches_with([]);
  | Qualified(_)
  | TypeParams(_) => IndetMatch
  | Ap(c, p2) =>
    switch (Pat.ctr_name(c)) {
    | Some(ctr) =>
      let* d2 = Unboxing.unbox(SumWithArg(ctr), d);
      recur(p2, d2);
    | None => IndetMatch
    }
  | Var(x) => matches_with([(x, d)])
  | LabelLit(name) =>
    let* name' = Unboxing.unbox(Label, d);
    LabeledTuple.equal_label(name, name') ? matches_with([]) : DoesNotMatch;
  | Tuple(ps) =>
    let* entries = Unboxing.unbox(TupleEntriesN(List.length(ps)), d);
    let pat_claims = List.map(ps, ~f=TupleEntry.term_claim);
    let entry_claims = List.map(entries, ~f=TupleEntry.value_claim);
    let line_up = claims => TupleEntry.line_up_all(pat_claims, claims);
    let in_place = entries =>
      List.map2_exn(ps, entries, ~f=(p, entry) =>
        recur(TupleEntry.value(p), TupleEntry.value(entry))
      )
      |> List.fold(~init=matches_with([]), ~f=combine_result);
    /* Statics arranges the entries of a pattern as those of the value's type,
       where it knows it. Where it did not, names alone may give the order. */
    let by_name =
      TupleEntry.in_order_of_names(
        ~place=TupleEntry.term_claim,
        ~entry=TupleEntry.value_claim,
        ps,
        entries,
      );
    /* (_=3) is written without a label, so it may be the value of the entry a,
       which the type would say: the match waits, as for a value that is no
       tuple. (b=3) has its label, which is not a. A label hole may be filled
       to be either's. */
    let may_be_the_value =
      switch (ps, entries) {
      | ([p], [entry]) =>
        switch (TupleEntry.label_status(p), TupleEntry.label_status(entry)) {
        | (Named(_) | UnknownLabel, NoLabel | UnknownLabel) => true
        | (NoLabel, _)
        | (_, Named(_)) => false
        }
      | (_, _) => false
      };
    /* While it is not known which entries go together, neither is the match,
       unless no pairing works. Filling a label hole only removes possible
       pairs (TupleEntry.may_line_up_between). Each pair is asked about once,
       or nested tuples would take exponential time. */
    let undecided = () => {
      let may_line_up =
        TupleEntry.may_line_up_between(pat_claims, entry_claims);
      may_be_the_value
      || can_pair_entries(ps, entries, ~fits=(p, entry) =>
           may_line_up(
             TupleEntry.term_claim(p),
             TupleEntry.value_claim(entry),
           )
           && may_match(TupleEntry.value(p), TupleEntry.value(entry))
         )
        ? IndetMatch : DoesNotMatch;
    };
    switch (line_up(entry_claims), by_name) {
    | (Fit(_), _) => in_place(entries)
    | (MayFit(_), _) => undecided()
    | (Misfit, Some(entries)) => in_place(entries)
    | (Misfit, None) =>
      /* Other entries that fit only in another order are left waiting, as by
         a cast: to match or not would give another result than with the type
         known. */
      switch (
        line_up(
          List.map(
            TupleEntry.arrange(
              ~place=TupleEntry.term_claim,
              ~entry=TupleEntry.value_claim,
              ps,
              entries,
            ),
            ~f=TupleEntry.value_claim,
          ),
        )
      ) {
      | Fit(_)
      | MayFit(_) => undecided()
      | Misfit => may_be_the_value ? IndetMatch : DoesNotMatch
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
  | (Some(spec), Matches({ bindings, _ })) =>
    sample_closures :=
      List.cons(
        (call_stack: CallStack.t, step_start: int, step_end: int) =>
          Sample.mk(
            ~step_start,
            ~step_end,
            pat_id,
            d,
            Environment.of_bindings(bindings),
            call_stack,
            spec,
          ),
        sample_closures^,
      )
  | (Some(_), DoesNotMatch | IndetMatch)
  | (None, DoesNotMatch | IndetMatch | Matches(_)) => ()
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

  let result = match_pattern(recur, ~may_match, dp, d);
  record_sample(sample_closures, pat_id, maybe_spec, d, result);
  result;
}
/* Whether the value matches, or would with the holes filled or the value
   finished. This records no samples. */
and may_match = (dp: Pat.t, d: DHExp.t): bool =>
  switch (matches_inner(Id.Map.empty, ref([]), dp, d)) {
  | DoesNotMatch => false
  | IndetMatch
  | Matches(_) => true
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

type taken = {
  pat: Pat.t,
  body: DHExp.t,
  bindings: list(Environment.binding(Exp.t)),
  samples: sample_closures,
};

/* A hole in a pattern acts as `_`, unless a later branch may match too: then
   how the hole is filled decides between the two, and the match waits. So no
   filling makes another branch be taken. This is less strict than "Live Pattern
   Matching with Typed Holes" (Yuan et al., OOPSLA 2023), where every match with
   a hole waits, and a program would stop whenever a variable's name is erased
   to write another. What is given up: the hole may be filled with a pattern
   that does not match, or with a name that hides an outer one that the body
   reads. */
let rec take_branch =
        (
          targets: Sample.targets,
          d: DHExp.t,
          branches: list((Pat.t, DHExp.t)),
        )
        : option(taken) =>
  switch (branches) {
  | [] => None
  | [(pat, body), ...later] =>
    let { matches, samples } = matches(targets, pat, d);
    switch (matches) {
    | DoesNotMatch => take_branch(targets, d, later)
    | IndetMatch => None
    | Matches({ bindings, through_hole }) =>
      through_hole && List.exists(later, ~f=((pat, _)) => may_match(pat, d))
        ? None
        : Some({
            pat,
            body,
            bindings,
            samples,
          })
    };
  };
