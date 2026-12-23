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

/* Which entry of a value goes to which of a tuple pattern of its size */
type placed =
  | Placed(list(TupleEntry.t(DHExp.t))) /* in the pattern's order */
  | NotKnownYet /* a label is a hole */
  /* They fit only in an order that the names alone do not give. They are left
     waiting, as by a cast: to match or not would give another result than with
     the type known. */
  | InAnotherOrder
  | Misplaced;
let place_entries =
    (ps: list(TupleEntry.t(Pat.t)), entries: list(TupleEntry.t(DHExp.t)))
    : placed => {
  let line_up = entries =>
    TupleEntry.line_up_all(
      List.map(ps, ~f=TupleEntry.term_claim),
      List.map(entries, ~f=TupleEntry.term_claim),
    );
  /* Statics arranges the entries of a pattern as those of the value's type,
     where it knows it. Where it did not, names alone may give the order. */
  let by_name =
    TupleEntry.in_order_of_names(
      ~place=TupleEntry.term_claim,
      ~entry=TupleEntry.term_claim,
      ps,
      entries,
    );
  switch (line_up(entries), by_name) {
  | (Fit(_), _) => Placed(entries)
  | (MayFit(_), _) => NotKnownYet
  | (Misfit, Some(entries)) => Placed(entries)
  | (Misfit, None) =>
    switch (
      line_up(
        TupleEntry.arrange(
          ~place=TupleEntry.term_claim,
          ~entry=TupleEntry.term_claim,
          ps,
          entries,
        ),
      )
    ) {
    | Fit(_)
    | MayFit(_) => InAnotherOrder
    | Misfit => Misplaced
    }
  };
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
    Atom.same(c, Atom.repack(kind, d')) ? Matches([]) : DoesNotMatch;
  | ListLit(xs) =>
    let* s' = Unboxing.unbox(ListLitn(List.length(xs)), d);
    List.map2_exn(xs, s', ~f=recur)
    |> List.fold_left(~f=combine_result, ~init=Matches([]));
  | Cons(x, xs) =>
    let* (x', xs') = Unboxing.unbox(Cons, d);
    let* m_x = recur(x, x');
    let* m_xs = recur(xs, xs');
    Matches(m_x @ m_xs);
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
  | LabelLit(name) =>
    let* name' = Unboxing.unbox(Label, d);
    LabeledTuple.equal_label(name, name') ? Matches([]) : DoesNotMatch;
  | Tuple(ps) =>
    let* entries = Unboxing.unbox(TupleEntriesN(List.length(ps)), d);
    switch (place_entries(ps, entries)) {
    | Placed(entries) =>
      List.map2_exn(ps, entries, ~f=(p, entry) =>
        recur(TupleEntry.value(p), TupleEntry.value(entry))
      )
      |> List.fold(~init=Matches([]), ~f=combine_result)
    /* While it is not known whether the labels fit, neither is the match. */
    | NotKnownYet
    | InAnotherOrder => IndetMatch
    | Misplaced =>
      switch (List.map(ps, ~f=TupleEntry.known_label_name), entries) {
      /* (b=3) may be the value of the entry a: where the type is known to
         be (a=(b=Int)) it has been put into it, and where it is (b=Int) it
         has not. Both types make the unknown one more precise, so neither
         answer is right for it, and the match waits, as for a value that is
         no tuple. */
      | ([Some(_)], [_]) => IndetMatch
      | (_, _) => DoesNotMatch
      }
    };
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

/* What a tuple pattern asks of its value: that it is a tuple of its size, with
   the labels that are written in it. What it asks of the entries themselves,
   their own patterns say. */
let asked_type = (ps: list(TupleEntry.t(Pat.t))): Typ.t =>
  Prod(
    List.map(ps, ~f=p =>
      TupleEntry.with_slot(
        switch (p) {
        | Labeled(_, l, _) =>
          Some((IdTagged.IdTag.temp(), Label.for_type(l)))
        | Unlabeled(_) => None
        },
        Unknown(Internal) |> Typ.temp,
      )
    ),
  )
  |> Typ.temp;

let rec is_tuple = (p: Pat.t): bool =>
  switch (DHPat.term_of(p)) {
  | Tuple(_) => true
  | Parens(p)
  | Projector(_, p)
  | Asc(p, _) => is_tuple(p)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Cons(_)
  | Ap(_)
  | Constructor(_)
  | Var(_)
  | LabelLit(_) => false
  };

let rec cast_to_asked =
        (~is_only: bool, p: Pat.t, d: DHExp.t): option(DHExp.t) => {
  let go = cast_to_asked(~is_only);
  /* The parts, if one of them is cast */
  let go_all = (ps, ds): option(list(DHExp.t)) => {
    let casts = List.map2_exn(ps, ds, ~f=go);
    List.exists(casts, ~f=Option.is_some)
      ? Some(
          List.map2_exn(casts, ds, ~f=(cast, d) =>
            Option.value(cast, ~default=d)
          ),
        )
      : None;
  };
  let with_parts = (term: DHExp.term) =>
    IdTagged.fast_copy(DHExp.rep_id(d), DHExp.fresh(term));
  let failed = d =>
    switch (DHExp.term_of(d)) {
    | Asc(_) => true
    /* any other form has taken the cast in, or needed none */
    | _ => false
    };
  switch (DHPat.term_of(p)) {
  | Parens(p)
  | Projector(_, p) => go(p, d)
  | Asc(p, ty) =>
    /* It is matched with the value so cast, which may be what failed. */
    let cast = Ascriptions.transition_multiple(Asc(d, ty) |> DHExp.fresh);
    switch (go(p, cast)) {
    | Some(_) as d => d
    | None =>
      is_tuple(p) && Ascriptions.has_value_form(d) && failed(cast)
        ? Some(cast) : None
    };
  | Tuple(ps) =>
    /* A value that is, or may be, that of the pattern's one entry is put into
       it only if no other rule is for it. */
    let cast = () => {
      let cast =
        Ascriptions.transition_multiple(
          Asc(d, asked_type(ps)) |> DHExp.fresh,
        );
      is_only || failed(cast) ? Some(cast) : None;
    };
    switch (DHExp.term_of(d)) {
    | Tuple(es) when List.length(es) == List.length(ps) =>
      switch (place_entries(ps, es)) {
      | Placed(es) =>
        go_all(
          List.map(ps, ~f=TupleEntry.value),
          List.map(es, ~f=TupleEntry.value),
        )
        |> Option.map(~f=ds =>
             with_parts(Tuple(TupleEntry.with_values(es, ds)))
           )
      /* The hole says why. */
      | NotKnownYet => None
      | InAnotherOrder
      | Misplaced => cast()
      }
    | _ => Ascriptions.has_value_form(d) ? cast() : None
    };
  | ListLit(ps) =>
    switch (DHExp.term_of(d)) {
    | ListLit(ds) when List.length(ds) == List.length(ps) =>
      go_all(ps, ds) |> Option.map(~f=ds => with_parts(ListLit(ds)))
    /* any other form is not taken apart */
    | _ => None
    }
  | Cons(p, ps) =>
    switch (DHExp.term_of(d)) {
    | ListLit([hd, ...tl]) =>
      switch (go_all([p, ps], [hd, ListLit(tl) |> DHExp.fresh])) {
      | Some([hd, tl]) => Some(with_parts(Cons(hd, tl)))
      | Some(_)
      | None => None
      }
    | Cons(hd, tl) =>
      switch (go_all([p, ps], [hd, tl])) {
      | Some([hd, tl]) => Some(with_parts(Cons(hd, tl)))
      | Some(_)
      | None => None
      }
    /* any other form is not taken apart */
    | _ => None
    }
  | Ap(c, p) =>
    switch (DHExp.term_of(d)) {
    | Ap(dir, { term: Constructor(name, _), _ } as ctr, arg)
        when Option.equal(String.equal, Pat.ctr_name(c), Some(name)) =>
      go(p, arg) |> Option.map(~f=arg => with_parts(Ap(dir, ctr, arg)))
    /* a value of another constructor, or none yet */
    | _ => None
    }
  /* These have no tuple pattern in them. */
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | Constructor(_)
  | Var(_)
  | LabelLit(_) => None
  };
};
