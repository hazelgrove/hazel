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

/* Whether a value is a one-field record under a label other than `l`. */
let rec other_record = (l: LabeledTuple.label, d: DHExp.t): bool =>
  switch (DHExp.term_of(d)) {
  | Closure(_, d) => other_record(l, d)
  | Tuple([field]) =>
    switch (Exp.match_tup_label(field)) {
    | Some((l', _)) => !String.equal(l, l')
    | None => false
    }
  | Tuple([] | [_, _, ..._])
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Parens(_)
  | Projector(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Module(_)
  | ModuleExp(_) => false
  };

/* Core pattern matching logic - just a switch on pattern structure.

   `arm` says the pattern is a `case` rule's. A binder's pattern (a `let`'s,
   a parameter's) gives the value its type, so `(a=x)` takes any value that
   isn't an `a` record as that record's field, as statics does when it knows
   the value's type: `let (a=x) = (b=1) in x` is `(b=1)`. A rule's pattern
   is checked against the scrutinee instead, and a record under another
   label is another record: `case (b=1) | (a=x) => … | (b=y) => … end`
   takes the second rule, whether or not the scrutinee's type is known. */
let match_pattern =
    (
      ~arm: bool,
      recur: (Pat.t, DHExp.t) => match_result,
      dp: Pat.t,
      d: DHExp.t,
    )
    : match_result =>
  switch (DHPat.term_of(dp)) {
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  /* Elab rewrites bare pat ExplicitNonlabel to Wild; treat leftovers the same. */
  | ExplicitNonlabel => Matches([])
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
  | Label(name) =>
    let* name' = Unboxing.unbox(Label, d);
    LabeledTuple.equal_label(name, name') ? Matches([]) : DoesNotMatch;
  | TupLabel(_, x) =>
    let* x' = Unboxing.unbox(TupLabel(dp), d);
    recur(x, x');
  | Tuple([{ term: TupLabel({ term: Label(l), _ }, p), _ }])
      when Ascriptions.lifts_into(l, d) && !(arm && other_record(l, d)) =>
    recur(p, d)
  | Tuple(ps) =>
    let* ds = Unboxing.unbox(Tuple(List.length(ps)), d);
    /* Elaboration takes the `_=` off a pattern's field and leaves it on an
       expression's, so a pattern with no label of its own matches a field
       marked `_=` as the value it holds: `let (_=x) = (_=1) in x` binds
       `x` to `1`. A labeled pattern (`a=x`) meets the field as it is, and
       doesn't match it. */
    let labeled = (p: Pat.t): bool =>
      switch (Pat.strip_wrappers(p).term) {
      | TupLabel(_)
      | Tuple([{ term: TupLabel(_), _ }]) => true
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | Wild
      | ExplicitNonlabel
      | Atom(_)
      | ListLit(_)
      | Constructor(_)
      | Cons(_)
      | Var(_)
      | Tuple(_)
      | Label(_)
      | Parens(_)
      | Projector(_)
      | Ap(_)
      | Asc(_) => false
      };
    let unmarked = (p: Pat.t, d: DHExp.t): DHExp.t =>
      switch (DHExp.term_of(d)) {
      | TupLabel({ term: ExplicitNonlabel, _ }, value) when !labeled(p) => value
      /* There is only this one mark to take off: a value without it, of
         any form, is matched as it is. */
      | _ => d
      };
    List.map2_exn(ps, ds, ~f=(p, d) => recur(p, unmarked(p, d)))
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
          ~arm: bool,
          targets: Sample.targets,
          sample_closures: ref(sample_closures),
          dp: Pat.t,
          d: DHExp.t,
        )
        : match_result => {
  let d = Ascriptions.transition_multiple(d);
  let pat_id = Pat.rep_id(dp);
  let maybe_spec = Id.Map.find(targets, pat_id);
  let recur = matches_inner(~arm, targets, sample_closures);

  let result = match_pattern(~arm, recur, dp, d);
  record_sample(sample_closures, pat_id, maybe_spec, d, result);
  result;
};

type matches_and_samples = {
  matches: match_result,
  samples: sample_closures,
};

let matches =
    (~arm=false, targets: Sample.targets, dp: Pat.t, d: DHExp.t)
    : matches_and_samples => {
  let sample_closures = ref([]);
  let result = matches_inner(~arm, targets, sample_closures, dp, d);
  {
    matches: result,
    samples: sample_closures^,
  };
};
