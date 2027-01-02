/* Only functions in a candidate group need arrow types. Match the
   entries in the same label order as the tuple rule. */
let rec fits = (ctx, e, ty) => {
  let read = ty => (ctx, Typ.resolve_vars(ctx, ty));
  let ty = MatchedTyp.head(ctx, ty);
  switch (RecursiveBinding.definition_head(~read, e).term, ty.term) {
  | (_, Unknown(_)) => true
  | (Tuple(es), _) when RecursiveBinding.has_function(~read, e) =>
    let ty =
      LabeledTupleStaticsHelpers.labels_missing_around(ctx, ty, es)
      |> Option.value_map(~default=ty, ~f=snd);
    let (es, tys) =
      MatchedTyp.prod_strict(ctx, es, TupleEntry.term_claim, ty);
    Option.exists(tys, ~f=tys =>
      List.for_all2_exn(es, tys, ~f=(e, t) =>
        fits(ctx, TupleEntry.value(e), TupleEntry.value(t))
      )
    );
  /* Peel exactly the labels which statics can lift, stopping even
     for recursive products made entirely of singleton labels. */
  | (_, Prod([_])) when RecursiveBinding.is_fun(~read, e) =>
    Option.exists(
      LabeledTupleStaticsHelpers.sole_labeled_field(ctx, ty),
      ~f=((_, _, inner)) =>
      fits(ctx, e, inner)
    )
  /* RecursiveBinding.is_fun classifies every remaining head. Only delayed
     functions need an arrow, plain values impose no recursive requirement. */
  | _ => !RecursiveBinding.is_fun(~read, e) || Typ.is_function(ctx, ty)
  };
};

/* Keep eager computations outside the fixpoint. Its repeated unpacking
   then looks up their results in the closure. */
let share = (~avoid, def, m) => {
  let bindings = ref([]);
  let names = ref([]);
  let next = ref("sibling");
  let leaf = (e: Exp.t): Exp.t => {
    let name = Var.free_name(next^, Lazy.force(avoid));
    next := Var.next_name(name);
    let id = Exp.rep_id(e);
    let pat: Pat.t =
      IdTagged.derived(~salt="sibling pattern", id, Var(name): Pat.term);
    bindings := [(pat, e), ...bindings^];
    names := [(name, []), ...names^];
    IdTagged.derived(~salt="sibling use", id, Var(name): Exp.term);
  };
  let infos = ref(m);
  /* Nested tuple and wrapper cache entries now read the lifted names. */
  let changed = e => {
    /* let_finish records the whole definition with its bindings. */
    if (!Id.equal(Exp.rep_id(e), Exp.rep_id(def))) {
      let (_, m) =
        StaticsBase.in_program(
          ~co_ctx={
            ...CoCtx.empty,
            uses: names^,
          },
          Fn.id,
          e,
          infos^,
        );
      infos := m;
    };
    e;
  };
  let body = RecursiveBinding.map_eager(~leaf, ~changed, def);
  let wrap = (fix: Exp.term) =>
    List.fold(bindings^, ~init=fix, ~f=(inside, (pat, value)): Exp.term =>
      Let(
        pat,
        value,
        IdTagged.derived(~salt="sibling body", Exp.rep_id(value), inside),
      )
    );
  (body, wrap, infos^);
};
