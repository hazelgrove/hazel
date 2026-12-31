/* Only functions in a candidate group need arrow types. Match the
   entries in the same label order as the tuple rule. */
let rec fits = (ctx, e, ty) => {
  switch (RecursiveBinding.definition_head(e).term, Typ.view(ctx, ty)) {
  | (_, Unknown(_)) => true
  | (Tuple(es), _) when RecursiveBinding.has_function(e) =>
    let (es, tys) =
      MatchedTyp.prod_strict(ctx, es, TupleEntry.term_claim, ty);
    Option.exists(tys, ~f=tys =>
      List.for_all2_exn(es, tys, ~f=(e, t) =>
        fits(ctx, TupleEntry.value(e), TupleEntry.value(t))
      )
    );
  /* A single function can acquire a label from its expected type. */
  | (_, Prod([t])) when Exp.is_fun(e) =>
    Typ.is_function(ctx, TupleEntry.value(t))
  /* A plain value imposes no arrow requirement. */
  | _ => !Exp.is_fun(e) || Typ.is_function(ctx, ty)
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
