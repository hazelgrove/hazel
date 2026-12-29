/* What the value of an expression is another name for: a module, by its path;
   the parts of a tuple, in the order of the fields of its type; or nothing. */
type named =
  | Nothing
  | Module(Typ.t)
  | Parts(list(named));

/* The entries of a tuple in the order statics matched them with the fields of
   the type expected, as it noted. */
let as_matched =
    (
      ~rep_id: 'e => Id.t,
      label_inference: option(Info.label_inference(_)),
      entries: list(TupleEntry.t('e)),
    )
    : option(list('e)) =>
  switch (label_inference) {
  | Some(MultiLabelInference({ matched, _ })) =>
    let values = List.map(entries, ~f=TupleEntry.value);
    List.map(matched, ~f=id =>
      List.find(values, ~f=e => Id.equal(rep_id(e), id))
    )
    |> Option.all;
  /* The infos of a value that was put into a tuple are its own. */
  | Some(SingletonLabelInference(_))
  | None => None
  };

/* [m] has what the parts of [e] were found to be. */
let rec named_by = (m: StaticsBase.Map.t, e: Exp.t): named => {
  named_at(m, e, StaticsBase.Map.lookup_exp(Exp.rep_id(e), m));
}
and named_at = (m, e: Exp.t, analyzed: option(Info.exp)): named =>
  switch (e.term, analyzed) {
  /* A lifted value names the same part as an explicit one-field tuple.
     The info before the lift can itself describe a tuple or another lift. */
  | (
      _,
      Some({
        label_inference:
          Some(SingletonLabelInference({ pre_labeled_info, _ })),
        _,
      }),
    ) =>
    Parts([named_at(m, e, Some(pre_labeled_info))])
  | (Var(_) | Constructor(_), Some({ ctx, _ })) =>
    switch (ModuleHelpers.path_root(ctx, e)) {
    | Some({ name, typ, _ }) when Typ.is_module(ctx, typ) =>
      Module(Typ.canonical_path(ctx, Var(name) |> Typ.temp))
    | Some(_)
    | None => Nothing
    }
  | (Dot(_), Some({ ctx, elab_syn_ty, _ }))
      when Typ.is_module(ctx, elab_syn_ty) =>
    let root = e =>
      switch (named_by(m, e)) {
      | Module(path) => Some(path)
      | Parts(_)
      | Nothing => None
      };
    ModuleHelpers.path_of(~root, m, e)
    |> Option.value_map(~default=Nothing, ~f=path => Module(path));
  | (
      Parens(e) | Projector(_, e) | Let(_, _, e) | TyAlias(_, _, e) |
      ModuleExp(_, _, e) |
      Theorem(_, _, e) |
      Use(_, e) |
      Filter(_, e) |
      Seq(_, e),
      _,
    ) =>
    named_by(m, e)
  | (Tuple(entries), Some({ label_inference, elab_syn_ty, _ })) =>
    switch (
      as_matched(~rep_id=Exp.rep_id, label_inference, entries),
      Typ.term_of(elab_syn_ty),
    ) {
    | (Some(es), Prod(fields)) when List.length(es) == List.length(fields) =>
      Parts(List.map(es, ~f=named_by(m)))
    /* One with a label twice has fewer fields than entries. */
    | (Some(_) | None, _) => Nothing
    }
  | (
      Var(_) | Constructor(_) | Dot(_) | Tuple(_) | Asc(_) | Module(_) | Ap(_) |
      DeferredAp(_) |
      TypAp(_) |
      If(_) |
      Match(_) |
      ListLit(_) |
      Cons(_) |
      ListConcat(_) |
      TupleExtension(_) |
      Fun(_) |
      TypFun(_) |
      FixF(_) |
      Forall(_) |
      ProofObject(_) |
      Test(_) |
      HintedTest(_) |
      UnOp(_) |
      BinOp(_) |
      BuiltinFun(_) |
      Closure(_) |
      Atom(_) |
      DrvQuote(_) |
      LivelitName(_) |
      LabelLit(_) |
      Deferral(_) |
      Undefined |
      Invalid(_) |
      EmptyHole |
      MultiHole(_) |
      DynamicErrorHole(_),
      _,
    ) =>
    Nothing
  };

/* The path each variable of [pat] is bound to, in the order they are bound. By
   its place, as a pattern can have two of one name. [m] has what the parts of
   [pat] were found to be. */
let rec paths_of_vars =
        (m: StaticsBase.Map.t, pat: Pat.t, named: named)
        : list((TyVar.t, Typ.t)) =>
  switch (pat.term, named) {
  | (Var(x), Module(path)) => [
      (TyVar.at(x, Binder(Pat.rep_id(pat))), path),
    ]
  | (Parens(pat) | Projector(_, pat), _) => paths_of_vars(m, pat, named)
  | (Tuple(entries), Parts(parts)) =>
    let label_inference =
      switch (StaticsBase.Map.lookup(Pat.rep_id(pat), m)) {
      | Some(InfoPat({ label_inference, _ })) => label_inference
      | Some(
          InfoExp(_) | InfoTyp(_) | InfoTPat(_) | InfoDrv(_) | InfoMod(_) |
          InfoSig(_) |
          InfoMPat(_) |
          InfoLabel(_) |
          Secondary(_),
        )
      | None => None
      };
    /* As many as there are fields are in the order of these. */
    switch (as_matched(~rep_id=Pat.rep_id, label_inference, entries)) {
    | Some(pats) when List.length(pats) == List.length(parts) =>
      List.map2_exn(pats, parts, ~f=paths_of_vars(m)) |> List.concat
    | Some(_)
    | None => []
    };
  | (Var(_) | Tuple(_), _)
  /* An annotation makes a module of its own. */
  | (Asc(_), _)
  | (
      Wild | Atom(_) | Constructor(_) | Ap(_) | Cons(_) | ListLit(_) |
      LabelLit(_) |
      Invalid(_) |
      EmptyHole |
      MultiHole(_),
      _,
    ) =>
    []
  };

/* [path] by the first of [names], a path and the name for it, that it goes
   through. */
let rec by_name = (names: list((Typ.t, Typ.t)), path: Typ.t): Typ.t =>
  switch (List.Assoc.find(names, path, ~equal=Typ.equal)) {
  | Some(name) => name
  | None =>
    switch (Typ.term_of(path)) {
    | Path(Select(left, kind, label)) =>
      Path(Select(by_name(names, left), kind, label)) |> Typ.temp
    | ProdProjection(left, label) =>
      ProdProjection(by_name(names, left), label) |> Typ.temp
    /* Nothing is left to go through at a path's root. */
    | _ => path
    }
  };

let rec depth = (path: Typ.t): int =>
  switch (Typ.term_of(path)) {
  | Path(Select(left, _, _))
  | ProdProjection(left, _) => 1 + depth(left)
  /* A path's root. */
  | _ => 0
  };

let note =
    (
      ~ctx: Ctx.t,
      ~scope: Ctx.t,
      ~declared: list(Var.t)=[],
      (pat: Pat.t, m_pat: StaticsBase.Map.t),
      (def: Exp.t, m_def: StaticsBase.Map.t),
    )
    : Ctx.t => {
  switch (named_by(m_def, def)) {
  | Nothing => scope
  | (Module(_) | Parts(_)) as names =>
    let is_declared = ((x, _)) =>
      List.mem(declared, TyVar.written(x), ~equal=String.equal);
    let is_bound = path =>
      Typ.long_path_root(path)
      |> Option.exists(~f=root =>
           Option.is_some(Ctx.lookup_var_named(ctx, root))
         );
    /* A module before those in it, `P` before `P.A`, whatever the order they are
       bound in: they are named by it. */
    let paths =
      paths_of_vars(m_pat, pat, names)
      |> List.filter(~f=Fn.non(is_declared))
      |> List.stable_sort(~compare=((_, path1), (_, path2)) =>
           Int.compare(depth(path1), depth(path2))
         );
    /* [own]: the paths of modules that are gone, each with the first name bound
       to it here, which is that of a module of its own. */
    let (_, notes) =
      List.fold(paths, ~init=([], []), ~f=((own, notes), (x, path)) =>
        switch (Ctx.lookup_var_named(scope, x)) {
        /* What does not fit where it is bound is no module there. */
        | Some({ typ, _ }) when !Typ.is_module(scope, typ) => (own, notes)
        | None => (own, notes)
        | Some({ name, _ }) =>
          let named = by_name(own, path);
          is_bound(named) || !Typ.equal(named, path)
            ? (own, [(name, named), ...notes])
            : ([(path, Var(name) |> Typ.temp), ...own], notes);
        }
      );
    Ctx.note_modules(notes, scope);
  };
};
