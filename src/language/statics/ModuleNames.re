/* What an expression names, written as a type to be matched with a pattern as
   the expression's own type is: the path of a module, a tuple type of what the
   parts of a tuple name, or `?` for anything else. */
let nothing = (): Typ.t => Unknown(Internal) |> Typ.temp;

let is_module = (ctx: Ctx.t, ty: Typ.t): bool =>
  Option.is_some(Typ.head_sig(ctx, ty));

let is_path = (named: Typ.t): bool =>
  Option.is_some(Typ.long_path_root(named));

/* [m] has what the parts of [e] were found to be. */
let rec named_by = (m: StaticsBase.Map.t, e: Exp.t): Typ.t => {
  let analyzed =
    switch (StaticsBase.Map.lookup(Exp.rep_id(e), m)) {
    | Some(InfoExp({ ctx, elab_syn_ty, _ })) => Some((ctx, elab_syn_ty))
    | Some(
        InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoDrv(_) | InfoMod(_) |
        InfoSig(_) |
        InfoMPat(_) |
        InfoLabel(_) |
        Secondary(_),
      )
    | None => None
    };
  switch (e.term, analyzed) {
  /* A capitalized variable is parsed as a constructor. */
  | (Var(x) | Constructor(x, _), Some((ctx, _))) =>
    switch (Ctx.newest_var_or_ctr(ctx, x)) {
    | Some(`Var({ name, typ, _ })) when is_module(ctx, typ) =>
      Typ.canonical_path(ctx, Var(name) |> Typ.temp)
    | Some(`Var(_) | `Ctr(_))
    | None => nothing()
    }
  | (Dot(left, { term: Label(label), _ }), Some((ctx, ty)))
      when is_module(ctx, ty) =>
    let left = named_by(m, left);
    is_path(left) ? Typ.project(left, [label]) : nothing();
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
  | (Tuple(entries), _) =>
    Prod(List.map(entries, ~f=TupleEntry.map(named_by(m)))) |> Typ.temp
  | (
      Var(_) | Constructor(_) | Dot(_) | Asc(_) | Module(_) | Ap(_) |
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
    nothing()
  };
};

/* The path each variable of [pat] is bound to, in the order they are bound.
   A component checked against a signature expectation ([ana] other than
   SynSwitch) is annotated and makes a module of its own. */
let rec paths_of_vars =
        (ctx: Ctx.t, ~ana: Typ.t, pat: Pat.t, named: Typ.t)
        : list((TyVar.t, Typ.t)) =>
  switch (pat.term, Typ.term_of(named)) {
  | (Var(x), _) =>
    Typ.is_syn_switch(ana) && is_path(named)
      ? [(TyVar.at(x, Binder(Pat.rep_id(pat))), named)] : []
  | (Parens(pat) | Projector(_, pat), _) =>
    paths_of_vars(ctx, ~ana, pat, named)
  | (Tuple(pats), Prod(_)) =>
    let ana_by_pat =
      if (Typ.is_syn_switch(ana)) {
        Id.Map.empty;
      } else {
        let ana_labels =
          LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, pats);
        let (ana_pats, modes, _) =
          LabeledTupleStaticsHelpers.match_entries(
            ctx,
            ~expected_labels=ana_labels,
            ana,
            pats,
          );
        List.fold2_exn(
          ana_pats, modes, ~init=Id.Map.empty, ~f=(acc, (_, pat), mode) =>
          Id.Map.set(
            acc,
            ~key=Pat.rep_id(TupleEntry.value(pat)),
            ~data=TupleEntry.value(mode),
          )
        );
      };
    let expected_labels =
      LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, named, pats);
    let (pats, named, _) =
      LabeledTupleStaticsHelpers.match_entries(
        ctx,
        ~expected_labels,
        named,
        pats,
      );
    List.map2_exn(
      pats,
      named,
      ~f=((_, pat), named) => {
        let pat = TupleEntry.value(pat);
        let ana =
          Id.Map.find(ana_by_pat, Pat.rep_id(pat))
          |> Option.value(~default=ana);
        paths_of_vars(ctx, ~ana, pat, TupleEntry.value(named));
      },
    )
    |> List.concat;
  | (Tuple(_), _)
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
    | ProdProjection(left, label) =>
      ProdProjection(by_name(names, left), label) |> Typ.temp
    /* Nothing is left to go through at a path's root. */
    | _ => path
    }
  };

let rec depth = (path: Typ.t): int =>
  switch (Typ.term_of(path)) {
  | ProdProjection(left, _) => 1 + depth(left)
  /* A path's root. */
  | _ => 0
  };

let note =
    (
      m: StaticsBase.Map.t,
      ~ctx: Ctx.t,
      ~scope: Ctx.t,
      ~ana: Typ.t=Unknown(SynSwitch) |> Typ.temp,
      pat: Pat.t,
      def: Exp.t,
    )
    : Ctx.t => {
  let is_bound = path =>
    Typ.long_path_root(path)
    |> Option.exists(~f=root =>
         Option.is_some(Ctx.lookup_var_named(ctx, root))
       );
  /* A module before those in it, `P` before `P.A`, whatever the order they are
     bound in: they are named by it. */
  let paths =
    paths_of_vars(ctx, ~ana, pat, named_by(m, def))
    |> List.stable_sort(~compare=((_, path1), (_, path2)) =>
         Int.compare(depth(path1), depth(path2))
       );
  /* [own]: the paths of modules that are gone, each with the first name bound
     to it here, which is that of a module of its own. */
  let (_, notes) =
    List.fold(paths, ~init=([], []), ~f=((own, notes), (var, path)) =>
      switch (Ctx.lookup_var_named(scope, var)) {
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
