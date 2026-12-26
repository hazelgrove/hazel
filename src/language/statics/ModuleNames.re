/* What the value of an expression is another name for: a module, by its path;
   the parts of a tuple, in the order of the fields of its type; or nothing. */
type named =
  | Nothing
  | Module(Typ.t)
  | Members(list((list(string), Typ.t)))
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

/* The expression whose value leaves this block. */
let rec result_of = (e: Exp.t) =>
  switch (e.term) {
  | Parens(inner) =>
    let result = result_of(inner);
    phys_equal(result, inner) ? e : result;
  | Projector(_, e)
  | Let(_, _, e)
  | TyAlias(_, _, e)
  | ModuleExp(_, _, e)
  | Theorem(_, _, e)
  | Use(_, e)
  | Filter(_, e)
  | Seq(_, e) => result_of(e)
  | _ => e
  };

/* [m] has what the parts of [e] were found to be. */
let rec named_by = (m: StaticsBase.Map.t, e: Exp.t): named => {
  let e = result_of(e);
  let analyzed =
    switch (StaticsBase.Map.lookup(Exp.rep_id(e), m)) {
    | Some(InfoExp(info)) => Some(info)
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
  | (Var(x) | Constructor(x, _), Some({ ctx, _ })) =>
    switch (Ctx.lookup_value(ctx, x)) {
    | Some(Variable({ name, typ, _ })) when Typ.is_module(ctx, typ) =>
      Module(Typ.canonical_path(ctx, Var(name) |> Typ.temp))
    | Some(Variable(_) | Constructor(_))
    | None => Nothing
    }
  | (Dot(left, { term: Label(label), _ }), Some({ ctx, elab_syn_ty, _ }))
      when Typ.is_module(ctx, elab_syn_ty) =>
    switch (named_by(m, left)) {
    | Module(path) =>
      Module(Typ.canonical_path(ctx, Typ.project(path, [label])))
    | Members(_)
    | Parts(_)
    | Nothing => Nothing
    }
  | (Parens(inner), _) => named_by(m, inner)
  | (Module(items), _) =>
    /* Read the definitions at their own scopes. Only the last binding of
       each label is exported. A signature on a member breaks an alias. */
    let exports = ModuleHelpers.exported_names(items);
    Members(
      List.concat_map(items, ~f=item =>
        switch (
          Mod.binder(item),
          Mod.def(item),
          Id.Map.find(exports, Mod.rep_id(item)),
        ) {
        | (
            Some({ term: Var(_), _ }),
            Some(Exp(e)),
            Some({ values: [label], _ }),
          ) =>
          switch (named_by(m, e)) {
          | Module(path) => [([label], path)]
          | Members(paths) =>
            List.map(paths, ~f=((labels, path)) =>
              ([label, ...labels], path)
            )
          | Nothing
          | Parts(_) => []
          }
        | _ => []
        }
      ),
    );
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
      Projector(_) | Let(_) | TyAlias(_) | ModuleExp(_) | Theorem(_) | Use(_) |
      Filter(_) |
      Seq(_) |
      Var(_) |
      Constructor(_) |
      Dot(_) |
      Tuple(_) |
      Asc(_) |
      Ap(_) |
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
};

/* The path each variable of [pat] is bound to, in the order they are bound. By
   its place, as a pattern can have two of one name. [m] has what the parts of
   [pat] were found to be. */
let rec paths_of_vars =
        (m: StaticsBase.Map.t, pat: Pat.t, named: named)
        : list((TyVar.t, named)) =>
  switch (pat.term, named) {
  | (Var(x), (Module(_) | Members(_)) as named) => [
      (TyVar.at(x, Binder(Pat.rep_id(pat))), named),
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
      ~ctx: Ctx.t,
      ~scope: Ctx.t,
      ~declared: list(Var.t)=[],
      (pat: Pat.t, m_pat: StaticsBase.Map.t),
      (def: Exp.t, m_def: StaticsBase.Map.t),
    )
    : Ctx.t => {
  let is_declared = ((x, _)) =>
    List.mem(declared, TyVar.written(x), ~equal=String.equal);
  let is_bound = path =>
    Typ.long_path_root(path)
    |> Option.exists(~f=root =>
         Option.is_some(Ctx.lookup_var_named(ctx, root))
       );
  /* A module before those in it, `P` before `P.A`, whatever the order they are
     bound in: they are named by it. */
  let named = named_by(m_def, def);
  let seals =
    switch (pat.term, named) {
    | (Asc({ term: Var(x), _ } as p, _), Module(path)) when is_bound(path) => [
        (TyVar.at(x, Binder(Pat.rep_id(p))), None, Some(path), []),
      ]
    | _ => []
    };
  let all =
    paths_of_vars(m_pat, pat, named) |> List.filter(~f=Fn.non(is_declared));
  let members =
    List.filter_map(
      all,
      ~f=
        fun
        | (x, Members(paths)) =>
          Some((
            x,
            None,
            None,
            List.filter(paths, ~f=((_, p)) => is_bound(p)),
          ))
        | _ => None,
    );
  let paths =
    List.filter_map(
      all,
      ~f=
        fun
        | (x, Module(path)) => Some((x, path))
        | _ => None,
    )
    |> List.stable_sort(~compare=((_, path1), (_, path2)) =>
         Int.compare(depth(path1), depth(path2))
       );
  /* [own]: the paths of modules that are gone, each with the first name bound
     to it here, which is that of a module of its own. */
  let (_, notes) =
    List.fold(
      paths, ~init=([], seals @ members), ~f=((own, notes), (x, path)) =>
      switch (Ctx.lookup_var_named(scope, x)) {
      /* What does not fit where it is bound is no module there. */
      | Some({ typ, _ }) when !Typ.is_module(scope, typ) => (own, notes)
      | None => (own, notes)
      | Some({ name, _ }) =>
        let named = by_name(own, path);
        is_bound(named) || !Typ.equal(named, path)
          ? (own, [(name, Some(named), None, []), ...notes])
          : ([(path, Var(name) |> Typ.temp), ...own], notes);
      }
    );
  Ctx.note_modules(notes, scope);
};
