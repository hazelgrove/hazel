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
let result_child = (e: Exp.t) =>
  switch (e.term) {
  | Parens(e)
  | Projector(_, e)
  | Let(_, _, e)
  | TyAlias(_, _, e)
  | ModuleExp(_, _, e)
  | Theorem(_, _, e)
  | Use(_, e)
  | Filter(_, e)
  | Seq(_, e) => Some(e)
  /* Only transparent blocks pass their last expression through unchanged. */
  | _ => None
  };

let rec result_of = e =>
  switch (result_child(e)) {
  | None => e
  | Some(inner) =>
    let result = result_of(inner);
    switch (Exp.term_of(e)) {
    | Parens(_) when phys_equal(result, inner) => e
    /* Only parentheses need preserving for the source span. */
    | _ => result
    };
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
  | (
      Var(_) | Constructor(_) | Dot(_) | Atom(_) | Asc(_) | Ap(_) | TypAp(_),
      Some({ ctx, marks: [], _ }),
    ) =>
    let root = inner => {
      /* A block can stand at the root of a projection. Only descend
         when the block has a result expression of its own. */
      let result = result_of(inner);
      if (phys_equal(inner, result)) {
        None;
      } else {
        switch (named_by(m, result)) {
        | Module(path) => Some(path)
        | Members(_)
        | Parts(_)
        | Nothing => None
        };
      };
    };
    Option.value_map(
      ModuleHelpers.path_of(~root, ctx, m, e), ~default=Nothing, ~f=p =>
      Module(Typ.canonical_path(ctx, p))
    );
  | (Parens(inner), _) => named_by(m, inner)
  | (Module(items), _) =>
    Members(
      List.concat_map(items, ~f=item =>
        switch (StaticsBase.Map.lookup(Mod.rep_id(item), m)) {
        | Some(InfoMod({ exported_modules, _ })) => exported_modules
        /* Only checked module items carry exported paths. */
        | _ => []
        }
      ),
    )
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
  | (Asc(p, _), _) =>
    switch (StaticsBase.Map.lookup_pat(Pat.rep_id(pat), m)) {
    | Some({ ty, ctx, marks: [], _ }) when !ModuleHelpers.hides(ctx, ty) =>
      paths_of_vars(m, p, named)
    | Some(_)
    | None => []
    }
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
  | (
      Wild | Atom(_) | Constructor(_) | TypeParams(_) | Ap(_) | Cons(_) |
      ListLit(_) |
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
let rec by_name = (ctx, names: list((Typ.t, Typ.t)), path: Typ.t): Typ.t =>
  switch (names) {
  | [] => path
  | _ =>
    let equal = Typ.same_path(~same_type=Typ.equal_up_to_aliases(ctx));
    switch (List.Assoc.find(names, path, ~equal)) {
    | Some(name) => name
    | None => TypWalk.map_parts(by_name(ctx, names), path)
    };
  };

let rec depth = (path: Typ.t): int =>
  switch (Typ.term_of(path)) {
  | TypParamAp(f, x) => 1 + Int.max(depth(f), depth(x))
  | Path(Instantiate(left, _))
  | ProdProjection(left, _) => 1 + depth(left)
  /* A path's root. */
  | _ => 0
  };

/* Binding an item already found the paths of all the parts of its
   pattern. Keep those of exported modules while their context is here,
   including a fresh name for a module with no other name. */
let exported = (ctx, entries) =>
  List.concat_map(entries, ~f=((label, entry: Ctx.var_entry)) =>
    Option.is_some(entry.stands_for) || Typ.is_module(ctx, entry.typ)
      ? [
        (
          [label],
          Option.value_or_thunk(entry.stands_for, ~default=() =>
            Typ.temp(Var(entry.name))
          ),
        ),
        ...List.map(entry.member_aliases, ~f=((labels, path)) =>
             ([label, ...labels], path)
           ),
      ]
      : []
  );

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
    List.for_all(Typ.free_vars(path), ~f=Typ.is_bound(ctx));
  /* A module before those in it, `P` before `P.A`, whatever the order they are
     bound in: they are named by it. */
  let named = named_by(m_def, def);
  let seals =
    switch (pat.term, named) {
    | (Asc({ term: Var(x), _ } as p, _), Module(path)) when is_bound(path) => [
        (TyVar.at(x, Binder(Pat.rep_id(p))), None, Some(path), []),
      ]
    /* Only a direct annotation of a bound module records its source. */
    | _ => []
    };
  let all =
    paths_of_vars(m_pat, pat, named) |> List.filter(~f=Fn.non(is_declared));
  /* The first name for a module that has gone out of scope owns it.
     This works equally for a variable and a member exported as P.I. */
  let name_path = (own, path, destination) => {
    let named = by_name(ctx, own, path);
    List.for_all(Typ.free_vars(named), ~f=Typ.is_bound(scope))
      ? (own, Some(named)) : ([(path, destination()), ...own], None);
  };
  let paths =
    List.filter_map(
      all,
      ~f=
        fun
        | (x, Module(path)) => Some((x, path))
        | (_, Members(_) | Parts(_) | Nothing) => None,
    )
    |> List.stable_sort(~compare=((_, path1), (_, path2)) =>
         Int.compare(depth(path1), depth(path2))
       );
  /* [own]: the paths of modules that are gone, each with the first name bound
     to it here, which is that of a module of its own. */
  let (own, notes) =
    List.fold(paths, ~init=([], seals), ~f=((own, notes), (x, path)) =>
      switch (Ctx.lookup_var_named(scope, x)) {
      | Some({ name, _ }) =>
        let (own, alias) = name_path(own, path, () => Typ.temp(Var(name)));
        (
          own,
          Option.value_map(alias, ~default=notes, ~f=path =>
            [(name, Some(path), None, []), ...notes]
          ),
        );
      | None => (own, notes)
      }
    );
  let (_, notes) =
    List.fold(all, ~init=(own, notes), ~f=((own, notes), (x, named)) =>
      switch (named) {
      | Members(paths) =>
        let (own, aliases) =
          List.fold_map(
            paths,
            ~init=own,
            ~f=(own, (labels, path)) => {
              let (own, alias) =
                name_path(own, path, () =>
                  Typ.project(Typ.temp(Var(x)), labels)
                );
              (own, Option.map(alias, ~f=path => (labels, path)));
            },
          );
        switch (List.filter_opt(aliases)) {
        | [] => (own, notes)
        | aliases => (own, [(x, None, None, aliases), ...notes])
        };
      | Module(_)
      | Parts(_)
      | Nothing => (own, notes)
      }
    );
  Ctx.note_modules(notes, scope);
};
