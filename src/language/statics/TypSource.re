open Util;

let stamp_of = TypSourceId.of_id;

let unstamped = (ty: Typ.t): bool =>
  switch (Typ.term_of(ty)) {
  | Unknown(SynSwitch) => false
  | _ => List.is_empty(Typ.valid_ids(IdTagged.ids(ty)))
  };

let parts = (ty: Typ.t): list(Typ.t) =>
  switch (Typ.term_of(ty)) {
  | List(t)
  | Parens(t)
  | Projector(_, t)
  | Rec(_, t)
  | Poly(_, t) => [t]
  | Arrow(t1, t2)
  | TupLabel(t1, t2)
  | ProdProjection(t1, t2)
  | ProdExtension(t1, t2) => [t1, t2]
  | Prod(ts) => ts
  | Sum(variants) =>
    List.filter_map(
      variants,
      ~f=
        fun
        | ConstructorMap.Variant(_, _, payload) => payload
        | BadEntry(t) => Some(t),
    )
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | ExplicitNonlabel
  | Label(_)
  | ProofOf(_) => []
  | Sig(items) =>
    List.filter_map(items, ~f=(item: Sig.t) =>
      switch (item.term) {
      | SigType(_, t)
      | SigLet({term: Asc(_, t), _}) => Some(t)
      | SigLet(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => None
      }
    )
  };

let rec fully_stamped = (ty: Typ.t): bool =>
  !unstamped(ty) && List.for_all(parts(ty), ~f=fully_stamped);

let stamp = (ids: list(Id.t), ty: Typ.t): Typ.t =>
  switch (Typ.valid_ids(ids)) {
  | [] => ty
  | _ when fully_stamped(ty) => ty
  | ids =>
    let f = (continue, node: Typ.t) =>
      continue(
        unstamped(node)
          ? {
            ...node,
            annotation: {
              ...node.annotation,
              ids,
            },
          }
          : node,
      );
    Typ.map_term(~f_typ=f, ty);
  };

let stamp_at = (id: Id.t, ty: Typ.t): Typ.t => stamp([stamp_of(id)], ty);

let unsourced = (ty: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=
      (continue, node: Typ.t) =>
        continue({
          ...node,
          annotation: {
            ...node.annotation,
            ids: [Id.invalid],
          },
        }),
    ty,
  );

let descendant = (ancestor: Typ.t, term: Typ.term): Typ.t =>
  Typ.temp(term) |> Typ.with_sources_of(ancestor);

let sources = (map: StaticsBase.Map.t): (list(Id.t) => list(Id.t)) => {
  let stamped =
    lazy(
      Id.Map.fold(map, ~init=Id.Map.empty, ~f=(~key, ~data as _, acc) =>
        Id.Map.set(acc, ~key=stamp_of(key), ~data=key)
      )
    );
  let surface =
    lazy(
      Id.Map.fold(map, ~init=Id.Map.empty, ~f=(~key, ~data, acc) =>
        switch (data) {
        | InfoExp({user_term: {term: Let(p, _, _), _}, _})
            when Option.is_some(FunctionSugar.detect(p)) =>
          List.fold(
            FunctionSugar.surface_of(p), ~init=acc, ~f=(acc, (id, ap)) =>
            Id.Map.set(acc, ~key=id, ~data=ap)
          )
        | InfoExp({user_term: {term: Module(items), _}, _}) =>
          List.fold(
            ModuleHelpers.export_surface(~module_id=key, items),
            ~init=acc,
            ~f=(acc, (id, binder)) =>
            Id.Map.set(acc, ~key=id, ~data=binder)
          )
        | _ => acc
        }
      )
    );
  ids =>
    Typ.valid_ids(ids)
    |> List.filter_map(~f=id =>
         switch (Id.Map.find(Lazy.force(stamped), id)) {
         | Some(key) => Some(key)
         | None => Id.Map.mem(map, id) ? Some(id) : None
         }
       )
    |> List.map(~f=id =>
         Option.value(Id.Map.find(Lazy.force(surface), id), ~default=id)
       )
    |> List.filter_map(~f=id =>
         Option.map(Id.Map.find(map, id), ~f=StaticsBase.Info.id_of)
       )
    |> List.fold_right(~init=[], ~f=(id, acc) =>
         List.mem(acc, id, ~equal=Id.equal) ? acc : [id, ...acc]
       )
    |> Typ.valid_ids;
};

let marks = (sources: list(Id.t)): Id.Set.t =>
  List.fold(sources, ~init=Id.Set.empty, ~f=(acc, id) =>
    Id.Set.add(Id.Set.add(acc, id), stamp_of(id))
  );

let rec mentions = (marked: Id.Set.t, ty: Typ.t): bool =>
  switch (Typ.term_of(ty)) {
  | Parens(t)
  | Projector(_, t) => mentions(marked, t)
  | _ =>
    List.exists(IdTagged.ids(ty), ~f=id => Id.Set.mem(marked, id))
    || List.exists(parts(ty), ~f=mentions(marked))
  };

let recorded_types: Info.t => list(Typ.t) =
  fun
  | InfoExp({ana, syn_ty, elab_syn_ty, _}) => [ana, syn_ty, elab_syn_ty]
  | InfoPat({ana, syn_ty, elab_syn_ty, ty, _}) => [
      ana,
      syn_ty,
      elab_syn_ty,
      ty,
    ]
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoMPat(_)
  | InfoDrv(_)
  | Secondary(_) => [];

let is_source = (map: StaticsBase.Map.t, id: Id.t): bool =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoTyp({user_term: {term: Parens(_) | Projector(_), _}, _})) =>
    false
  | Some(InfoTyp(_)) => true
  | Some(_) =>
    let marked = marks([id]);
    Id.Map.exists(map, ~f=info =>
      List.exists(recorded_types(info), ~f=mentions(marked))
    );
  | None => false
  };

let binder_of = (map: StaticsBase.Map.t, id: Id.t): option(Id.t) =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoExp({user_term: {term: Var(x), _}, ctx, _})) =>
    Ctx.lookup_var(ctx, x)
    |> Option.bind(~f=(entry: Ctx.var_entry) =>
         Id.Map.mem(map, entry.id) ? Some(entry.id) : None
       )
  | _ => None
  };

let rec bound_name = (p: Pat.t): Pat.t =>
  switch (p.term) {
  | Parens(p)
  | Projector(_, p)
  | Asc(p, _) => bound_name(p)
  | _ => p
  };

let definition_of = (map: StaticsBase.Map.t, binder: Id.t): option(Id.t) =>
  switch (Id.Map.find(map, binder)) {
  | Some(InfoPat({ancestors, _})) =>
    switch (
      List.find_map(ancestors, ~f=id =>
        switch (Id.Map.find(map, id)) {
        | Some(InfoExp(info)) => Some(info)
        | _ => None
        }
      )
    ) {
    | Some({user_term: {term: Let(p, def, _), _}, _})
        when Id.equal(Pat.rep_id(bound_name(p)), binder) =>
      Some(Exp.rep_id(Exp.strip_wrappers(def)))
    | _ => None
    }
  | _ => None
  };

let rec chain = (map: StaticsBase.Map.t, seen: list(Id.t), id: Id.t) =>
  switch (binder_of(map, id)) {
  | Some(binder) when !List.mem(seen, binder, ~equal=Id.equal) =>
    chain_from(map, seen, binder)
  | _ => []
  }
and chain_from = (map: StaticsBase.Map.t, seen: list(Id.t), binder: Id.t) => [
  binder,
  ...switch (definition_of(map, binder)) {
     | Some(def) => chain(map, [binder, ...seen], def)
     | None => []
     },
];

let binders = (map: StaticsBase.Map.t, focus: Id.t): list(Id.t) =>
  chain(map, [], focus);

let binders_from = (map: StaticsBase.Map.t, binder: Id.t): list(Id.t) =>
  chain_from(map, [], binder);

let stamp_below = (ancestors: list(Id.t), ty: Typ.t): Typ.t =>
  switch (ancestors) {
  | [parent, ..._] => stamp_at(parent, ty)
  | [] => ty
  };
