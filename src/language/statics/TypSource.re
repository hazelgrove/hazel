open Util;

let stamp_of = (id: Id.t): Id.t => Id.derive(~salt="type source", id);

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
  | ProofOf(_)
  | Sig(_) => []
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

let sources = (map: StaticsBase.Map.t, ids: list(Id.t)): list(Id.t) => {
  let ids = Typ.valid_ids(ids);
  let stamped =
    lazy(
      Id.Map.fold(
        (id, _, acc) => Id.Map.add(stamp_of(id), id, acc),
        map,
        Id.Map.empty,
      )
    );
  List.filter_map(ids, ~f=id =>
    Id.Map.mem(id, map)
      ? Some(id) : Id.Map.find_opt(id, Lazy.force(stamped))
  )
  |> List.filter_map(~f=id =>
       Option.map(Id.Map.find_opt(id, map), ~f=StaticsBase.Info.id_of)
     )
  |> List.fold_right(~init=[], ~f=(id, acc) =>
       List.mem(acc, id, ~equal=Id.equal) ? acc : [id, ...acc]
     )
  |> Typ.valid_ids;
};

let marks = (sources: list(Id.t)): Id.Set.t =>
  List.fold(sources, ~init=Id.Set.empty, ~f=(acc, id) =>
    acc |> Id.Set.add(id) |> Id.Set.add(stamp_of(id))
  );

let rec mentions = (marked: Id.Set.t, ty: Typ.t): bool =>
  List.exists(IdTagged.ids(ty), ~f=id => Id.Set.mem(id, marked))
  || List.exists(parts(ty), ~f=mentions(marked));

let is_source = (map: StaticsBase.Map.t, id: Id.t): bool =>
  switch (Id.Map.find_opt(id, map)) {
  | Some(InfoTyp(_)) => true
  | Some(InfoExp({ty, _}))
  | Some(InfoPat({ty, _})) => mentions(marks([id]), ty)
  | _ => false
  };

let rec strip_parens = (e: Exp.t): Exp.t =>
  switch (e.term) {
  | Parens(e) => strip_parens(e)
  | _ => e
  };

let binder_of = (map: StaticsBase.Map.t, id: Id.t): option(Id.t) =>
  switch (Id.Map.find_opt(id, map)) {
  | Some(InfoExp({user_term: {term: Var(x), _}, ctx, _})) =>
    Ctx.lookup_var(ctx, x)
    |> Option.bind(~f=(entry: Ctx.var_entry) =>
         Id.Map.mem(entry.id, map) ? Some(entry.id) : None
       )
  | _ => None
  };

let definition_of = (map: StaticsBase.Map.t, binder: Id.t): option(Id.t) =>
  switch (Id.Map.find_opt(binder, map)) {
  | Some(InfoPat({ancestors, _})) =>
    switch (
      List.find(ancestors, ~f=id => !Id.equal(id, binder))
      |> Option.bind(~f=parent => Id.Map.find_opt(parent, map))
    ) {
    | Some(InfoExp({user_term: {term: Let(p, def, _), _}, _}))
        when Id.equal(Pat.rep_id(p), binder) =>
      Some(Exp.rep_id(strip_parens(def)))
    | _ => None
    }
  | _ => None
  };

let binders = (map: StaticsBase.Map.t, focus: Id.t): list(Id.t) => {
  let rec go = (seen, id) =>
    switch (binder_of(map, id)) {
    | Some(binder) when !List.mem(seen, binder, ~equal=Id.equal) =>
      let next =
        switch (definition_of(map, binder)) {
        | Some(def) => go([binder, ...seen], def)
        | None => []
        };
      [binder, ...next];
    | _ => []
    };
  go([], focus);
};

let stamp_below = (ancestors: list(Id.t), ty: Typ.t): Typ.t =>
  switch (ancestors) {
  | [parent, ..._] => stamp_at(parent, ty)
  | [] => ty
  };
