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

let in_map = (map: StaticsBase.Map.t, id: Id.t): option(Id.t) =>
  Id.Map.mem(map, id) ? Some(id) : None;

let var_binder = (map, ctx: Ctx.t, x: Var.t): option(Id.t) =>
  Ctx.lookup_var(ctx, x)
  |> Option.bind(~f=(entry: Ctx.var_entry) => in_map(map, entry.id));

let declared_alias = (entry: Ctx.var_entry): option(TyVar.t) =>
  switch (Typ.term_of(entry.typ)) {
  | Var(name) => Some(name)
  | Arrow(_, result) =>
    switch (Typ.term_of(result)) {
    | Var(name) => Some(name)
    | _ => None
    }
  | _ => None
  };

let ctr_binder = (map, ctx: Ctx.t, c: string): option(Id.t) =>
  Ctx.lookup_ctr(ctx, c)
  |> Option.bind(~f=declared_alias)
  |> Option.bind(~f=Ctx.lookup_tvar_id(ctx))
  |> Option.bind(~f=in_map(map));

let tvar_binder = (map, ctx: Ctx.t, name: TyVar.t): option(Id.t) =>
  switch (Ctx.lookup_tvar_id(ctx, name) |> Option.bind(~f=in_map(map))) {
  | Some(binder) => Some(binder)
  | None => TyVar.as_written(name) |> Option.bind(~f=var_binder(map, ctx))
  };

let binder_of = (map: StaticsBase.Map.t, id: Id.t): option(Id.t) =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoExp({user_term: {term: Var(x), _}, ctx, _}))
  | Some(
      InfoExp({
        user_term: {term: Constructor(x, _), _},
        ctx,
        cls: Exp(Var),
        _,
      }),
    ) =>
    var_binder(map, ctx, x)
  | Some(InfoExp({user_term: {term: Constructor(c, _), _}, ctx, _})) =>
    ctr_binder(map, ctx, c)
  | Some(InfoTyp({user_term: {term: Var(name), _}, ctx, _})) =>
    tvar_binder(map, ctx, name)
  | _ => None
  };

let rec bound_name = (p: Pat.t): Pat.t =>
  switch (p.term) {
  | Parens(p)
  | Projector(_, p)
  | Asc(p, _) => bound_name(p)
  | _ => p
  };

let rec component = (p: Pat.t, def: Exp.t, binder: Id.t): option(Exp.t) =>
  switch (bound_name(p).term, Exp.strip_wrappers(def).term) {
  | _ when Id.equal(Pat.rep_id(bound_name(p)), binder) => Some(def)
  | (Tuple(ps), Tuple(ds)) when List.length(ps) == List.length(ds) =>
    List.zip_exn(ps, ds)
    |> List.find_map(~f=((p, d)) => component(p, d, binder))
  | _ => None
  };

let owner = (map: StaticsBase.Map.t, ancestors: list(Id.t)) =>
  List.find_map(ancestors, ~f=id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoExp(info)) => Some(info)
    | _ => None
    }
  );

let rec module_name = (mp: MPat.t): Id.t =>
  switch (mp.term) {
  | Asc(inner, _) => module_name(inner)
  | _ => MPat.rep_id(mp)
  };

let definition_of = (map: StaticsBase.Map.t, binder: Id.t): option(Id.t) =>
  switch (Id.Map.find(map, binder)) {
  | Some(InfoPat({ancestors, _}))
  | Some(InfoMPat({ancestors, _})) =>
    switch (owner(map, ancestors)) {
    | Some({user_term: {term: Let(p, def, _), _}, _}) =>
      component(p, def, binder)
      |> Option.map(~f=def => Exp.rep_id(Exp.strip_wrappers(def)))
    | Some({user_term: {term: ModuleExp(mp, def, _), _}, _})
        when Id.equal(module_name(mp), binder) =>
      Some(Exp.rep_id(Exp.strip_wrappers(def)))
    | _ => None
    }
  | Some(InfoTPat({ancestors, _})) =>
    switch (owner(map, ancestors)) {
    | Some({user_term: {term: TyAlias(tp, def, _), _}, _})
        when Id.equal(TPat.rep_id(tp), binder) =>
      Some(Typ.rep_id(Typ.strip_wrappers(def)))
    | _ => None
    }
  | _ => None
  };

let names_tpat = (tp: TPat.t, x: string): bool =>
  switch (tp.term) {
  | Var(name) =>
    Option.equal(String.equal, TyVar.as_written(name), Some(x))
  | _ => false
  };

let entry_binder =
    (map: StaticsBase.Map.t, module_binder: Id.t, x: string): option(Id.t) =>
  switch (
    definition_of(map, module_binder) |> Option.bind(~f=Id.Map.find(map))
  ) {
  | Some(InfoExp({user_term: {term: Module(items), _}, _})) =>
    List.find_map(items, ~f=(item: Mod.t) =>
      switch (item.term) {
      | ModLet(p, _)
          when
            List.mem(
              ModuleHelpers.modlet_bound_vars(p),
              x,
              ~equal=String.equal,
            ) =>
        switch (FunctionSugar.detect(p)) {
        | Some((head, _, _)) => in_map(map, Pat.rep_id(head))
        | None =>
          in_map(map, Pat.rep_id(ModuleHelpers.pat_for_bound_name(x, p)))
        }
      | ModType(tp, _) when names_tpat(tp, x) =>
        in_map(map, TPat.rep_id(tp))
      | ModuleMod(mp, _)
          when List.mem(MPat.names(mp), x, ~equal=String.equal) =>
        in_map(map, MPat.rep_id(mp))
      | _ => None
      }
    )
  | _ => None
  };

let rec typfun_binders = (k: int, e: Exp.t): list(Id.t) =>
  switch (Exp.strip_wrappers(e).term) {
  | TypFun(tp, body, _) when k > 0 => [
      TPat.rep_id(tp),
      ...typfun_binders(k - 1, body),
    ]
  | _ => []
  };

let rec type_args = (e: Exp.t): (Exp.t, int) =>
  switch (Exp.strip_wrappers(e).term) {
  | TypAp(f, _) =>
    let (head, k) = type_args(f);
    (head, k + 1);
  | _ => (e, 0)
  };

let definition_exp = (map: StaticsBase.Map.t, binder: Id.t): option(Exp.t) =>
  switch (definition_of(map, binder) |> Option.bind(~f=Id.Map.find(map))) {
  | Some(InfoExp({user_term, _})) => Some(user_term)
  | _ => None
  };

let rec chain = (map: StaticsBase.Map.t, seen: list(Id.t), id: Id.t) =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoExp({user_term: {term: Dot(m, label), _}, _})) =>
    projection(map, seen, Exp.rep_id(m), exp_label(label))
  | Some(InfoTyp({user_term: {term: ProdProjection(m, label), _}, _})) =>
    projection(map, seen, Typ.rep_id(m), typ_label(label))
  | Some(InfoExp({user_term: {term: TypAp(_), _} as e, _})) =>
    let (head, k) = type_args(e);
    let fn = chain(map, seen, Exp.rep_id(head));
    let tpats =
      List.find_map(fn, ~f=binder =>
        switch (definition_exp(map, binder)) {
        | Some(def) =>
          switch (typfun_binders(k, def)) {
          | [] => None
          | tpats => Some(tpats)
          }
        | None => None
        }
      )
      |> Option.value(~default=[])
      |> List.filter(~f=tp => Id.Map.mem(map, tp));
    List.rev(tpats) @ fn;
  | _ =>
    switch (binder_of(map, id)) {
    | Some(binder) when !List.mem(seen, binder, ~equal=Id.equal) =>
      chain_from(map, seen, binder)
    | _ => []
    }
  }
and projection = (map, seen, module_id: Id.t, name: option(string)) => {
  let outer = chain(map, seen, module_id);
  let inner =
    switch (name) {
    | Some(x) =>
      List.find_map(outer, ~f=m => entry_binder(map, m, x))
      |> Option.filter(~f=entry => !List.mem(seen, entry, ~equal=Id.equal))
      |> Option.value_map(~default=[], ~f=chain_from(map, outer @ seen))
    | None => []
    };
  inner @ outer;
}
and chain_from = (map: StaticsBase.Map.t, seen: list(Id.t), binder: Id.t) => [
  binder,
  ...switch (definition_of(map, binder)) {
     | Some(def) => chain(map, [binder, ...seen], def)
     | None => []
     },
]
and exp_label = (label: Exp.t): option(string) =>
  switch (Exp.strip_wrappers(label).term) {
  | Var(x)
  | Label(x) => Some(x)
  | _ => None
  }
and typ_label = (label: Typ.t): option(string) =>
  switch (Typ.strip_wrappers(label).term) {
  | Label(x) => Some(x)
  | Var(name) => TyVar.as_written(name)
  | _ => None
  };

let binders = (map: StaticsBase.Map.t, focus: Id.t): list(Id.t) =>
  chain(map, [], focus);

let binders_from = (map: StaticsBase.Map.t, binder: Id.t): list(Id.t) =>
  chain_from(map, [], binder);

let binder_name = (map: StaticsBase.Map.t, id: Id.t): option(string) =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoPat({user_term: {term: Var(x), _}, _}))
  | Some(InfoMPat({user_term: {term: Var(x), _}, _})) => Some(x)
  | Some(InfoTPat({user_term: {term: Var(name), _}, _})) =>
    TyVar.as_written(name)
  | _ => None
  };

let stamp_below = (ancestors: list(Id.t), ty: Typ.t): Typ.t =>
  switch (ancestors) {
  | [parent, ..._] => stamp_at(parent, ty)
  | [] => ty
  };
