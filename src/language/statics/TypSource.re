open Util;

let stamp_of = TypSourceId.of_id;

let unstamped = (ty: Typ.t): bool =>
  switch (Typ.term_of(ty)) {
  | Unknown(SynSwitch) => false
  | _ => List.is_empty(Typ.valid_ids(IdTagged.ids(ty)))
  };

let parts = (ty: Typ.t): list(Typ.t) =>
  switch (Typ.term_of(ty)) {
  | Sig(items) =>
    List.filter_map(items, ~f=(item: Sig.t) =>
      switch (item.term) {
      | SigType(_, t)
      | SigLet({ term: Asc(_, t), _ }) => Some(t)
      | SigModule(mp) => MPat.parts(mp).typ
      | SigLet(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => None
      }
    )
  | _ => TypWalk.parts(ty)
  };

let label_ids = (ty: Typ.t): list(Id.t) =>
  switch (Typ.term_of(ty)) {
  | Prod(entries) =>
    List.concat_map(entries, ~f=entry =>
      switch (entry) {
      | Grammar.Labeled(eq, label, _) => eq.ids @ IdTagged.ids(label)
      | Unlabeled(_) => []
      }
    )
  | _ => []
  };

let map_parts = (f: Typ.t => Typ.t, ty: Typ.t): Typ.t =>
  switch (Typ.term_of(ty)) {
  | Sig(_) =>
    Typ.map_term(
      ~f_typ=
        (continue, node) =>
          phys_equal(node, ty) ? continue(node) : f(node),
      ty,
    )
  | _ => TypWalk.map_parts(f, ty)
  };

let unstamped_label = (label: Label.t): bool =>
  List.is_empty(Typ.valid_ids(IdTagged.ids(label)));

let has_unstamped_label = (ty: Typ.t): bool =>
  switch (Typ.term_of(ty)) {
  | Prod(entries) =>
    List.exists(entries, ~f=entry =>
      switch (entry) {
      | Grammar.Labeled(_, label, _) => unstamped_label(label)
      | Unlabeled(_) => false
      }
    )
  | _ => false
  };

let stamp_labels = (ids: list(Id.t), ty: Typ.t): Typ.t =>
  switch (Typ.term_of(ty)) {
  | Prod(entries) when has_unstamped_label(ty) => {
      ...ty,
      term:
        Prod(
          List.map(entries, ~f=entry =>
            switch (entry) {
            | Grammar.Labeled(eq, label, ty) when unstamped_label(label) =>
              Grammar.Labeled(
                eq,
                {
                  ...label,
                  annotation: {
                    ...label.annotation,
                    ids,
                  },
                },
                ty,
              )
            | Labeled(_)
            | Unlabeled(_) => entry
            }
          ),
        ),
    }
  | _ => ty
  };

let fully_stamped: Typ.t => bool = {
  let known = ObjectTable.create();
  let rec go = (ty: Typ.t) =>
    switch (ty.term) {
    | Atom(_)
    | Var(_)
    | Unknown(_)
    | Label(_) => !unstamped(ty)
    | _ =>
      ObjectTable.find_or_add(known, ty, () =>
        !unstamped(ty)
        && !has_unstamped_label(ty)
        && List.for_all(parts(ty), ~f=go)
      )
    };
  go;
};

let stamp = (ids: list(Id.t), ty: Typ.t): Typ.t =>
  switch (Typ.valid_ids(ids)) {
  | [] => ty
  | ids =>
    let visits = TypWalk.visits();
    let rec go = ty =>
      fully_stamped(ty)
        ? ty
        : TypWalk.visit(
            visits,
            ty,
            () => {
              let below = map_parts(go, ty) |> stamp_labels(ids);
              unstamped(ty) ? Typ.with_ids(ids, below) : below;
            },
          );
    go(ty);
  };

let stamp_at = (id: Id.t, ty: Typ.t): Typ.t => stamp([stamp_of(id)], ty);

let stamp_both = (id: Id.t, ty1: Typ.t, ty2: Typ.t): (Typ.t, Typ.t) => {
  let stamped = stamp_at(id, ty1);
  (stamped, phys_equal(ty1, ty2) ? stamped : stamp_at(id, ty2));
};

let unsourced = (ty: Typ.t): Typ.t => {
  let visits = TypWalk.visits();
  let rec go = ty =>
    TypWalk.visit(visits, ty, () =>
      Typ.with_ids([Id.invalid], map_parts(go, ty))
    );
  go(ty);
};

let written_in = (written: Id.Map.t(Id.t), key: Id.t, tp: TPat.t, body: Id.t) =>
  List.fold(
    [key, ...List.map(TPat.binders_of(tp), ~f=TPat.rep_id)],
    ~init=written,
    ~f=(written, key) =>
    Id.Map.set(written, ~key, ~data=body)
  );

type lookup = {
  nodes: list(Id.t) => list(Id.t),
  written: list(Id.t) => list(Id.t),
};

let distinct = (ids: list(Id.t)): list(Id.t) =>
  List.fold_right(ids, ~init=[], ~f=(id, acc) =>
    List.mem(acc, id, ~equal=Id.equal) ? acc : [id, ...acc]
  )
  |> Typ.valid_ids;

let lookup_in = (map: StaticsBase.Map.t): lookup => {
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
        | InfoExp({ user_term: { term: TypFun(_, body, _), _ }, _ })
            when Id.is_implicit(key) =>
          Id.Map.set(acc, ~key, ~data=Exp.rep_id(body))
        | InfoExp({ user_term: { term: Let(p, _, _), _ }, _ })
            when Option.is_some(FunctionSugar.detect(p)) =>
          List.fold(
            FunctionSugar.surface_of(p), ~init=acc, ~f=(acc, (id, ap)) =>
            Id.Map.set(acc, ~key=id, ~data=ap)
          )
        | InfoExp({ user_term: { term: Module(items), _ }, _ }) =>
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
  let implied =
    lazy(
      Id.Map.fold(map, ~init=Lazy.force(surface), ~f=(~key, ~data, acc) =>
        switch (data) {
        | InfoExp({ user_term: { term: TypFun(tp, body, _), _ }, _ })
            when Id.is_implicit(key) =>
          written_in(acc, key, tp, Exp.rep_id(body))
        | InfoTyp({ user_term: { term: Poly(tp, body), _ }, _ })
            when Id.is_implicit(key) =>
          written_in(acc, key, tp, Typ.rep_id(body))
        | _ => acc
        }
      )
    );
  let rec to_written = id =>
    switch (Id.Map.find(Lazy.force(implied), id)) {
    | Some(written) when !Id.equal(written, id) => to_written(written)
    | _ => id
    };
  let own = (ids, place) =>
    Typ.valid_ids(ids)
    |> List.filter_map(~f=id =>
         switch (Id.Map.find(Lazy.force(stamped), id)) {
         | Some(key) => Some(key)
         | None => Id.Map.mem(map, id) ? Some(id) : None
         }
       )
    |> List.map(~f=place)
    |> List.filter_map(~f=id =>
         Option.map(Id.Map.find(map, id), ~f=StaticsBase.Info.id_of)
       )
    |> distinct;
  {
    nodes: ids =>
      own(ids, id =>
        Option.value(Id.Map.find(Lazy.force(surface), id), ~default=id)
      ),
    written: ids => own(ids, to_written),
  };
};

let recent: ref(list((StaticsBase.Map.t, lookup))) = ref([]);

let lookup = (map: StaticsBase.Map.t): lookup =>
  switch (List.find(recent^, ~f=((m, _)) => phys_equal(m, map))) {
  | Some((_, found)) => found
  | None =>
    let found = lookup_in(map);
    recent := List.take([(map, found), ...recent^], 4);
    found;
  };

let sources = (map: StaticsBase.Map.t): (list(Id.t) => list(Id.t)) =>
  lookup(map).written;

let nodes = (map: StaticsBase.Map.t): (list(Id.t) => list(Id.t)) =>
  lookup(map).nodes;

let marks = (sources: list(Id.t)): Id.Set.t =>
  List.fold(sources, ~init=Id.Set.empty, ~f=(acc, id) =>
    Id.Set.add(Id.Set.add(acc, id), stamp_of(id))
  );

let mentions = (marked: Id.Set.t): (Typ.t => bool) => {
  let known = ObjectTable.create();
  let rec go = ty =>
    ObjectTable.find_or_add(known, ty, () =>
      switch (Typ.term_of(ty)) {
      | Parens(t)
      | Projector(_, t) => go(t)
      | _ =>
        List.exists(IdTagged.ids(ty) @ label_ids(ty), ~f=id =>
          Id.Set.mem(marked, id)
        )
        || List.exists(parts(ty), ~f=go)
      }
    );
  go;
};

let recorded_types: Info.t => list(Typ.t) =
  fun
  | InfoExp({ ana, syn_ty, elab_syn_ty, _ }) => [ana, syn_ty, elab_syn_ty]
  | InfoPat({ ana, syn_ty, ty, _ }) => [ana, syn_ty, ty]
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | InfoHyp(_)
  | InfoDrv(_)
  | Secondary(_) => [];

let is_source = (map: StaticsBase.Map.t, id: Id.t): bool =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoTyp({ user_term: { term: Parens(_) | Projector(_), _ }, _ })) =>
    false
  | Some(InfoTyp(_)) => true
  | Some(_) =>
    let mentions = mentions(marks([id]));
    Id.Map.exists(map, ~f=info =>
      List.exists(recorded_types(info), ~f=mentions)
    );
  | None => false
  };

let binder_of = (map: StaticsBase.Map.t, id: Id.t): option(Id.t) =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoExp({ user_term: { term: Var(x), _ }, ctx, _ })) =>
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
  | Some(InfoPat({ ancestors, _ })) =>
    switch (
      List.find_map(ancestors, ~f=id =>
        switch (Id.Map.find(map, id)) {
        | Some(InfoExp(info)) => Some(info)
        | _ => None
        }
      )
    ) {
    | Some({ user_term: { term: Let(p, def, _), _ }, _ })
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
