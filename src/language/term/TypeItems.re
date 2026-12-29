/* The lexical scope of the type lines of one module or signature. A
   name's first definition also applies before it. Later definitions
   shadow in order. Value lines never use this extension of the scope. */
type item = {
  tp: TPat.t,
  head: TPat.t,
  params: list(TPat.t),
  def: TermBase.Typ.t,
  written: TyVar.t,
  name: TyVar.t,
};

type scope = Ctx.TyVarMap.t(item);
type definitions = list((TPat.t, TermBase.Typ.t));

let of_pair = ((tp, def)) =>
  Option.bind(TPat.alias_head(tp), ~f=((written, head, params)) =>
    Ctx.is_base_typ(written)
      ? None
      : Some({
          tp,
          head,
          params,
          def,
          written,
          name: TyVar.named_at(written, TPat.rep_id(head)),
        })
  );

let of_signature = items =>
  List.filter_map(Sig.declarations(items), ~f=((item, declares)) =>
    switch (item.term, declares) {
    | (SigType(tp, def), Some(_)) => Some((tp, def))
    | _ => None
    }
  );

let of_module = items =>
  List.filter_map(items, ~f=(item: TermBase.Mod.t) =>
    switch (item.term) {
    | ModType(tp, def) => Some((tp, def))
    | _ => None
    }
  );

let add = (scope, item) =>
  Ctx.TyVarMap.set(scope, ~key=item.written, ~data=item)
  |> Ctx.TyVarMap.set(~key=item.name, ~data=item);

/* This is the choice at an outer type of the same name. */
let forward = (_ctx: Ctx.t, items) =>
  List.fold_right(items, ~init=Ctx.TyVarMap.empty, ~f=(item, scope) =>
    add(scope, item)
  );

let heads = (ctx, defs) => {
  let items = List.filter_map(defs, ~f=of_pair);
  (items, forward(ctx, items));
};

let dependencies = (scope, { def, params, name, _ }) =>
  TypWalk.free_vars(~bound=List.concat_map(params, ~f=TPat.tyvars_of), def)
  |> List.filter_map(~f=x =>
       Ctx.TyVarMap.find(scope, x)
       |> Option.filter(~f=other => !TyVar.equal(other.name, name))
     );

let entry =
    (~kind=Ctx.Abstract, ~typ_kind=TypKind.Unknown, item): Ctx.tvar_entry => {
  name: item.name,
  in_term: item.written,
  id: TPat.rep_id(item.head),
  written_at: TPat.place_of_name(item.head),
  kind,
  typ_kind,
};

/* While resolving a signature, the type names are bound by site. In a
   proof's expression the checker still has to assign the sites. */
let in_def = (~by_site, ctx, forward, tp, def) =>
  switch (of_pair((tp, def))) {
  | None => ctx
  | Some(item) =>
    List.fold(dependencies(forward, item), ~init=ctx, ~f=(ctx, other) =>
      Option.is_some(Ctx.lookup_tvar(ctx, other.name))
        ? ctx
        : Ctx.extend_tvar(
            ctx,
            entry(
              by_site
                ? other
                : {
                  ...other,
                  name: other.written,
                },
            ),
          )
    )
  };
