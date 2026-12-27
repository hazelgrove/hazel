type t = {
  written: TyVar.t,
  name: TyVar.t,
  binder: TPat.t,
  params: list(TPat.t),
  def: Typ.t,
  kind: TypKind.t,
  meaning: Typ.alias_def,
  typ: Typ.t,
};

let bind = (~kind as binding=?, ctx: Ctx.t, decl: t): Ctx.t =>
  Typ.bind_named(
    ctx,
    ~name=decl.name,
    ~typ_kind=decl.kind,
    decl.binder,
    Option.value(binding, ~default=Ctx.Singleton(decl.typ)),
  );

let bind_params = Typ.bind_binders(~skip_base=true);

let bind_in_def = (ctx: Ctx.t, decl: t): Ctx.t =>
  bind_params(
    switch (decl.meaning) {
    | Plain => bind(~kind=Abstract, ctx, decl)
    | Recursive(_) => bind(ctx, decl)
    },
    decl.params,
  );

let resolve = (ctx: Ctx.t, tpat: TPat.t, def: Typ.t): option(t) =>
  TPat.head_of(tpat)
  |> Option.map(~f=((written, head, params)) => {
       /* The definition may refer to the alias itself and to the head's
          parameters. Both are bound before the definition is resolved, so
          that it names them, and not outer types of their names. */
       let (ctx_self, name, binder) =
         Typ.bind_tvar(
           ctx,
           ~name=written,
           ~typ_kind=TypKind.Unknown,
           head,
           Abstract,
         );
       let (ctx_def, rev_params) =
         List.fold_left(
           params,
           ~init=(ctx_self, []),
           ~f=((ctx, acc), p) => {
             let (ctx, p) =
               Typ.bind_tpat_abstract(~site=false, ~skip_base=true, ctx, p);
             (ctx, [p, ...acc]);
           },
         );
       let params = List.rev(rev_params);
       let def = ImplicitQuantification.resolve_written(ctx_def, def);
       let def_kind = Kinding.kind_of_typ(ctx_def, def);
       let kind =
         switch (params) {
         | [] => def_kind
         | [_, ..._] =>
           TypKind.arrows(List.map(params, ~f=_ => TypKind.Type), def_kind)
         };
       /* The definition's kind errors are judged with the alias at the kind
          just found, not at the unknown one. */
       let ctx_def =
         bind_params(
           Typ.bind_named(ctx, ~name, ~typ_kind=kind, binder, Abstract),
           params,
         );
       let body =
         Kinding.erase_kind_errors(
           ~any_kind=true,
           ~own=[name],
           ctx_def,
           def,
         );
       let typ_fun = Typ.type_function(params, body);
       let meaning = Typ.recursive_def(binder, typ_fun);
       let typ =
         switch (meaning) {
         | Plain => typ_fun
         | Recursive(typ_rec) => typ_rec
         };
       {
         written,
         name,
         binder,
         params,
         def,
         kind,
         meaning,
         typ: Typ.unbound_to_unknown(ctx, typ),
       };
     });

/* The constructors, each with its argument type, and the groups of
   parameters that quantify them. Every binder on the way is abstract in ctx,
   so a definition that leads back to itself ends at a variable. */
let constructors =
    (ctx: Ctx.t, decl: t): option((list(list(TPat.t)), Typ.sum_map)) => {
  let rec go = (ctx: Ctx.t, ty: Typ.t) => {
    let ty = Typ.weak_head_normalize(~apply=false, ctx, ty);
    switch (Typ.term_of(ty)) {
    | Sum(ctrs) => Some(([], ctrs))
    | TypAbs(params, body) =>
      let (ctx, params, body) = Typ.under_binder(ctx, params, body);
      go(ctx, body)
      |> Option.map(~f=((groups, ctrs)) =>
           ([TPat.binders_of(params), ...groups], ctrs)
         );
    | Rec(binder, body) =>
      let (ctx, binder, body) = Typ.under_binder(ctx, binder, body);
      go(ctx, body)
      |> Option.map(~f=((groups, ctrs)) => {
           /* A family's own constructors refer to it by its name, which is
              in scope wherever they are. */
           let by_name =
             !List.is_empty(groups)
             && Id.equal(TPat.rep_id(binder), TPat.rep_id(decl.binder));
           (
             groups,
             by_name
               ? ctrs
               : ConstructorMap.map_preserving(Typ.subst(ty, binder), ctrs),
           );
         });
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Deferral
    | Var(_)
    | Parens(_)
    | Projector(_)
    | ProdProjection(_)
    | List(_)
    | Arrow(_)
    | ProdExtension(_)
    | Prod(_)
    | Poly(_)
    | ProofOf(_)
    | Sig(_)
    | TypTuple(_)
    /* Not reached for Parens and Projector: normalizing has gone through
       them. */
    | TypParamAp(_) => None
    };
  };
  go(ctx, decl.typ);
};

let bind_constructors = (ctx: Ctx.t, decl: t): Ctx.t =>
  switch (constructors(ctx, decl)) {
  | Some((param_groups, ctrs)) =>
    Ctx.add_ctrs_with_params(ctx, decl.name, param_groups, ctrs)
  | None => ctx
  };

/* [ty] with each entry that is taken out of a tuple written there in place of
   the projection: `(a=A.b).a` is `A.b`. No name is followed, so this ends, and
   what is left of [ty] keeps its ids. */
let rec take_written_entries = (ty: Typ.t): Typ.t => {
  let (term, rewrap) = Typ.unwrap(ty);
  let unknown: Typ.t = Unknown(Internal) |> Typ.temp;
  switch (term) {
  | Parens(ty)
  | Projector(_, ty) => take_written_entries(ty)
  | ProdProjection(tuple, label) =>
    let tuple = take_written_entries(tuple);
    switch (Typ.tuple_type(tuple)) {
    | Entries(entries) =>
      Option.bind(Label.name(label), ~f=Typ.project_type(entries))
      |> Option.value_map(~default=unknown, ~f=take_written_entries)
    | MayBeTuple
    | NoTuple => ProdProjection(tuple, label) |> rewrap
    };
  | ProdExtension(ty1, ty2) =>
    let ty1 = take_written_entries(ty1);
    let ty2 = take_written_entries(ty2);
    switch (Typ.tuple_type(ty1), Typ.tuple_type(ty2)) {
    | (Entries(entries1), Entries(entries2)) =>
      Typ.product_extension(entries1, entries2)
      |> Option.value(~default=unknown)
    | (Entries(_) | MayBeTuple | NoTuple, _) =>
      ProdExtension(ty1, ty2) |> rewrap
    };
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Deferral
  | Var(_)
  | TypParamAp(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypTuple(_)
  | ProofOf(_)
  | Sig(_) => ty
  };
};

let needs_entries_of_itself = (decl: t): list(Typ.t) => {
  let rec go = (~taken, ty: Typ.t) =>
    switch (Typ.term_of(ty)) {
    | Parens(ty)
    | Projector(_, ty) => go(~taken, ty)
    | ProdProjection(ty, _) => go(~taken=true, ty)
    | ProdExtension(ty1, ty2) => go(~taken=true, ty1) @ go(~taken=true, ty2)
    | Var(name) => taken && TyVar.equal(name, decl.name) ? [ty] : []
    | TypParamAp(fn, _) => List.is_empty(go(~taken, fn)) ? [] : [ty]
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Deferral
    | List(_)
    | Arrow(_)
    | Prod(_)
    | Sum(_)
    | Rec(_)
    | Poly(_)
    | TypAbs(_)
    | TypTuple(_)
    | ProofOf(_)
    | Sig(_) => []
    };
  go(~taken=false, take_written_entries(decl.def));
};

let bind_sig_item = (ctx: Ctx.t, item: Sig.t): Ctx.t =>
  switch (item.term) {
  | SigType(tpat, def) =>
    switch (resolve(ctx, tpat, def)) {
    | Some(decl) when !Ctx.is_base_typ(decl.written) => bind(ctx, decl)
    | Some(_)
    | None => ctx
    }
  | SigLet(_)
  | SigModule(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => ctx
  };
