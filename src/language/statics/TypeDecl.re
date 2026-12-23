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

let bind_params = (ctx: Ctx.t, params: list(TPat.t)): Ctx.t =>
  List.fold_left(params, ~init=ctx, ~f=(ctx, param) =>
    switch (TPat.tyvar_of_utpat(param)) {
    | Some(name) when !Ctx.is_base_typ(name) =>
      Typ.bind_named(ctx, ~name, param, Abstract)
    | Some(_)
    | None => ctx
    }
  );

/* The name a declaration's head binds, the type pattern that binds it, and
   the head's parameters. */
let head_of = (tpat: TPat.t): option((TyVar.t, TPat.t, list(TPat.t))) => {
  let tpat = TPat.unwrap_parens(tpat);
  switch (tpat.term) {
  | Var(written) => Some((written, tpat, []))
  | Param(head, params) =>
    let head = TPat.unwrap_parens(head);
    TPat.head_name_of(head)
    |> Option.map(~f=written => (written, head, params));
  | Tuple(_)
  | Parens(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };
};

let resolve = (ctx: Ctx.t, tpat: TPat.t, def: Typ.t): option(t) =>
  head_of(tpat)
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
             let (ctx, p) = Typ.bind_tpat_abstract(~skip_base=true, ctx, p);
             (ctx, [p, ...acc]);
           },
         );
       let params = List.rev(rev_params);
       let def = Typ.resolve_vars(ctx_def, def);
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
       let typ_fun =
         switch (params) {
         | [] => body
         | [param] => TypAbs(param, body) |> Typ.temp
         | [_, ..._] => TypAbs(TPat.fresh(Tuple(params)), body) |> Typ.temp
         };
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

let bind_item = (ctx: Ctx.t, tpat: TPat.t, def: Typ.t): Ctx.t =>
  switch (resolve(ctx, tpat, def)) {
  | Some(decl) when !Ctx.is_base_typ(decl.written) => bind(ctx, decl)
  | Some(_)
  | None => ctx
  };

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
               : ConstructorMap.map(
                   Option.map(~f=Typ.subst(ty, binder)),
                   ctrs,
                 ),
           );
         });
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | ExplicitNonlabel
    | Var(_)
    | Parens(_)
    | Projector(_)
    | ProdProjection(_)
    | List(_)
    | Arrow(_)
    | TupLabel(_)
    | ProdExtension(_)
    | Prod(_)
    | Poly(_)
    | ProofOf(_)
    | Sig(_)
    | TypTuple(_)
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
