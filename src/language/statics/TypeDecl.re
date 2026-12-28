type t = {
  written: TyVar.t,
  name: TyVar.t,
  binder: TPat.t,
  params: list(TPat.t),
  def: Typ.t,
  kind: TypKind.t,
  meaning: Typ.alias_def,
  needs_entries_of_itself: Lazy.t(list((Typ.t, Typ.t))),
  typ: Typ.t,
  inside: Typ.t,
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
    /* Erasing a bad application can remove the only reference to self.
       The written callee still needs the alias to explain that error. */
    | Plain
        when
          !List.mem(Typ.free_vars(decl.def), decl.name, ~equal=TyVar.equal) =>
      bind(~kind=Abstract, ctx, decl)
    | Plain
    | Recursive(_) => bind(~kind=Singleton(decl.inside), ctx, decl)
    },
    decl.params,
  );

/* Reduce just far enough to know the shape of the definition, while its
   name is still abstract. Only a demand for its own entries blocks it.
   In particular, (a=A.b) already has a shape, while (a=A.b).a needs A.
   A type function has the shape of its body: `type A = abs q -> A(q).b` is
   `type A(q) = A(q).b`. */
let needs_entries_of_itself = (ctx, name, body) => {
  let operands = ref([]);
  let on_variable = ((x, ty, written)) =>
    if (TyVar.equal(name, x)) {
      operands := [(ty, written), ...operands^];
    };
  let rec go = (ctx, ty) => {
    let ty = Typ.weak_head_normalize(~on_variable, ctx, ty);
    switch (Typ.term_of(ty)) {
    | Rec(params, body)
    | TypAbs(params, body) =>
      let (ctx, _, body) = Typ.under_binder(ctx, params, body);
      go(ctx, body);
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_)
    | Deferral
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Poly(_)
    | TypParamAp(_)
    | TypTuple(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_) => ()
    };
  };
  go(ctx, body);
  operands^;
};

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
       let (inside, body) =
         Kinding.recursive_body(ctx_def, binder, params, kind, def);
       let typ_fun = Typ.type_function(params, body);
       let meaning = Typ.recursive_def(binder, typ_fun);
       let (typ, needs_entries_of_itself) =
         switch (meaning) {
         | Plain => (typ_fun, lazy([]))
         | Recursive(typ_rec) => (
             typ_rec,
             lazy(needs_entries_of_itself(ctx_def, name, body)),
           )
         };
       let typ = Typ.unbound_to_unknown(ctx, typ);
       {
         written,
         name,
         binder,
         params,
         def,
         kind,
         meaning,
         needs_entries_of_itself,
         typ,
         inside:
           phys_equal(inside, body)
             ? typ
             : Typ.unbound_to_unknown(
                 ctx,
                 Typ.temp(Rec(binder, Typ.type_function(params, inside))),
               ),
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
