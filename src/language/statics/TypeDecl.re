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

/* An outer alias written like a type member of a signature, spelled out in the
   type [ty] of an item, as its name would read as the member's there. [siblings]
   are the members declared before the item, whose names stay. */
let without_lookalikes =
    (
      ctx: Ctx.t,
      ~members: list(string),
      ~siblings: list((TyVar.t, string)),
      ty: Typ.t,
    )
    : Typ.t => {
  let rec go = (ty: Typ.t): Typ.t => {
    let lookalike =
      List.find_map(Typ.free_vars(ty), ~f=x =>
        List.mem(members, TyVar.written(x), ~equal=String.equal)
        && !List.Assoc.mem(siblings, x, ~equal=TyVar.equal)
        && Ctx.is_alias(ctx, x)
          ? Ctx.lookup_alias(ctx, x) |> Option.map(~f=def => (x, def)) : None
      );
    switch (lookalike) {
    /* An alias is defined by older ones, so this ends. */
    | Some((x, def)) => go(Typ.subst(def, Var(x) |> TPat.fresh, ty))
    | None => ty
    };
  };
  go(ty);
};

type sig_item_closed =
  | Item(Sig.t)
  | Duplicate(Sig.member)
  | NotAName;

type sig_item_scope = {
  written: Sig.t,
  closed: sig_item_closed,
  ctx: Ctx.t,
};

let closed_of_scopes = (scopes: list(sig_item_scope)): ClosedSig.t(Sig.t) =>
  scopes
  |> List.filter_map(~f=(scope: sig_item_scope) =>
       switch (scope.closed) {
       | Item(item) => Some(item)
       | Duplicate(_)
       | NotAName => None
       }
     )
  |> ClosedSig.of_items;

let type_function = (params: list(TPat.t), body: Typ.t): Typ.t =>
  switch (params) {
  | [] => body
  | [param] => TypAbs(param, body) |> Typ.temp
  | [_, ..._] => TypAbs(TPat.fresh(Tuple(params)), body) |> Typ.temp
  };

let rec resolve = (ctx: Ctx.t, tpat: TPat.t, def: Typ.t): option(t) =>
  TPat.alias_head(tpat)
  |> Option.map(~f=((written, head, params)) => {
       /* The definition may refer to the alias itself and to the head's
          parameters. Both bind through Typ.bind_tvar, so that names shadowing
          outer ones are renamed apart before the definition is resolved. */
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
       let closed = close(ctx_def, def);
       let def_kind = Kinding.kind_of_typ(ctx_def, closed);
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
       let body = Kinding.erase_kind_errors(~any_kind=true, ctx_def, closed);
       let typ_fun = type_function(params, body);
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
     })
and close = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  if (!Typ.has_open_sig(ty)) {
    ty;
  } else {
    let under = (tp, body) =>
      close(Typ.bind_apart(~typ_kind=TypKind.Unknown, ctx, tp), body);
    Typ.map_term(
      ~f_typ=
        (continue, ty) => {
          let (term, rewrap) = Typ.unwrap(ty);
          switch (term) {
          | Sig(Open(items)) =>
            Sig(Closed(closed_of_scopes(sig_item_scopes(ctx, items))))
            |> rewrap
          | Rec(tp, body) => Rec(tp, under(tp, body)) |> rewrap
          | Poly(tp, body) => Poly(tp, under(tp, body)) |> rewrap
          | TypAbs(tp, body) => TypAbs(tp, under(tp, body)) |> rewrap
          /* Terms as the user wrote them */
          | Unknown(_)
          | ProofOf(_) => ty
          | Sig(Closed(_))
          | Atom(_)
          | DrvQuoteTy(_)
          | Var(_)
          | TypeMember(_)
          | List(_)
          | Arrow(_)
          | Sum(_)
          | Prod(_)
          | ExplicitNonlabel
          | Label(_)
          | TupLabel(_)
          | Parens(_)
          | Projector(_)
          | TypParamAp(_)
          | TypTuple(_)
          | ProdProjection(_)
          | ProdExtension(_) => continue(ty)
          };
        },
      ty,
    );
  }
/* Each item is read where the members before it are bound, as the program's
   declarations are, and what it makes of their names is then made references to
   them by where they are ([refer]). */
and sig_item_scopes = (ctx: Ctx.t, items: list(Sig.t)): list(sig_item_scope) => {
  let declarations = Typ.declarations(items);
  let members =
    List.filter_map(declarations, ~f=((item: Sig.t, declares)) =>
      switch (item.term) {
      | SigType(_)
      | SigTypeAbstract(_) => Option.map(declares, ~f=fst)
      | SigLet(_)
      | SigModule(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => None
      }
    );
  List.folding_map(
    declarations,
    ~init=(ctx, []),
    ~f=((ctx, siblings), (written, declares)) => {
      let refer = ty =>
        without_lookalikes(ctx, ~members, ~siblings, ty)
        |> Typ.to_member_refs(~siblings);
      /* The bindings for the items after this one. */
      let after = ctx =>
        switch (declares) {
        | Some((label, name)) => (ctx, [(name, label), ...siblings])
        | None => (ctx, siblings)
        };
      let value = () => {
        let read =
          Sig.map_typ(
            ty =>
              close(ctx, ty)
              |> Kinding.erase_kind_errors(ctx)
              |> Typ.unbound_to_unknown(ctx),
            written,
          );
        let closed =
          switch (Sig.read_item(read), declares) {
          | (Member(member), None) => Duplicate(member)
          | (NotAName, _) => NotAName
          | (Member(_), Some(_))
          | (Incomplete, _) => Item(Sig.map_typ(refer, read))
          };
        let ctx_after =
          switch (Sig.member_of_item(read), declares) {
          | (Some(Val(name, typ)), Some(_)) =>
            Typ.bind_var(ctx, ~name, ~id=Sig.rep_id(written), ~typ, ())
            |> fst
          | (Some(Val(_)), None)
          | (Some(TypeManifest(_) | TypeAbstract(_)) | None, _) => ctx
          };
        (
          after(ctx_after),
          {
            written,
            closed,
            ctx,
          },
        );
      };
      switch (written.term) {
      | SigType(tp, def) =>
        switch (resolve(ctx, tp, def)) {
        | None => value()
        | Some(decl) =>
          let label = TyVar.of_written(TyVar.written(decl.written));
          let typ = refer(decl.typ);
          let ctx_after =
            switch (declares) {
            | Some((_, name)) =>
              bind(
                ctx,
                {
                  ...decl,
                  name,
                },
              )
            | None => ctx
            };
          (
            after(ctx_after),
            {
              written,
              closed:
                Option.is_some(declares)
                  ? Item({
                      ...written,
                      term: SigType(TPat.rename(label, decl.binder), typ),
                    })
                  : Duplicate(TypeManifest(TyVar.written(label), typ)),
              /* A type's name is in scope in its own definition. */
              ctx: ctx_after,
            },
          );
        }
      | SigTypeAbstract(tp) =>
        switch (TPat.alias_head(tp)) {
        | None => value()
        | Some((written_name, head, params)) =>
          let label = TyVar.written(written_name);
          let hidden =
            Sig.abstract_item(
              TPat.rename(TyVar.of_written(label), head),
              params,
            );
          let ctx_after =
            switch (declares) {
            | Some((_, name)) =>
              Typ.bind_named(
                ctx,
                ~name,
                ~typ_kind=Sig.hidden_kind(params),
                head,
                Abstract,
              )
            | None => ctx
            };
          (
            after(ctx_after),
            {
              written,
              closed:
                Option.is_some(declares)
                  ? Item({
                      ...written,
                      term: hidden.term,
                    })
                  : Duplicate(TypeAbstract(label, params)),
              ctx: ctx_after,
            },
          );
        }
      | SigLet(_)
      | SigModule(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => value()
      };
    },
  );
};

let read = (~any_kind=false, ctx: Ctx.t, ty: Typ.t): Typ.t =>
  close(ctx, ty)
  |> Typ.forget_projectors
  |> Kinding.erase_kind_errors(~any_kind, ctx)
  |> Typ.unbound_to_unknown(ctx);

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
    | TypeMember(_)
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
