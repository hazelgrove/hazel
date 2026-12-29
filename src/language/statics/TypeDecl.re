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

let bind_params = (ctx, params) =>
  Typ.bind_binders(~skip_base=true, ctx, params);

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
type sig_item_closed =
  | Item(Sig.t)
  | Duplicate(Sig.member)
  | NotAName
  | BaseType;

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
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypeMember(_)
    | Sig(_) => ()
    };
  };
  go(ctx, body);
  operands^;
};

type sig_item_scope = {
  written: Sig.t,
  closed: sig_item_closed,
  /* The member as [ctx] reads it: the members before it are bound there by
     name, where the closed item says where they are. */
  member: option(Sig.member),
  decl: option(t),
  ctx: Ctx.t,
};

/* The pattern as written can have several annotations. Statics checks
   each, but only the outermost declares the member. Keep that declaration
   in the closed type so it has no other, unscoped types in the pattern. */
let declaration = (item: Sig.t): Sig.t => {
  let rec bare = (mp: MPat.t): MPat.t =>
    switch (mp.term) {
    | Asc(inner, _) => bare(inner)
    | _ => mp
    };
  switch (item.term) {
  | SigLet(p) =>
    let pat = Pat.strip_wrappers(p);
    switch (pat.term) {
    | Asc(inner, ty) =>
      switch (Pat.strip_wrappers(inner).term) {
      | Asc(_) => {
          ...item,
          term:
            SigLet({
              ...pat,
              term: Asc(Pat.unannotated(inner), ty),
            }),
        }
      | _ => item
      }
    | _ => item
    };
  | SigModule({ term: Asc({ term: Asc(_), _ } as inner, ty), _ } as mp) => {
      ...item,
      term:
        SigModule({
          ...mp,
          term: Asc(bare(inner), ty),
        }),
    }
  | _ => item
  };
};

let closed_of_scopes = (scopes: list(sig_item_scope)): ClosedSig.t(Sig.t) =>
  scopes
  |> List.filter_map(~f=(scope: sig_item_scope) =>
       switch (scope.closed) {
       | Item(item) => Some(item)
       | Duplicate(_)
       | NotAName
       | BaseType => None
       }
     )
  |> ClosedSig.of_items;

/* What a filling of a whole item hole may refer to changes when
   a type is instantiated. Keep those variables in the signature
   so the usual substitution and comparison of item types see
   them. An alias being defined is not a parameter. */
let close_hole = (~own, ctx: Ctx.t, item: Sig.t) => {
  let hole = pieces => {
    let args =
      List.filter_map(
        ctx.entries,
        ~f=
          fun
          | TVarEntry({ name, kind: Abstract, _ })
              when
                !List.mem(own, name, ~equal=TyVar.equal)
                && Option.exists(
                     Ctx.lookup_tvar_as_written(ctx, TyVar.written(name)),
                     ~f=TyVar.equal(name),
                   ) =>
            Some(Typ.temp(Var(name)))
          | _ => None,
      );
    switch (args) {
    | [] => item
    | [_, ..._] => {
        ...item,
        term: SigHole(pieces, Typ.temp(TypTuple(args))),
      }
    };
  };
  switch (item.term) {
  | EmptyHole => hole([])
  | MultiHole(xs) => hole(xs)
  | _ => item
  };
};

/* While a recursive definition is being closed its name is abstract,
   like a parameter. Unlike a parameter it can have entries. Carry these
   names through a signature, including into each member's definition,
   until the complete definition is available to Kinding. */
let rec resolve_in = (~own, ctx: Ctx.t, tpat: TPat.t, def: Typ.t): option(t) =>
  TPat.alias_head(tpat)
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
               Typ.bind_tpat_abstract(~site=true, ~skip_base=true, ctx, p);
             (ctx, [p, ...acc]);
           },
         );
       let params = List.rev(rev_params);
       let close = (ctx, ty) => close_in(~own, ctx, ty);
       let ctx_read = Typ.recursive_root(~close, ~params, ctx_def, name, def);
       let def =
         ImplicitQuantification.resolve_written(~close, ctx_read, def);
       /* What a line of a signature quantifies is that line's own binder by now,
          and no name that closing could mean by another. */
       let close_def = close_in(~own=[name, ...own]);
       let closed = close_def(ctx_def, def);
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
       /* A recursive reference in a signature item must be judged with
          this kind too. Its first reading was only to find the kind. */
       let closed =
         Typ.has_open_sig(def)
         && List.mem(Typ.free_vars(closed), name, ~equal=TyVar.equal)
           ? close_def(ctx_def, def) : closed;
       let (inside, body) =
         Kinding.recursive_body(~own, ctx_def, binder, params, kind, closed);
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
     })
and close_in = (~own, ~known=?, ctx: Ctx.t, ty: Typ.t): Typ.t =>
  if (!Typ.has_open_sig(ty)) {
    ty;
  } else {
    let under = (tp, body) =>
      close_in(~own, ~known?, Typ.bind_apart(ctx, tp), body);
    Typ.map_term(
      ~f_typ=
        (continue, ty) => {
          let (term, rewrap) = Typ.unwrap(ty);
          switch (term) {
          | Sig(Open(items)) =>
            Sig(
              Closed(
                closed_of_scopes(
                  sig_item_scopes_in(~own, ~known?, ctx, items),
                ),
              ),
            )
            |> rewrap
          | Rec(tp, body) =>
            let names = TPat.tyvars_of(tp);
            let read = typ_kind =>
              close_in(
                ~own=names @ own,
                ~known?,
                Typ.bind_apart(~typ_kind, ctx, tp),
                body,
              );
            let first = read(TypKind.Unknown);
            let closed =
              List.exists(names, ~f=name =>
                List.mem(Typ.free_vars(first), name, ~equal=TyVar.equal)
              )
                ? read(Kinding.kind_of_typ(ctx, rewrap(Rec(tp, first))))
                : first;
            Rec(tp, closed) |> rewrap;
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
          | Deferral
          | Label(_)
          | Parens(_)
          | Projector(_)
          | TypParamAp(_)
          | TypTuple(_)
          | Path(_)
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
and sig_item_scopes_in =
    (~own, ~known=?, ctx: Ctx.t, items: list(Sig.t)): list(sig_item_scope) => {
  List.folding_map(
    Sig.declarations(items),
    ~init=(ctx, Ctx.TyVarMap.empty),
    ~f=((ctx, siblings), (written, declares)) => {
      let refer = Typ.to_member_refs(~siblings);
      /* The bindings for the items after this one. */
      let after = ctx =>
        switch (declares) {
        | Some((label, name)) =>
          let root: Grammar.member_root =
            Sig.declares_type(written) ? TypeRoot(label) : ValueRoot(label);
          (ctx, Ctx.TyVarMap.set(siblings, ~key=name, ~data=root));
        | None => (ctx, siblings)
        };
      let value = () => {
        let read =
          Sig.map_typ(
            ty =>
              close_in(~own, ~known?, ctx, ty)
              |> Kinding.erase_kind_errors(~own, ~known?, ctx)
              |> Typ.unbound_to_unknown(ctx),
            declaration(written),
          );
        let closed =
          switch (Sig.read_item(read), declares) {
          | (Member(member), None) => Duplicate(member)
          | (NotAName, _) => NotAName
          | (Member(_), Some(_)) => Item(Sig.map_typ(refer, read))
          | (Incomplete, _) =>
            Item(close_hole(~own, ctx, Sig.map_typ(refer, read)))
          };
        let ctx_after =
          Option.is_some(declares) ? Typ.bind_sig_value(ctx, read) : ctx;
        (
          after(ctx_after),
          {
            written,
            closed,
            member:
              switch (closed) {
              | Item(_) => Sig.member_of_item(read)
              | Duplicate(_)
              | NotAName
              | BaseType => None
              },
            decl: None,
            ctx,
          },
        );
      };
      switch (written.term) {
      | SigType(tp, def) =>
        switch (resolve_in(~own, ctx, tp, def)) {
        | None => value()
        | Some(decl) when Ctx.is_base_typ(decl.written) => (
            (ctx, siblings),
            {
              written,
              closed: BaseType,
              member: None,
              decl: Some(decl),
              ctx,
            },
          )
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
              member:
                Option.is_some(declares)
                  ? Some(TypeManifest(TyVar.written(label), decl.typ))
                  : None,
              decl: Some(decl),
              ctx,
            },
          );
        }
      | SigLet(_)
      | SigModule(_)
      | Invalid(_)
      | EmptyHole
      | SigHole(_)
      | MultiHole(_) => value()
      };
    },
  );
};

let resolve = resolve_in(~own=[]);
let close = close_in(~own=[]);
let sig_item_scopes = sig_item_scopes_in(~own=[]);

let annotation = (~any_kind=false, ~known=?, ctx: Ctx.t, ty: Typ.t): Typ.t =>
  close(~known?, ctx, ty)
  |> Typ.forget_projectors
  |> Kinding.erase_kind_errors(~any_kind, ~known?, ctx);

let read = (~any_kind=?, ~known=?, ctx: Ctx.t, ty: Typ.t): Typ.t =>
  annotation(~any_kind?, ~known?, ctx, ty) |> Typ.unbound_to_unknown(ctx);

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
    | Path(_)
    | ProdProjection(_)
    | List(_)
    | Arrow(_)
    | ProdExtension(_)
    | Prod(_)
    | Poly(_)
    | ProofOf(_)
    | Sig(_)
    | TypeMember(_)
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
