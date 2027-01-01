type t = {
  written: TyVar.t,
  name: TyVar.t,
  binder: TPat.t,
  params: list(TPat.t),
  def: Typ.t,
  kind: TypKind.t,
  meaning: Typ.alias_def,
  is_contractive: bool,
  needs_entries_of_itself: Lazy.t(list(list(Typ.t))),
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

let bring_along = (ctx: Ctx.t, x: Var.t): Ctx.t =>
  switch (Ctx.lookup_var(ctx, x)) {
  | Some({ name, id, _ }) when !Ctx.is_base_typ(TyVar.of_written(x)) =>
    switch (Typ.type_along(ctx, Typ.temp(Var(name)), x)) {
    | None => ctx
    | Some({ path, declared_at }) =>
      let site =
        switch (TyVar.site(name)) {
        | Some(Binder(id) | PathRoot(id)) => id
        | Some(Builtin)
        | None => id
        };
      Ctx.extend_tvar(
        ctx,
        {
          /* Apart from the module's own name, which the path starts at. */
          name: TyVar.at(x, Binder(Id.derive(~salt="type-along", site))),
          in_term: TyVar.of_written(x),
          id: Option.value(declared_at, ~default=id),
          written_at: None,
          kind: Singleton(path),
          typ_kind: Kinding.kind_of_typ(ctx, path),
          along: Some(name),
        },
      );
    }
  | Some(_)
  | None => ctx
  };

/* The binders in decl.typ are already resolved apart. Close recursive
   payloads only after finding a written sum. */
let bind_constructors = (ctx, decl: t) => {
  let rec declared_sum = ty => {
    let ty = Typ.strip_wrappers(ty);
    switch (Typ.term_of(ty)) {
    | Sum(ctrs) => Some(([], ctrs))
    | TypAbs(tp, body) =>
      Option.map(declared_sum(body), ~f=((groups, ctrs)) =>
        ([TPat.binders_of(tp), ...groups], ctrs)
      )
    | Rec(tp, body) =>
      Option.map(declared_sum(body), ~f=((groups, ctrs)) =>
        (groups, ConstructorMap.map_preserving(Typ.subst(ty, tp), ctrs))
      )
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | Prod(_)
    | Deferral
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Poly(_)
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Sig(_)
    | TypeMember(_) => None
    };
  };
  switch (declared_sum(decl.typ)) {
  | Some((groups, ctrs)) =>
    Ctx.add_ctrs_with_params(ctx, decl.name, groups, ctrs)
  | None => ctx
  };
};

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

/* The operands in [body] of an `..l` or an extension that ask for the head of
   [name], while it is still abstract: only a demand for its own entries blocks a
   definition. In particular, (a=A.b) already has a shape, while (a=A.b).a needs
   A. A type function has the shape of its body: `type A = abs q -> A(q).b` is
   `type A(q) = A(q).b`. */
let needs_entries_of_itself = (ctx, name, body) => {
  let rec go = (ctx, ty) => {
    let (operands, head) = Typ.operands_of_variable(ctx, name, ty);
    switch (Typ.term_of(head)) {
    | TypAbs(params, body) =>
      let (ctx, _, body) = Typ.under_binder(ctx, params, body);
      operands @ go(ctx, body);
    /* Any other head is a shape. */
    | _ => operands
    };
  };
  go(ctx, body);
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

/* A filling can name an in-scope type parameter. Carry its argument
   through substitution and comparison. Exclude the alias being defined. */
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

/* One kind cache per closing. */
type closing = {mutable kinds: Id.Map.t((IdTagged.IdTag.t, TypKind.t))};
let closing = () => { kinds: Id.Map.empty };

/* The kind of a signature is Type without looking at its items. Get
   the binder's kind first so each nested definition can be closed with
   it in scope. Closing the body to find its kind and then again to
   check its self references would double the work at every binder. */
let close_recursive =
    (~scope, ~binder, ~names, ~kind_of, ~bind, ~read, def: Typ.t) => {
  let at = kind => {
    let ctx = bind(kind);
    (kind, ctx, read(ctx));
  };
  switch (kind_of(def)) {
  | kind => at(kind)
  /* Only a demand for the contents of an open signature, for instance
     by a projection, forces Kinding's lazy type. */
  | exception Sig.OpenSignature =>
    /* If this definition needs no enclosing name, a second reading of
       an enclosing projection cannot change its kind. Remember just the
       kind at this occurrence. Each reading still binds its own names
       and closes its holes in its own scope. */
    let independent =
      !IdTagged.is_temp(binder)
      && List.is_empty(Typ.free_vars(~bound=names, def));
    let id = TPat.rep_id(binder);
    switch (Id.Map.find(scope.kinds, id)) {
    | Some((annotation, kind))
        when independent && phys_equal(annotation, def.annotation) =>
      at(kind)
    | _ =>
      let first = read(bind(TypKind.Unknown));
      let kind = kind_of(first);
      if (independent) {
        scope.kinds =
          Id.Map.set(scope.kinds, ~key=id, ~data=(def.annotation, kind));
      };
      TypKind.equal(kind, Unknown)
      || !
           List.exists(names, ~f=name =>
             List.mem(Typ.free_vars(first), name, ~equal=TyVar.equal)
           )
        ? (kind, bind(kind), first) : at(kind);
    };
  };
};

/* Tuple labels and integers in a path use the parameter type, as in
   an expression. Wait for closing so the maker can be an earlier
   member of this signature. Name resolution only binds its site. */
let needs_closing =
  TypWalk.somewhere(t =>
    switch (t.term) {
    | Sig(Open(_))
    | Path(Call(_))
    | Path(Literal(Int(_))) => true
    | _ => false
    }
  );
let rec argument = (ctx: Ctx.t, input, x) => {
  let (term, wrap) = Typ.unwrap(x);
  switch (term) {
  | Parens(a) => wrap(Parens(argument(ctx, input, a)))
  | Projector(d, a) => wrap(Projector(d, argument(ctx, input, a)))
  | _ =>
    let lift =
      switch (
        LabeledTupleStaticsHelpers.sole_labeled_field(ctx, input),
        term,
      ) {
      | (Some((field, name, ty)), _) =>
        let supplied =
          switch (term) {
          | Prod(es) => Some(es)
          | Path(Literal(_)) => Some([])
          | _ =>
            Typ.path_value_type(ctx, x)
            |> Option.bind(~f=t =>
                 switch (Typ.tuple_type(MatchedTyp.head(ctx, t))) {
                 | Entries(es) => Some(es)
                 | NoTuple => Some([])
                 | MayBeTuple => None
                 }
               )
          };
        switch (supplied) {
        | Some([entry])
            when
              TupleEntry.may_line_up(
                Typ.label_claim(field),
                TupleEntry.term_claim(entry),
              ) =>
          None
        | Some(_) => Some((name, ty))
        | None => None
        };
      | _ => None
      };
    switch (lift) {
    | Some((name, ty)) =>
      Typ.temp(Prod([TupleEntry.labeled(name, argument(ctx, ty, x))]))
    | None =>
      switch (term) {
      | Prod(es) =>
        let (es, tys) =
          MatchedTyp.prod(ctx, es, TupleEntry.term_claim, input);
        wrap(
          Prod(
            List.map2_exn(
              es,
              tys,
              ~f=(e, ty) => {
                let e =
                  TupleEntry.map(argument(ctx, TupleEntry.value(ty)), e);
                Option.value_map(
                  TupleEntry.known_label_name(ty), ~default=e, ~f=l =>
                  TupleEntry.with_inferred_label(l, e)
                );
              },
            ),
          ),
        );
      | Path(Literal(Int(_) as a)) when Option.is_some(ctx.use_mode) =>
        let ana = MatchedTyp.atom(ctx, input);
        switch (Operators.replace_literal(a, ana, ctx.use_mode)) {
        | Ok(value) => wrap(Path(Literal(value)))
        /* The expression judgement reports an unrepresentable integer. */
        | Error(_) => x
        };
      | _ => x
      }
    };
  };
};

/* While a recursive definition is being closed its name is abstract,
   like a parameter. Unlike a parameter it can have entries. Carry these
   names through a signature, including into each member's definition,
   until the complete definition is available to Kinding. */
let rec resolve_in =
        (~scope, ~own, ctx: Ctx.t, tpat: TPat.t, def: Typ.t): option(t) =>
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
       let close = close_in(~scope, ~own, ~known=?None);
       let def = ImplicitQuantification.resolve_written(~close, ctx_def, def);
       /* What a line of a signature quantifies is that line's own binder by now,
          and no name that closing could mean by another. */
       let kind_of = ty => {
         let k = Kinding.kind_of_typ(ctx_def, ty);
         switch (params) {
         | [] => k
         | [_, ..._] =>
           TypKind.arrows(List.map(params, ~f=_ => TypKind.Type), k)
         };
       };
       let (kind, ctx_def, closed) =
         close_recursive(
           ~scope,
           ~binder,
           ~names=[name],
           ~kind_of,
           ~bind=
             typ_kind =>
               bind_params(
                 Typ.bind_named(ctx, ~name, ~typ_kind, binder, Abstract),
                 params,
               ),
           ~read=ctx => close_in(~scope, ~own=[name, ...own], ctx, def),
           def,
         );
       let (inside, body, is_contractive) =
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
         is_contractive,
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
and close_in = (~scope, ~own, ~known=?, ctx: Ctx.t, ty: Typ.t): Typ.t =>
  if (!needs_closing(ty)) {
    ty;
  } else {
    let under = (tp, body) =>
      close_in(~scope, ~own, ~known?, Typ.bind_apart(ctx, tp), body);
    let visits = TypWalk.visits();
    let rec walk = (continue, ty) =>
      TypWalk.visit(
        visits,
        ty,
        () => {
          let (term, rewrap) = Typ.unwrap(ty);
          switch (term) {
          | Sig(Open(items)) =>
            Sig(
              Closed(
                closed_of_scopes(
                  sig_item_scopes_in(~scope, ~own, ~known?, ctx, items),
                ),
              ),
            )
            |> rewrap
          /* Infer labels where the tuple is written. A selection can
             itself yield a tuple, which already has its own labels. */
          | Path(Call(f, x)) =>
            let f = walk(continue, f);
            let input =
              Typ.path_value_type(ctx, f)
              |> Option.bind(~f=MatchedTyp.arrow(ctx))
              |> Option.value_map(
                   ~default=Typ.temp(Unknown(Internal)),
                   ~f=fst,
                 );
            rewrap(
              Path(Call(f, walk(continue, argument(ctx, input, x)))),
            );
          | Path(Select(p, ModuleStep, { term: Label(name), _ } as label)) =>
            let p = walk(continue, p);
            let keep = () => rewrap(Path(Select(p, ModuleStep, label)));
            let receiver = Typ.strip_wrappers(p);
            switch (Typ.tuple_type(receiver)) {
            | Entries(es) =>
              let es = TupleEntry.without_repeated_labels(es);
              Typ.project_entry(es, name)
              |> Option.value_map(~default=keep(), ~f=TupleEntry.value);
            | MayBeTuple => keep()
            | NoTuple =>
              /* A later view can restore the tuple type, but cannot
                 recover the field identity erased by an earlier ?. */
              let rec erased = p =>
                switch (Typ.strip_wrappers(p).term) {
                | Path(Narrow(inner, t)) =>
                  Typ.is_unknown(Typ.head(ctx, t)) || erased(inner)
                /* Only consecutive views describe this receiver. */
                | _ => false
                };
              erased(receiver) ? Typ.temp(Unknown(Internal)) : keep();
            };
          /* Infer labels only on a written tuple. Closing the receiver
             can also expose a tuple that already has its own labels. */
          | Path(Narrow(p, t)) =>
            let t = walk(continue, t);
            let p =
              (
                switch (Typ.tuple_type(Typ.strip_wrappers(p))) {
                | Entries(_) => argument(ctx, t, p)
                | MayBeTuple
                | NoTuple => p
                }
              )
              |> walk(continue);
            let keep = () => rewrap(Path(Narrow(p, t)));
            switch (Typ.tuple_type(Typ.strip_wrappers(p))) {
            | Entries(es) =>
              let parts =
                Known.entries(
                  List.map(es, ~f=e => Known.at(TupleEntry.value(e))),
                );
              Definition.argument(ctx, t, Path.ascribed(ctx, t, parts))
              |> Option.value_or_thunk(~default=keep);
            | MayBeTuple
            | NoTuple => keep()
            };
          | Rec(tp, body) =>
            let names = TPat.tyvars_of(tp);
            let (_, _, closed) =
              close_recursive(
                ~scope,
                ~binder=tp,
                ~names,
                ~kind_of=
                  ty => Kinding.kind_of_typ(ctx, rewrap(Rec(tp, ty))),
                ~bind=typ_kind => Typ.bind_apart(~typ_kind, ctx, tp),
                ~read=
                  ctx =>
                    close_in(~scope, ~own=names @ own, ~known?, ctx, body),
                body,
              );
            Rec(tp, closed) |> rewrap;
          | Poly(tp, body) => Poly(tp, under(tp, body)) |> rewrap
          | TypAbs(tp, body) => TypAbs(tp, under(tp, body)) |> rewrap
          /* Terms as the user wrote them */
          | Unknown(_)
          | Sig(Closed(_)) => ty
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
          | Path(Select(_) | Literal(_) | Instantiate(_) | Hidden(_) | This)
          | ProdProjection(_)
          | ProdExtension(_) => continue(ty)
          };
        },
      );
    Typ.map_term(~f_typ=walk, ty);
  }
/* Each item is read where the members before it are bound, as the program's
   declarations are, and what it makes of their names is then made references to
   them by where they are ([refer]). */
and sig_item_scopes_in =
    (~scope, ~own, ~known=?, ctx: Ctx.t, items: list(Sig.t))
    : list(sig_item_scope) => {
  List.folding_map(
    Sig.declarations(items),
    ~init=(ctx, Ctx.TyVarMap.empty),
    ~f=((ctx, siblings), (written, declares)) => {
      /* What the modules before it bring along is known only now that they are read:
         its names that were left as written, and its paths through them. */
      let written = {
        let is_left = x =>
          Option.is_none(TyVar.site(x))
          || Option.exists(
               Ctx.TyVarMap.find(siblings, x),
               ~f=
                 fun
                 | Grammar.ValueRoot(_) => true
                 | TypeRoot(_) => false,
             );
        !Ctx.TyVarMap.is_empty(siblings)
        && Option.exists(Sig.typ_of_item(written), ~f=ty =>
             List.exists(Typ.mentioned_vars(ty), ~f=is_left)
           )
          ? ImplicitQuantification.resolve_item(
              ~close=close_in(~scope, ~own, ~known?),
              ctx,
              written,
            )
          : written;
      };
      let refer = ty =>
        Typ.write_out_along(~siblings, ctx, ty)
        |> Typ.to_member_refs(~siblings);
      /* The bindings for the items after this one. */
      let after = ctx =>
        switch (declares) {
        | Some((label, name)) =>
          let root: Grammar.member_root =
            Sig.declares_type(written) ? TypeRoot(label) : ValueRoot(label);
          /* A type that the signature has already goes on being meant. */
          let ctx =
            switch (written.term) {
            | SigModule(_)
                when
                  !
                    Option.exists(Ctx.lookup_tvar_as_written(ctx, label), ~f=t =>
                      Option.equal(
                        Grammar.equal_member_root,
                        Ctx.TyVarMap.find(siblings, t),
                        Some(TypeRoot(label)),
                      )
                    ) =>
              bring_along(ctx, label)
            | _ => ctx
            };
          (ctx, Ctx.TyVarMap.set(siblings, ~key=name, ~data=root));
        | None => (ctx, siblings)
        };
      let value = () => {
        let read =
          Sig.map_typ(
            ty =>
              close_in(~scope, ~own, ~known?, ctx, ty)
              |> Kinding.erase_kind_errors(~own, ~known?, ctx)
              |> Typ.unbound_to_unknown(ctx),
            declaration(written),
          );
        let closed =
          switch (Sig.read_item(read), declares) {
          | (Member(member), None) => Duplicate(member)
          | (NotAName, _) => NotAName
          | (Member(Val(_)), Some(_)) =>
            Item(
              Sig.map_typ(ty => refer(Typ.signature_member(ctx, ty)), read),
            )
          | (Member(_), Some(_)) => Item(Sig.map_typ(refer, read))
          | (Incomplete, _) =>
            /* Inputs captured by a hole can themselves be preceding
               abstract members. Close those names with the rest. */
            Item(Sig.map_typ(refer, close_hole(~own, ctx, read)))
          };
        let ctx_after =
          Option.is_some(declares) ? Typ.bind_sig_item(ctx, read) : ctx;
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
      | SigType(tp, None)
          when
            Option.exists(TPat.alias_head(tp), ~f=((name, _, _)) =>
              Ctx.is_base_typ(name)
            ) => (
          (ctx, siblings),
          {
            written,
            closed: BaseType,
            member: None,
            decl: None,
            ctx,
          },
        )
      | SigType(_, None) => value()
      | SigType(tp, Some(def)) =>
        switch (resolve_in(~scope, ~own, ctx, tp, def)) {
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
          let typ = refer(Typ.signature_member(ctx, decl.typ));
          let ctx_after =
            switch (declares) {
            | Some((_, name)) =>
              let decl = {
                ...decl,
                name,
              };
              bind_constructors(bind(ctx, decl), decl);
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
                      term:
                        SigType(TPat.rename(label, decl.binder), Some(typ)),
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

let resolve = (ctx, tp, def) =>
  resolve_in(~scope=closing(), ~own=[], ctx, tp, def);
let close = (~known=?, ctx, ty) =>
  close_in(~scope=closing(), ~own=[], ~known?, ctx, ty);
let resolve_written = ImplicitQuantification.resolve_written(~close);
let sig_item_scopes = (~known=?, ctx, items) =>
  sig_item_scopes_in(~scope=closing(), ~own=[], ~known?, ctx, items);

let annotation = (~any_kind=false, ~known=?, ctx: Ctx.t, ty: Typ.t): Typ.t =>
  close(~known?, ctx, ty)
  |> Typ.forget_projectors
  |> Kinding.erase_kind_errors(~any_kind, ~known?, ctx);

let read = (~any_kind=?, ~known=?, ctx: Ctx.t, ty: Typ.t): Typ.t =>
  annotation(~any_kind?, ~known?, ctx, ty) |> Typ.unbound_to_unknown(ctx);

let part = (~any_kind=?, ~known=?, ctx: Ctx.t, ty: Typ.t): Part.t =>
  Part.of_typ(read(~any_kind?, ~known?, ctx, ty));
