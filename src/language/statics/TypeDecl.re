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

/* A filling of a whole item hole can mention a type parameter
   or quote an in-scope value in a proposition. Carry these inputs
   through ordinary substitution and comparison of item types.
   An alias being defined is not a parameter. */
let close_hole = (~own, ~values, ctx: Ctx.t, item: Sig.t) => {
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
          /* A preceding signature member can hide a value, but
             cannot supply one. Only capture bindings of the program. */
          | VarEntry({ name, _ }) =>
            switch (TyVar.site(name)) {
            | Some(Binder(_))
                when Option.is_some(Ctx.lookup_var_named(values, name)) =>
              let x = TyVar.written(name);
              switch (Ctx.lookup_value(ctx, x)) {
              | Some(Variable(v)) when TyVar.equal(v.name, name) =>
                let ann: IdTagged.IdTag.t = {
                  ...IdTagged.IdTag.temp(),
                  quoted: Some(HoleInput(name, Environment.empty)),
                };
                Some(Typ.temp(ProofOf(TempGrammar.Exp.var(~ann, x))));
              | _ => None
              };
            | _ => None
            }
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

/* A single closing, with the program values in scope at its start. */
type closing = {
  values: Ctx.t,
  mutable kinds: Id.Map.t((IdTagged.IdTag.t, TypKind.t)),
};
let closing = values => {
  values,
  kinds: Id.Map.empty,
};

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

/* An integer in a path is read at the parameter type, just as in
   an expression. Wait for closing so the maker can be an earlier
   member of this signature. Name resolution only binds its site. */
let needs_closing =
  TypWalk.somewhere(t =>
    switch (t.term) {
    | Sig(Open(_))
    | Path(Literal(Int(_))) => true
    | _ => false
    }
  );
let rec argument = (ctx: Ctx.t, f, x) => {
  let (term, wrap) = Typ.unwrap(x);
  switch (term) {
  | Parens(a) => wrap(Parens(argument(ctx, f, a)))
  | Projector(d, a) => wrap(Projector(d, argument(ctx, f, a)))
  | Path(Literal(Int(_) as a)) when Option.is_some(ctx.use_mode) =>
    let ana =
      Typ.path_value_type(ctx, f)
      |> Option.bind(~f=MatchedTyp.arrow(ctx))
      |> Option.bind(~f=((input, _)) => MatchedTyp.atom(ctx, input));
    switch (Operators.replace_literal(a, ana, ctx.use_mode)) {
    | Ok(value) => wrap(Path(Literal(value)))
    /* The expression judgement reports an unrepresentable integer. */
    | Error(_) => x
    };
  | _ => x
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
       let def = ImplicitQuantification.resolve_written(ctx_def, def);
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
and close_in = (~scope, ~own, ~known=?, ctx: Ctx.t, ty: Typ.t): Typ.t =>
  if (!needs_closing(ty)) {
    ty;
  } else {
    let under = (tp, body) =>
      close_in(~scope, ~own, ~known?, Typ.bind_apart(ctx, tp), body);
    Typ.map_term(
      ~f_typ=
        TypWalk.once((continue, ty) => {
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
          | Path(Call(_)) =>
            let call = continue(ty);
            switch (Typ.term_of(call)) {
            | Path(Call(f, x)) =>
              rewrap(Path(Call(f, argument(ctx, f, x))))
            | _ => call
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
          | ProofOf(_)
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
          | Path(_)
          | ProdProjection(_)
          | ProdExtension(_) => continue(ty)
          };
        }),
      ty,
    );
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
            Item(
              Sig.map_typ(
                refer,
                close_hole(~values=scope.values, ~own, ctx, read),
              ),
            )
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
  resolve_in(~scope=closing(ctx), ~own=[], ctx, tp, def);
let close = (~known=?, ctx, ty) =>
  close_in(~scope=closing(ctx), ~own=[], ~known?, ctx, ty);
let sig_item_scopes = (~known=?, ctx, items) =>
  sig_item_scopes_in(~scope=closing(ctx), ~own=[], ~known?, ctx, items);

let annotation = (~any_kind=false, ~known=?, ctx: Ctx.t, ty: Typ.t): Typ.t =>
  close(~known?, ctx, ty)
  |> Typ.forget_projectors
  |> Kinding.erase_kind_errors(~any_kind, ~known?, ctx);

let read = (~any_kind=?, ~known=?, ctx: Ctx.t, ty: Typ.t): Typ.t =>
  annotation(~any_kind?, ~known?, ctx, ty) |> Typ.unbound_to_unknown(ctx);

let bind_constructors = (ctx: Ctx.t, decl: t): Ctx.t =>
  switch (
    ConstructorStaticsHelpers.constructors(
      ~own=TPat.rep_id(decl.binder),
      ctx,
      decl.typ,
    )
  ) {
  | Some((param_groups, ctrs)) =>
    Ctx.add_ctrs_with_params(ctx, decl.name, param_groups, ctrs)
  | None => ctx
  };
