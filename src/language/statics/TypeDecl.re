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
  /* As written in the signature, before tying any forward references. */
  equation: Typ.t,
  /* The context in which [typ] is closed, shared by its component, and
     the scope of its right hand side before binding the parameters. */
  at: Ctx.t,
  group: option(Ctx.t),
  /* A literal re-export changes no constructor binding. */
  reexport: bool,
  circle: bool,
};

type items = {
  ctx: Ctx.t,
  siblings: Ctx.TyVarMap.t(Grammar.member_root),
  resolve: (Ctx.t, TPat.t, Typ.t) => option(t),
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

let bind_in_def = (decl: t): Ctx.t => {
  let ctx = decl.at;
  bind_params(
    switch (decl.group, decl.meaning) {
    | (Some(scope), _) => scope
    /* Erasing a bad application can remove the only reference to self.
       The written callee still needs the alias to explain that error. */
    | (None, Plain)
        when
          !List.mem(Typ.free_vars(decl.def), decl.name, ~equal=TyVar.equal) =>
      bind(~kind=Abstract, ctx, decl)
    | (None, Plain | Recursive(_)) =>
      bind(~kind=Singleton(decl.inside), ctx, decl)
    },
    decl.params,
  );
};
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

/* Usually reading ahead across values needs nothing from them. If a
   later type actually refers to an intervening module, its path is only
   known at that line. Use the bindings found at each line to finish
   the type group, without making those values visible any earlier. */
let with_values = (make, check) => {
  let extra = ref([]);
  let seen = (name, entries) => extra := [(name, entries), ...extra^];
  let first = check(make(Ctx.TyVarMap.empty, seen));
  switch (extra^) {
  | [] => first
  | entries =>
    let at =
      List.fold(entries, ~init=Ctx.TyVarMap.empty, ~f=(at, (key, data)) =>
        Ctx.TyVarMap.set(at, ~key, ~data)
      );
    check(make(at, (_, _) => ()));
  };
};

/* While a recursive definition is being closed its name is abstract,
   like a parameter. Unlike a parameter it can have entries. Carry these
   names through a signature, including into each member's definition,
   until the complete definition is available to Kinding. */
let rec resolve_in =
        (~own, ~together=false, ctx: Ctx.t, tpat: TPat.t, def: Typ.t)
        : option(t) =>
  TPat.alias_head(tpat)
  |> Option.map(~f=((written, head, params)) => {
       /* A nonrec definition, including a literal re-export,
          introduces the name only below the line. */
       let reexport = TPat.reexports(tpat, def);
       let previous = TPat.explicit_nonrec(tpat) || reexport;
       let ctx =
         previous ? Ctx.at_type_item(ctx, TyVar.written(written)) : ctx;
       let (ctx_self, name, binder) =
         Typ.bind_tvar(
           ctx,
           ~name=written,
           ~typ_kind=TypKind.Unknown,
           head,
           Abstract,
         );
       let ctx_self = previous ? ctx : ctx_self;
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
       let close = (ctx, ty) => close_in(~own, ctx, ty);
       let ctx_read =
         previous
           ? ctx_def : Typ.recursive_root(~close, ~params, ctx_def, name, def);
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
           previous
             ? ctx
             : Typ.bind_named(ctx, ~name, ~typ_kind=kind, binder, Abstract),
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
       let meaning =
         together ? Typ.Plain : Typ.recursive_def(binder, typ_fun);
       let (typ, needs_entries_of_itself) =
         switch (meaning) {
         | Plain => (typ_fun, lazy([]))
         | Recursive(typ_rec) => (
             typ_rec,
             lazy(needs_entries_of_itself(ctx_def, name, body)),
           )
         };
       let typ = Typ.unbound_to_unknown(together ? ctx_self : ctx, typ);
       {
         written,
         name,
         binder,
         params,
         def,
         kind,
         meaning,
         needs_entries_of_itself,
         equation: typ,
         at: ctx,
         group: previous ? Some(ctx) : None,
         reexport,
         circle: false,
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
/* A definition can ask for a member further down. Read just the
   definitions it needs, once, leaving values and constructors to the
   ordinary pass through the items. Previous declarations already have
   their meanings there. */
and resolve_items_in = (~own, outer, defs, earlier, seen) => {
  let (items, forward) = TypeItems.heads(outer, defs);
  let siblings =
    List.fold_right(
      items,
      ~init=(String.Set.empty, Ctx.TyVarMap.empty),
      ~f=(item, (seen, by_site)) => {
        let label = TyVar.written(item.written);
        Set.mem(seen, label)
          ? (seen, by_site)
          : (
            Set.add(seen, label),
            Ctx.TyVarMap.set(
              by_site,
              ~key=item.name,
              ~data=Grammar.TypeRoot(label),
            ),
          );
      },
    )
    |> snd;
  let definitions = Hashtbl.create((module TyVar));
  let values = name =>
    Ctx.TyVarMap.find(earlier, name) |> Option.value(~default=[]);
  ignore(
    List.fold(
      items,
      ~init=(forward, Ctx.TyVarMap.empty),
      ~f=((scope, previous), item) => {
        let scope = TypeItems.add(scope, item);
        let visible =
          TPat.in_previous_scope(item.tp, item.def) ? previous : scope;
        /* An intervening module may itself use a sibling type. */
        let through =
          List.concat_map(values(item.name), ~f=(entry: Ctx.var_entry) =>
            List.filter_map(
              Typ.free_vars(entry.typ),
              ~f=Ctx.TyVarMap.find(scope),
            )
          );
        Hashtbl.set(
          definitions,
          ~key=item.name,
          ~data=(item, TypeItems.dependencies(visible, item) @ through),
        );
        (scope, TypeItems.add(previous, item));
      },
    ),
  );
  let read = Hashtbl.create((module TyVar));
  let definition = name => Hashtbl.find_exn(definitions, name);
  let at_line = (ctx, name) =>
    List.fold(values(name), ~init=ctx, ~f=(ctx, entry) =>
      Ctx.extend(ctx, VarEntry(entry))
    );
  let resolve = (ctx, name) => {
    let bound = x => Option.is_some(Ctx.lookup_tvar(ctx, x));
    let needs = name =>
      List.filter(snd(definition(name)), ~f=(other: TypeItems.item) =>
        !bound(other.name)
      );
    let edges = (name, follow) =>
      List.iter(needs(name), ~f=(other: TypeItems.item) =>
        follow(other.name)
      );
    let finish = (~recursive, names) => {
      let kind_of = Hashtbl.create((module TyVar));
      let binding = (item: TypeItems.item) =>
        switch (Hashtbl.find(read, item.name)) {
        | Some(decl: t) =>
          TypeItems.entry(
            ~kind=Singleton(decl.typ),
            ~typ_kind=decl.kind,
            item,
          )
        | None =>
          TypeItems.entry(~typ_kind=?Hashtbl.find(kind_of, item.name), item)
        };
      let one = name => {
        let (item, _) = definition(name);
        let peers = List.map(needs(name), ~f=binding);
        let at = at_line(ctx, name);
        let inside = List.fold(peers, ~init=at, ~f=Ctx.extend_tvar);
        let decl =
          resolve_in(~own, ~together=recursive, inside, item.tp, item.def)
          |> Option.value_exn;
        Hashtbl.set(kind_of, ~key=name, ~data=decl.kind);
        /* The type must also make sense before the other lines have
           bound these names. Keep already visible aliases by name. */
        let close = ty =>
          List.fold(peers, ~init=ty, ~f=(ty, e: Ctx.tvar_entry) =>
            switch (e.kind) {
            | Singleton(def) => Typ.subst(def, TPat.temp(Var(e.name)), ty)
            | Abstract
            | Called(_) => ty
            }
          );
        let typ =
          (
            phys_equal(ctx, at)
              ? decl.typ
              : Typ.leave_scope(~inner=inside, ~outer=ctx, decl.typ)
          )
          |> close;
        {
          ...decl,
          at,
          group:
            List.is_empty(peers) || Option.is_some(decl.group)
              ? decl.group : Some(bind(inside, decl)),
          equation:
            List.for_all(peers, ~f=(e: Ctx.tvar_entry) =>
              Ctx.TyVarMap.mem(siblings, e.name)
            )
              ? decl.typ : typ,
          typ,
        };
      };
      let decls = List.map(names, ~f=one);
      let save = (decl: t) => Hashtbl.set(read, ~key=decl.name, ~data=decl);
      if (!recursive) {
        List.iter(decls, ~f=save);
      } else {
        /* The first reading found the kinds. Judge the applications
           against those kinds, just as for a recursive declaration. */
        /* A previous declaration can itself refer forward to this
           nonrec line. Break that dependency even under a constructor,
           with one diagnostic for the returning component. */
        let circles = ref(Id.Set.empty);
        let decls =
          List.map(
            names,
            ~f=name => {
              let decl = one(name);
              let (item, _) = definition(name);
              if (TPat.explicit_nonrec(item.tp)) {
                if (Id.Set.is_empty(circles^)) {
                  circles := Id.Set.singleton(Typ.rep_id(decl.def));
                };
                let typ =
                  Typ.type_function(
                    decl.params,
                    Typ.temp(Unknown(Internal)),
                  );
                {
                  ...decl,
                  equation: typ,
                  typ,
                };
              } else {
                decl;
              };
            },
          );
        let entries =
          Typ.tie(
            List.map(decls, ~f=(d: t) =>
              (
                d.name,
                {
                  ...d.typ,
                  annotation: d.def.annotation,
                },
              )
            ),
          );
        let forms = Typ.normal_forms_in(ctx);
        let rec checked = (ty: Typ.t) =>
          switch (ty.term) {
          | TypAbs(tp, body) => Typ.temp(TypAbs(tp, checked(body)))
          | _ =>
            let loop = ref(false);
            let on_cycle = sites => {
              loop := true;
              if (!List.exists(sites, ~f=Id.Set.mem(circles^))) {
                Option.iter(List.hd(sites), ~f=id =>
                  circles := Id.Set.add(circles^, id)
                );
              };
            };
            ignore(Typ.weak_head_normalize(~forms, ~on_cycle, ctx, ty));
            loop^ ? Typ.temp(Unknown(Internal)) : ty;
          };
        let entries = List.map(entries, ~f=checked);
        /* If a later declaration hides one of the group, keep its
           meaning in the others instead of exporting a dangling link. */
        let public = List.for_all(names, ~f=Ctx.TyVarMap.mem(siblings));
        List.iter2_exn(decls, entries, ~f=(decl: t, typ) =>
          save({
            ...decl,
            typ,
            inside: typ,
            equation: public && !Typ.is_unknown(typ) ? decl.equation : typ,
            circle: Id.Set.mem(circles^, Typ.rep_id(decl.def)),
          })
        );
        /* Checking each body and reading the constructors can now use
           one set of reductions of the shared record. */
        let group =
          List.fold(names, ~init=ctx, ~f=(scope, name) =>
            List.fold(
              [fst(definition(name)), ...needs(name)],
              ~init=scope,
              ~f=(scope, item) =>
              Option.is_some(Ctx.lookup_tvar(scope, item.name))
                ? scope : Ctx.extend_tvar(scope, binding(item))
            )
          );
        List.iter(
          names,
          ~f=name => {
            let decl = Hashtbl.find_exn(read, name);
            save({
              ...decl,
              group:
                TPat.explicit_nonrec(fst(definition(name)).tp)
                  ? decl.group : Some(at_line(group, name)),
            });
          },
        );
      };
    };
    Components.visit(~known=Hashtbl.mem(read), ~edges, ~finish, name);
    Hashtbl.find_exn(read, name);
  };
  let resolve = (ctx, tp, def) =>
    switch (TPat.alias_head(tp)) {
    | Some((x, head, _))
        when Hashtbl.mem(definitions, TyVar.named_at(x, TPat.rep_id(head))) =>
      let name = TyVar.named_at(x, TPat.rep_id(head));
      let decl = resolve(ctx, name);
      if (!phys_equal(decl.at, ctx)) {
        let extra =
          Typ.free_vars(def)
          |> List.filter_map(~f=var => {
               let root = TyVar.written(var);
               Option.bind(Ctx.lookup_var(ctx, root), ~f=entry =>
                 Option.is_some(Ctx.lookup_var_named(decl.at, entry.name))
                   ? None : Some(entry)
               );
             });
        if (!List.is_empty(extra)) {
          seen(name, extra);
        };
      };
      Some(decl);
    | _ => resolve_in(~own, ctx, tp, def)
    };
  let ctx =
    Ctx.with_type_items(
      outer,
      List.map(items, ~f=item => TyVar.written(item.written)),
    );
  {
    ctx,
    siblings,
    resolve,
  };
}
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
  with_values(
    resolve_items_in(~own, ctx, TypeItems.of_signature(items)),
    read_lines(~own, ~known?, items),
  );
}
and read_lines = (~own, ~known=?, items, { resolve, ctx, siblings }: items) =>
  List.folding_map(
    Sig.declarations(items),
    ~init=(ctx, siblings),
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
          | (Member(_), Some(_))
          | (Incomplete, _) => Item(Sig.map_typ(refer, read))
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
        switch (resolve(ctx, tp, def)) {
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
          let typ = refer(decl.equation);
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
      | MultiHole(_) => value()
      };
    },
  );

let resolve = resolve_in(~own=[], ~together=false);
let with_items = (ctx, defs, check) =>
  with_values(resolve_items_in(~own=[], ctx, defs), check);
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
    | ProdProjection(_) when Option.is_some(decl.group) =>
      Option.bind(Typ.unfold_recursive(ctx, ty), ~f=ty =>
        switch (Typ.term_of(ty)) {
        | Sum(ctrs) => Some(([], ctrs))
        | _ => None
        }
      )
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
  decl.reexport
    ? ctx
    : (
      switch (constructors(decl.at, decl)) {
      | Some((param_groups, ctrs)) =>
        Ctx.add_ctrs_with_params(ctx, decl.name, param_groups, ctrs)
      | None => ctx
      }
    );
