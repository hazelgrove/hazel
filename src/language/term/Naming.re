open Core;

/* A name and its arguments, as a type. */
let applied = ({ name, args }: IdTagged.IdTag.called): Typ.t =>
  List.fold(args, ~init=name, ~f=(fn, arg) =>
    TypParamAp(fn, arg) |> Typ.temp
  );

/* Whether the written name of [x] means it where ctx is in scope: as a type's,
   or as the start of a path. */
let is_readable = (~as_root: bool, ctx: Ctx.t, x: TyVar.t): bool =>
  Option.exists(Typ.read_in(~as_root, ctx, x), ~f=TyVar.equal(x));

/* The same for a free variable of a type: a value is one only as the start of a
   path. */
let is_free_var_readable = (ctx: Ctx.t, x: TyVar.t): bool =>
  is_readable(
    ~as_root=Option.is_some(Ctx.lookup_var_named(ctx, x)),
    ctx,
    x,
  );

/* Whether the path [name] (`T`, `M.T`) can be read where ctx is in scope. */
let can_read = (ctx: Ctx.t, name: Typ.t): bool =>
  Option.exists(
    Typ.long_path_root(name),
    ~f=is_readable(~as_root=Option.is_none(Typ.var_of(name)), ctx),
  );

/* Whether [name] is a variable no binding was found for. */
let is_as_written = (name: Typ.t): bool =>
  Typ.long_path_root(name)
  |> Option.exists(~f=root => Option.is_some(TyVar.as_written(root)));

let same_type = (ctx: Ctx.t, a: Typ.t, b: Typ.t): bool =>
  Typ.equal_up_to_aliases(ctx, a, b);

/* What [ty] is written as, if that is a name, or one applied to arguments. */
let written_name = (ty: Typ.t): option(IdTagged.IdTag.called) => {
  let rec go = (~args, ty: Typ.t): option(IdTagged.IdTag.called) =>
    switch (Typ.name_of(ty), Typ.term_of(ty)) {
    | (Some(name), _) =>
      Some({
        name,
        args,
      })
    | (None, TypParamAp(fn, arg)) => go(~args=[arg, ...args], fn)
    | (None, Parens(ty) | Projector(_, ty)) => go(~args, ty)
    /* Any other type is written out. */
    | (None, _) => None
    };
  go(~args=[], ty);
};

/* The names in ctx that are defined as another name, or as one applied to
   arguments, each with that, a path as Typ.canonical_path has it: aliases, and
   type members of modules. Not those of
   a module that has one of the signatures [within], those in the type shown: in
   what `M` is, `type U = M.U` says nothing. Whether one can be read is left to
   who uses it: it is asked in the scope there, and of the few that are of use,
   as it goes through ctx. */
let definitions_in =
    (~within: list(Typ.t), ctx: Ctx.t)
    : list((Typ.t, IdTagged.IdTag.called)) => {
  /* Look through every level of a module, stopping at a recursive
     signature already on this path. A recursive family can change its
     arguments on each visit, so compare its heads. Two values sharing
     a signature below the same root introduce the same definitions.
     Their paths are readable in the same scopes, so keep the first. */
  let members_of = (path, typ) => {
    let seen = ObjectTable.create();
    let rec go = (~parents, path: Typ.t, typ: Typ.t) =>
      switch (Typ.head_sig(ctx, typ)) {
      | None => []
      | Some(s) when Option.is_some(ObjectTable.find(seen, s)) => []
      | Some(_) when List.exists(within, ~f=same_type(ctx, typ)) => []
      | Some(s) =>
        ObjectTable.set(seen, s, ());
        let head = Typ.recursive_head(Typ.weak_head_normalize(ctx, typ));
        switch (head) {
        | Some(h) when List.exists(parents, ~f=Typ.fast_equal(h)) => []
        | _ =>
          let parents = Option.to_list(head) @ parents;
          Typ.sig_members(s)
          |> List.concat_map(~f=(member: Sig.member) => {
               let at = label => Typ.project(path, [label]);
               switch (member) {
               | TypeManifest(label, def) => [(at(label), def)]
               | Val(label, typ) => go(~parents, at(label), typ)
               };
             });
        };
      };
    go(~parents=[], path, typ);
  };
  /* The search is shared by this suffix. Do not inspect the types of
     newer values which cannot introduce a name. */
  List.concat_map(
    Ctx.type_scope(ctx),
    ~f=
      fun
      | Ctx.TVarEntry({ name, kind: Singleton(def), _ }) => [
          (Var(name) |> Typ.temp, def),
        ]
      | VarEntry({ name, typ, _ }) => members_of(Var(name) |> Typ.temp, typ)
      | TVarEntry(_)
      | ConstructorEntry(_)
      | LivelitEntry(_) => [],
  )
  |> List.filter_map(~f=((other, def)) =>
       written_name(def)
       |> Option.map(~f=({ name, args }: IdTagged.IdTag.called) =>
            (
              other,
              {
                IdTagged.IdTag.name: Typ.canonical_path(ctx, name),
                args,
              },
            )
          )
     );
};

/* The labels that lead from the module [from] to [path], if it goes through
   it. */
let rec labels_after = (~from: Typ.t, path: Typ.t): option(list(string)) =>
  Typ.equal(from, path)
    ? Some([])
    : (
      switch (Typ.term_of(path)) {
      | ProdProjection(left, { term: Label(label), _ }) =>
        labels_after(~from, left)
        |> Option.map(~f=labels => labels @ [label])
      /* A path's root. */
      | _ => None
      }
    );

/* [path] through each other name of the module it starts at, or of one it goes
   through: `N.T` for `M.T` where `module N = M`. */
let through_other_names = (ctx: Ctx.t, path: Typ.t): list(Typ.t) =>
  switch (Typ.term_of(path)) {
  | ProdProjection(_) =>
    let canonical = Typ.canonical_path(ctx, path);
    let others =
      List.filter_map(
        ctx.entries,
        ~f=
          fun
          | Ctx.VarEntry({ name, stands_for: Some(module_), _ }) =>
            labels_after(~from=module_, canonical)
            |> Option.map(~f=Typ.project(Var(name) |> Typ.temp))
          | VarEntry({ stands_for: None, _ })
          | TVarEntry(_)
          | ConstructorEntry(_)
          | LivelitEntry(_) => None,
      );
    [canonical, ...others];
  /* The name of an alias. */
  | _ => []
  };

/* The names that stand for [called], which itself cannot be read here, whether
   they can be read or not: the same through another name of the module, and by
   their definitions, that name, or that name at those arguments. That two types
   are equal does not make the name of one the name of the other. */
let other_names =
    (
      definitions: Lazy.t(list((Typ.t, IdTagged.IdTag.called))),
      ctx: Ctx.t,
      { name, args }: IdTagged.IdTag.called,
    )
    : list(IdTagged.IdTag.called) => {
  let called = (name, args): IdTagged.IdTag.called => {
    name,
    args,
  };
  let canonical = Typ.canonical_path(ctx, name);
  List.map(through_other_names(ctx, name), ~f=name => called(name, args))
  @ List.filter_map(
      Lazy.force(definitions), ~f=((other, { name: name', args: args' })) =>
      if (Typ.fast_equal(canonical, name')) {
        switch (args') {
        | [] => Some(called(other, args))
        | [_, ..._] =>
          Option.some_if(
            List.equal(same_type(ctx), args, args'),
            called(other, []),
          )
        };
      } else {
        None;
      }
    );
};

/* [arg] without the variables that cannot be read here and stand for no type,
   unless the type it is an argument of has them as well. */
let nameable_arg = (ctx: Ctx.t, ~of_: Typ.t, arg: Typ.t): Typ.t => {
  /* A free variable may belong to a quantifier the display left
     out. Keep it if it occurs in the type itself, before normalizing
     an unbound name could turn it into an unknown. */
  let can_stay = x =>
    is_free_var_readable(ctx, x)
    || !Typ.is_bound(ctx, x)
    && List.mem(Typ.free_vars(of_), x, ~equal=TyVar.equal);
  if (List.for_all(Typ.free_vars(arg), ~f=can_stay)) {
    arg;
  } else {
    let needed = Typ.free_vars(Typ.normalize(ctx, of_));
    /* Written out, it still has its names. */
    let arg = Typ.normalize(ctx, arg);
    List.fold(Typ.free_vars(arg), ~init=arg, ~f=(arg, x) =>
      can_stay(x) || List.mem(needed, x, ~equal=TyVar.equal)
        ? arg
        : Typ.subst(
            Unknown(Internal) |> Typ.temp,
            Var(x) |> TPat.fresh,
            arg,
          )
    );
  };
};

/* A name chosen before this type line may be hidden in the group.
   An identity already reads in the preceding scope. */
let protect_outer = (~hidden, ctx, tp, def) => {
  let captured = x => is_free_var_readable(ctx, x) && hidden(x);
  !TPat.in_previous_scope(tp, def)
  && List.exists(Typ.free_vars(def), ~f=captured)
    ? TPat.temp(Nonrec(tp)) : tp;
};

/* What was shown in one scope, so that a type in many places is gone through
   once. */
type scope = {
  ctx: Ctx.t,
  shown: TypWalk.visits(Typ.t),
  /* The scope around it, and the names that are bound since. */
  around: option((scope, list(TyVar.t))),
};
let new_scope = (~around=?, ctx: Ctx.t): scope => {
  ctx,
  shown:
    switch (around) {
    | Some((scope, _)) => TypWalk.beside(scope.shown)
    | None => TypWalk.visits()
    },
  around,
};

/* What an item of a closed signature declares, and the name its mentions have
   while the signature is gone through: one that nothing around it has, as a
   signature can be inside a copy of itself. */
type declared = {
  root: Grammar.member_root,
  name: TyVar.t,
  id: Id.t,
};

/* [definitions]: those of [definitions_in], for the whole of the type shown. */
let rec called =
        (
          ~fuel=1000,
          ~definitions: Lazy.t(list((Typ.t, IdTagged.IdTag.called))),
          scope: scope,
          ty: Typ.t,
        )
        : Typ.t =>
  TypWalk.visit(
    scope.shown,
    ty,
    () => {
      let here = () => called_in_scope(~fuel, ~definitions, scope, ty);
      switch (scope.around) {
      /* What it is called outside, if the names in that mean the same here. */
      | Some((outer, names))
          when
            !
              List.exists(
                Typ.mentioned_vars(ty),
                ~f=List.mem(names, ~equal=TyVar.equal),
              ) =>
        let outside = called(~fuel, ~definitions, outer, ty);
        let hidden = x =>
          List.exists(names, ~f=name =>
            String.equal(TyVar.written(name), TyVar.written(x))
          );
        List.exists(Typ.free_vars(outside), ~f=hidden) ? here() : outside;
      | Some(_)
      | None => here()
      };
    },
  )
and called_in_scope = (~fuel, ~definitions, scope, ty) => {
  let ctx = scope.ctx;
  let go = called(~fuel, ~definitions, scope);
  let under = (tp: TPat.t): (Typ.t => Typ.t) =>
    called(
      ~fuel,
      ~definitions,
      new_scope(
        ~around=(scope, TPat.tyvars_of(tp)),
        Typ.bind_binders(ctx, TPat.binders_of(tp)),
      ),
    );
  let (term, rewrap) = Typ.unwrap(ty);
  /* By one of [names], if one can be read here and is this type. */
  let by_name =
      (~is_usable=can_read(ctx), names: list(IdTagged.IdTag.called))
      : option(Typ.t) =>
    List.find_map(names, ~f=({ name, args } as called) =>
      if (is_usable(name)) {
        let by = {
          ...called,
          args:
            List.map(args, ~f=arg =>
              nameable_arg(ctx, ~of_=ty, Typ.apply_written_abs(arg))
            ),
        };
        same_type(ctx, applied(by), ty)
          ? Some(
              applied({
                name,
                args: List.map(by.args, ~f=go),
              }),
            )
          : None;
      } else {
        None;
      }
    );
  /* A variable that is no alias is its own definition, and what nothing binds
     has none. */
  let definition_of = (name: Typ.t): option(Typ.t) =>
    switch (Typ.var_of(name)) {
    | Some(x) =>
      switch (Ctx.lookup_tvar(ctx, x)) {
      /* An internal placeholder, e.g. a binder the typfun still
         leaves blank, supplies no definition to write in its place. */
      | Some(Singleton({ term: Unknown(Internal), _ })) => None
      | Some(Singleton(ty)) => Some(ty)
      | Some(Abstract | Called(_))
      | None => None
      }
    | None =>
      Option.first_some(
        Typ.member_definition(ctx, name),
        Some(Typ.weak_head_normalize(ctx, name))
        |> Option.filter(~f=ty =>
             !Typ.is_unknown(ty) && !Typ.fast_equal(ty, name)
           ),
      )
    };
  /* That, at the arguments the name is applied to. */
  let defined_as = ({ name, args }: IdTagged.IdTag.called): option(Typ.t) =>
    definition_of(name)
    |> Option.map(~f=definition =>
         Typ.is_unknown(definition)
           ? definition
           : List.fold(args, ~init=definition, ~f=(fn, arg) =>
               Typ.beta(fn, arg)
               |> Option.value(~default=TypParamAp(fn, arg) |> Typ.temp)
             )
             |> Typ.apply_written_abs
       );
  /* The names that a name is defined as, one by the other: `T` and `U` of `M.V`
     where `type T = U; type V = T`. */
  let rec names_behind = (~fuel, called): list(IdTagged.IdTag.called) =>
    switch (Option.bind(defined_as(called), ~f=written_name)) {
    | Some(next) when fuel > 0 => [
        next,
        ...names_behind(~fuel=fuel - 1, next),
      ]
    | Some(_)
    | None => []
    };
  let is_recursive = name =>
    Option.bind(definition_of(name), ~f=Typ.recursive_head) |> Option.is_some;
  let otherwise = (~itself, ~written_out: unit => Typ.t): Typ.t => {
    let names = itself @ Typ.names_of(ty);
    switch (by_name(names)) {
    | Some(ty) => ty
    | None =>
      switch (
        by_name(List.concat_map(names, ~f=other_names(definitions, ctx)))
      ) {
      | Some(ty) => ty
      | None =>
        let behind = List.concat_map(names, ~f=names_behind(~fuel));
        switch (by_name(behind)) {
        | Some(ty) => ty
        | None =>
          /* Its definition has the type in it again, so a recursive type keeps
             a name that is hidden here, which is shown with a tag. */
          by_name(~is_usable=is_recursive, names @ behind)
          |> Option.value_or_thunk(~default=written_out)
        };
      }
    };
  };
  let structure = (): Typ.t =>
    switch (term) {
    | Var(_)
    /* It leads to no member of a signature around the type. */
    | TypeMember(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Deferral
    | Label(_) => ty
    | ProofOf(e) =>
      let called_in = (ctx, ty) =>
        called(~fuel, ~definitions, new_scope(ctx), ty);
      ProofOf(
        Typ.map_types_in_exp(
          {
            f_typ: called_in,
            f_binder: (ctx, tp) =>
              Typ.bind_binders(ctx, TPat.binders_of(tp)),
            f_decl: (~forward, ctx, tp, def) => {
              let (inside, ctx) = Typ.bind_alias(~forward, ctx, tp, def);
              (ctx, tp, called_in(inside, def));
            },
          },
          ctx,
          e,
        ),
      )
      |> rewrap;
    | Rec(tp, body) => Rec(tp, under(tp, body)) |> rewrap
    | Poly(tp, body) => Poly(tp, under(tp, body)) |> rewrap
    | TypAbs(tp, body) => TypAbs(tp, under(tp, body)) |> rewrap
    | Parens(ty) =>
      let shown = go(ty);
      /* An entry `(?)` says that it has no label, and so does a name for it. */
      Typ.is_unknown(ty) && !Typ.is_unknown(shown)
        ? shown : Parens(shown) |> rewrap;
    | Projector(data, ty) => Projector(data, go(ty)) |> rewrap
    | List(ty) => List(go(ty)) |> rewrap
    | ProdProjection(ty, label) => ProdProjection(go(ty), label) |> rewrap
    | ProdExtension(t1, t2) => ProdExtension(go(t1), go(t2)) |> rewrap
    | Arrow(t1, t2) => Arrow(go(t1), go(t2)) |> rewrap
    | TypParamAp(fn, arg) =>
      TypParamAp(go(fn), go(nameable_arg(ctx, ~of_=ty, arg))) |> rewrap
    | Sum(sm) => Sum(ConstructorMap.map_preserving(go, sm)) |> rewrap
    | Prod(tys) => Prod(TupleEntry.map_types(go, tys)) |> rewrap
    | TypTuple(tys) => TypTuple(List.map(~f=go, tys)) |> rewrap
    | Sig(Closed(items)) =>
      Sig(Closed(closed_items(~fuel, ~definitions, scope, items))) |> rewrap
    | Sig(Open(items)) =>
      Sig(Open(written_items(~fuel, ~definitions, scope, items))) |> rewrap
    };
  /* What a name or a path that cannot be read here is defined as, at the
     arguments it is applied to. One step, as that can have a name here. */
  let defined = (called_: IdTagged.IdTag.called): Typ.t =>
    switch (defined_as(called_)) {
    | None => structure()
    | Some(_) when fuel <= 0 => structure()
    | Some(definition) =>
      called(~fuel=fuel - 1, ~definitions, scope, definition)
    };
  switch (written_name(ty)) {
  /* A name as written means what it reads as. */
  | Some({ name, _ }) when can_read(ctx, name) || is_as_written(name) =>
    /* It can be all that is left of another name, as `a` is of `F(a)` where
       `type F(a) = a`. */
    switch (by_name(IdTagged.called(ty))) {
    | Some(ty) => ty
    | None => structure()
    }
  | Some(itself) =>
    otherwise(~itself=[itself], ~written_out=() => defined(itself))
  | None => otherwise(~itself=[], ~written_out=structure)
  };
}
/* A member is a name like any other while its signature is gone through: a
   reference to it is made one, that ctx has with its definition or its type, and
   a reference again at the end. */
and closed_items =
    (~fuel, ~definitions, scope, items: ClosedSig.t(Sig.t))
    : ClosedSig.t(Sig.t) => {
  let declared = (item: Sig.t): option(declared) => {
    let declared = (root, written, id) => {
      root,
      name: Typ.unshadowed(scope.ctx, TyVar.at(written, Binder(id))),
      id,
    };
    switch (item.term) {
    | SigType(tp, _) =>
      TPat.alias_head(tp)
      |> Option.map(~f=((x, head, _)) => {
           let x = TyVar.written(x);
           declared(TypeRoot(x), x, TPat.rep_id(head));
         })
    | SigLet(_)
    | SigModule(_) =>
      Sig.declared_value(item)
      |> Option.map(~f=((x, id)) => declared(ValueRoot(x), x, id))
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => None
    };
  };
  let items =
    List.map(ClosedSig.items(items), ~f=item => (item, declared(item)));
  let all = List.filter_map(items, ~f=snd);
  let siblings =
    List.fold(
      all, ~init=Ctx.TyVarMap.empty, ~f=(siblings, { root, name, _ }) =>
      Ctx.TyVarMap.set(siblings, ~key=name, ~data=root)
    );
  let names = List.map(all, ~f=({ name, _ }) => name);
  let bind_type = (~kind: Ctx.kind, ctx, { name, id, _ }) =>
    Ctx.extend_tvar(
      ctx,
      {
        name,
        in_term: name,
        id,
        written_at: IdTagged.place_of_id(id),
        kind,
        typ_kind: Type,
      },
    );
  let bind = (ctx, { root, name, id } as declared, typ) =>
    switch (root) {
    | TypeRoot(_) => bind_type(~kind=Singleton(typ), ctx, declared)
    | ValueRoot(_) =>
      fst(Typ.bind_value(ctx, ~name, ~id, ~typ, ~custom_statics=None))
    };
  /* Only type definitions can refer to a later name. Remember the
     scope at the line as well, for values and nonrec definitions. */
  let ctx =
    List.fold(all, ~init=scope.ctx, ~f=(ctx, { root, _ } as declared) =>
      switch (root) {
      | TypeRoot(_) => bind_type(~kind=Abstract, ctx, declared)
      | ValueRoot(_) => ctx
      }
    );
  /* One of each for all the items, which can have parts in common. */
  let opened = Typ.of_member_refs(~siblings);
  let closed = Typ.to_member_refs(~siblings);
  List.folding_map(
    items,
    ~init=(scope, new_scope(~around=(scope, names), ctx)),
    ~f=((before, inside), (item, declared)) => {
      let item = Sig.map_typ(opened, item);
      let below = scope =>
        switch (declared, Sig.typ_of_item(item)) {
        | (Some({ name, _ } as declared), Some(typ)) =>
          new_scope(
            ~around=(scope, [name]),
            bind(scope.ctx, declared, typ),
          )
        | (Some(_), None)
        | (None, _) => scope
        };
      let show = (scope, ty) => called(~fuel, ~definitions, scope, ty);
      let shown =
        switch (item.term) {
        | SigType(tp, def) =>
          /* A closed item says which binder every name means. Use
             nonrec precisely when reading it back would otherwise
             capture a name from before this line. */
          let forward = x =>
            Ctx.TyVarMap.mem(siblings, x)
            && !is_free_var_readable(before.ctx, x);
          if (List.exists(Typ.mentioned_vars(def), ~f=forward)) {
            Sig.map_typ(show(inside), item);
          } else {
            let def = show(before, def);
            let hidden = x => !is_free_var_readable(inside.ctx, x);
            let tp = protect_outer(~hidden, before.ctx, tp, def);
            {
              ...item,
              term: SigType(tp, def),
            };
          };
        | _ => Sig.map_typ(show(before), item)
        };
      ((below(before), below(inside)), Sig.map_typ(closed, shown));
    },
  )
  |> ClosedSig.of_items;
}
/* Type definitions can name siblings on either side of them. */
and written_items = (~fuel, ~definitions, scope, items: list(Sig.t)) => {
  let (_, forward) =
    TypeItems.heads(scope.ctx, TypeItems.of_signature(items));
  List.folding_map(
    items,
    ~init=scope.ctx,
    ~f=(ctx, item: Sig.t) => {
      let shown = ctx => called(~fuel, ~definitions, new_scope(ctx));
      switch (item.term) {
      | SigType(tp, def) =>
        let (inside, ctx) = Typ.bind_alias(~forward, ctx, tp, def);
        (ctx, Sig.map_typ(shown(inside), item));
      | SigLet(_)
      | SigModule(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => (
          Typ.bind_sig_value(ctx, item),
          Sig.map_typ(shown(ctx), item),
        )
      };
    },
  );
};

/* The signatures in [ty], itself among them. */
let signatures_in = (ty: Typ.t): list(Typ.t) => {
  let found = ref([]);
  TypWalk.each(
    ty =>
      switch (Typ.term_of(ty)) {
      | Sig(_) => found := [ty, ...found^]
      /* No other form is one. */
      | _ => ()
      },
    ty,
  );
  found^;
};

/* Types shown in one scope, e.g. all the rows of the context panel, can
   share the search for other names. A signature shown in a type excludes
   its own members from that search, so gets its own answer. */
let definitions_by_scope:
  Util.PhysMemo.t(list(Ctx.entry), list((Typ.t, IdTagged.IdTag.called))) =
  Util.PhysMemo.create();

let called_here = (ctx: Ctx.t, ty: Typ.t): Typ.t => {
  let definitions =
    lazy(
      switch (signatures_in(ty)) {
      | [] =>
        Util.PhysMemo.find_or_add(
          definitions_by_scope, Ctx.type_scope(ctx), ~compute=() =>
          definitions_in(~within=[], ctx)
        )
      | within => definitions_in(~within, ctx)
      }
    );
  called(~definitions, new_scope(ctx), ty);
};

/* ctx for showing the definition of the alias [name] in it, which is not to be
   shown as that alias, and where the name can still mean the type itself. */
let defining = (ctx: Ctx.t, name: TyVar.t): Ctx.t =>
  Ctx.lookup_tvar_entry(ctx, name)
  |> Option.value_map(~default=ctx, ~f=entry =>
       Ctx.extend_tvar(
         ctx,
         {
           ...entry,
           kind: Abstract,
         },
       )
     );

/* Applied first, as that can put an argument under a binder of a name in it. */
let called_applied = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  called_here(ctx, Typ.as_displayed(ty));

let disagreement = (ctx: Ctx.t, ty: Typ.t): option((Typ.t, Typ.t)) =>
  switch (IdTagged.names(ty)) {
  | Disagree([x, y]) when can_read(ctx, x) && can_read(ctx, y) =>
    Some((x, y))
  | Disagree(_)
  | Names(_) => None
  };

let show = (~ctx=Ctx.empty, tys: list(Typ.t)) => {
  let called_here = called_applied(ctx);
  let shown = Typ.show_vars_in(~ctx, List.map(tys, ~f=called_here));
  ty => shown(called_here(ty));
};

/* An expression's types, each in the scope of the types and values the
   expression itself binds around it (such as a `typfun` or the items of a
   module value). A type that many of its places hold is gone through once where
   the names in scope are the same, and stays one object. */
let exp = (ctx: Ctx.t, exp: TermBase.Exp.t): TermBase.Exp.t => {
  let called_in = ObjectTable.create();
  let called_in_none = ObjectTable.create();
  let f_typ = (ctx, ty) => {
    let table =
      switch (Ctx.type_scope(ctx)) {
      /* No object, so no key. */
      | [] => called_in_none
      | [_, ..._] as scope =>
        ObjectTable.find_or_add(called_in, scope, ObjectTable.create)
      };
    ObjectTable.find_or_add(table, ty, () => called_here(ctx, ty));
  };
  Typ.map_types_in_exp(
    {
      f_typ,
      f_binder: (ctx, tp) => Typ.bind_binders(ctx, TPat.binders_of(tp)),
      f_decl: (~forward, ctx, tp, def) => {
        let def = Typ.item_as_written(~forward, ctx, tp, def);
        let (inside, below) = Typ.bind_alias(~forward, ctx, tp, def);
        let def = called_here(inside, def);
        let hidden = x =>
          Option.is_some(TyVar.site(x))
          && Option.exists(
               Ctx.TyVarMap.find(
                 forward,
                 TyVar.of_written(TyVar.written(x)),
               ),
               ~f=item =>
               !TyVar.equal(item.name, x)
             );
        (below, protect_outer(~hidden, ctx, tp, def), def);
      },
    },
    ctx,
    exp,
  );
};

let any = (ctx: Ctx.t, any: TermBase.Any.t): TermBase.Any.t =>
  TermBase.Any.map_term(
    ~f_typ=(_, ty) => called_here(ctx, ty),
    ~f_exp=(_, e) => exp(ctx, e),
    any,
  );
