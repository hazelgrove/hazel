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

/* How many modules deep a type member is looked for. */
let depth_of_members = 3;

/* The entries of [ctx] that can be read where [ctx] is in scope, in one pass:
   each newest type binding and each newest value binding that no newer
   leading type hides as a path root. */
let fold_readable =
    (
      ctx: Ctx.t,
      ~init: 'a,
      ~on_type: ('a, Ctx.tvar_entry) => 'a,
      ~on_var: ('a, Ctx.var_entry) => 'a,
    )
    : 'a => {
  let (acc, _, _, _) =
    List.fold(
      ctx.entries,
      ~init=(init, String.Set.empty, String.Set.empty, String.Set.empty),
      ~f=((acc, seen_types, leading_types, seen_vars), entry) =>
      switch (entry) {
      | Ctx.TVarEntry({ name, _ } as tv) =>
        let w = TyVar.written(name);
        if (Set.mem(seen_types, w)) {
          (acc, seen_types, leading_types, seen_vars);
        } else {
          let leading_types =
            Typ.is_path_root(ctx, entry)
              ? Set.add(leading_types, w) : leading_types;
          (
            on_type(acc, tv),
            Set.add(seen_types, w),
            leading_types,
            seen_vars,
          );
        };
      | VarEntry({ name, _ } as v) =>
        let w = TyVar.written(name);
        if (Set.mem(seen_vars, w)) {
          (acc, seen_types, leading_types, seen_vars);
        } else {
          let acc = Set.mem(leading_types, w) ? acc : on_var(acc, v);
          (acc, seen_types, leading_types, Set.add(seen_vars, w));
        };
      | ConstructorEntry(_)
      | LivelitEntry(_) => (acc, seen_types, leading_types, seen_vars)
      }
    );
  acc;
};

/* Group [items] by [key], keeping each bucket in the order of [items]. */
let index_by =
    (~key: 'a => option('k), items: list('a)): Hashtbl.t('k, list('a)) => {
  let table = Hashtbl.Poly.create();
  List.iter(List.rev(items), ~f=item =>
    Option.iter(key(item), ~f=k =>
      Hashtbl.set(
        table,
        ~key=k,
        ~data=[item, ...Option.value(Hashtbl.find(table, k), ~default=[])],
      )
    )
  );
  table;
};

/* The names that can be read where ctx is in scope, each with the name it is
   defined as (if it is defined as a name or application of one), indexed by
   the canonical root of that name. Not those of a module that has one of the
   signatures [within], those in the type shown: in what `M` is, `type U = M.U`
   says nothing. */
let definitions_in =
    (~within: list(Typ.t), ctx: Ctx.t)
    : Hashtbl.t(TyVar.t, list((Typ.t, Typ.t, list(Typ.t)))) => {
  let rec members_of = (~depth, path: Typ.t, typ: Typ.t) =>
    if (depth == 0) {
      [];
    } else {
      switch (Typ.as_sig(ctx, typ)) {
      | None => []
      | Some(_) when List.exists(within, ~f=same_type(ctx, typ)) => []
      | Some(items) =>
        Typ.sig_members(~self=path, Closed(items))
        |> List.concat_map(~f=(member: Sig.member) => {
             let at = label => Typ.project(path, [label]);
             switch (member) {
             | TypeManifest(label, def) => [(at(label), def)]
             | Val(label, typ) =>
               members_of(~depth=depth - 1, at(label), typ)
             };
           })
      };
    };
  let defs =
    fold_readable(
      ctx,
      ~init=[],
      ~on_type=
        (acc, { name, kind, _ }) =>
          switch (kind) {
          | Singleton(def) => [[(Var(name) |> Typ.temp, def)], ...acc]
          | Abstract => acc
          },
      ~on_var=
        (acc, { name, typ, _ }) =>
          switch (
            members_of(~depth=depth_of_members, Var(name) |> Typ.temp, typ)
          ) {
          | [] => acc
          | [_, ..._] as members => [members, ...acc]
          },
    )
    |> List.rev
    |> List.concat
    |> List.filter_map(~f=((other, def)) =>
         written_name(def)
         |> Option.map(
              ~f=({ name: name', args: args' }: IdTagged.IdTag.called) =>
              (other, Typ.canonical_path(ctx, name'), args')
            )
       );
  index_by(
    ~key=((_, canonical, _)) => Typ.long_path_root(canonical),
    defs,
  );
};

/* Readable second names for modules in [ctx], each with the canonical path it
   stands for, indexed by the root of that canonical path. */
let module_aliases_in =
    (ctx: Ctx.t): Hashtbl.t(TyVar.t, list((Typ.t, Typ.t))) =>
  fold_readable(
    ctx,
    ~init=[],
    ~on_type=(acc, _) => acc,
    ~on_var=
      (acc, { name, stands_for, _ } as v) =>
        switch (stands_for) {
        | Some(_)
            when
              Typ.is_path_root(ctx, VarEntry(v))
              || is_readable(~as_root=true, ctx, name) =>
          let name: Typ.t = Var(name) |> Typ.temp;
          [(name, Typ.canonical_path(ctx, name)), ...acc];
        | Some(_)
        | None => acc
        },
  )
  |> List.rev
  |> index_by(~key=((_, from)) => Typ.long_path_root(from));

type in_scope = {
  definitions:
    Lazy.t(Hashtbl.t(TyVar.t, list((Typ.t, Typ.t, list(Typ.t))))),
  aliases: Lazy.t(Hashtbl.t(TyVar.t, list((Typ.t, Typ.t)))),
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
   through, that can be read here: `N.T` for `M.T` where `module N = M`. */
let through_other_names =
    (
      aliases: Lazy.t(Hashtbl.t(TyVar.t, list((Typ.t, Typ.t)))),
      ctx: Ctx.t,
      path: Typ.t,
    )
    : list(Typ.t) =>
  switch (Typ.term_of(path)) {
  | ProdProjection(_) =>
    let canonical = Typ.canonical_path(ctx, path);
    let own = can_read(ctx, canonical) ? [canonical] : [];
    let matching =
      Typ.long_path_root(canonical)
      |> Option.bind(~f=Hashtbl.find(Lazy.force(aliases)))
      |> Option.value(~default=[]);
    own
    @ List.filter_map(matching, ~f=((name, from)) =>
        labels_after(~from, canonical) |> Option.map(~f=Typ.project(name))
      );
  /* The name of an alias. */
  | _ => []
  };

/* The names that stand for [called], which itself cannot be read here: the
   same through another name of the module, and by their definitions, that name,
   or that name at those arguments. That two types are equal does not make the
   name of one the name of the other. */
let other_names =
    (
      { definitions, aliases }: in_scope,
      ctx: Ctx.t,
      { name, args }: IdTagged.IdTag.called,
    )
    : list(IdTagged.IdTag.called) => {
  let called = (name, args): IdTagged.IdTag.called => {
    name,
    args,
  };
  let canonical = Typ.canonical_path(ctx, name);
  let matching =
    Typ.long_path_root(canonical)
    |> Option.bind(~f=Hashtbl.find(Lazy.force(definitions)))
    |> Option.value(~default=[]);
  List.map(through_other_names(aliases, ctx, name), ~f=name =>
    called(name, args)
  )
  @ List.filter_map(matching, ~f=((other, canonical', args')) =>
      if (Typ.fast_equal(canonical, canonical')) {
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
let nameable_arg =
    (~can_stay: TyVar.t => bool, ctx: Ctx.t, ~of_: Typ.t, arg: Typ.t): Typ.t =>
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

/* [definitions]: those of [definitions_in] and [module_aliases_in], for the
   whole of the type shown. */
let rec called =
        (~fuel=1000, ~definitions: in_scope, scope: scope, ty: Typ.t): Typ.t =>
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
        Typ.bind_shown(ctx, tp),
      ),
    );
  let (term, rewrap) = Typ.unwrap(ty);
  /* By one of [names], if one can be read here and is this type. */
  let by_name = (names: list(IdTagged.IdTag.called)): option(Typ.t) =>
    List.find_map(names, ~f=({ name, args } as called) =>
      if (can_read(ctx, name)) {
        let by = {
          ...called,
          args:
            List.map(args, ~f=arg =>
              nameable_arg(
                ~can_stay=is_free_var_readable(ctx),
                ctx,
                ~of_=ty,
                Typ.apply_written_abs(arg),
              )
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
  let otherwise = (~itself, ~written_out: unit => Typ.t): Typ.t => {
    let names = itself @ Typ.names_of(ty);
    switch (by_name(names)) {
    | Some(ty) => ty
    | None =>
      switch (
        by_name(List.concat_map(names, ~f=other_names(definitions, ctx)))
      ) {
      | Some(ty) => ty
      | None => written_out()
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
            f_binder: Typ.bind_shown,
            f_decl: (ctx, tp, def) => {
              let (head, params) = Typ.head_and_params(tp);
              let (inside, ctx) =
                Typ.bind_shown_alias(ctx, head, ~params, def);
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
    | Parens(ty) => Parens(go(ty)) |> rewrap
    | Projector(data, ty) => Projector(data, go(ty)) |> rewrap
    | List(ty) => List(go(ty)) |> rewrap
    | ProdProjection(ty, label) => ProdProjection(go(ty), label) |> rewrap
    | ProdExtension(t1, t2) => ProdExtension(go(t1), go(t2)) |> rewrap
    | Arrow(t1, t2) => Arrow(go(t1), go(t2)) |> rewrap
    | TypParamAp(fn, arg) =>
      /* What nothing binds here can have its name for the reader already. */
      let can_stay = x =>
        is_free_var_readable(ctx, x) || !Typ.is_bound(ctx, x);
      TypParamAp(go(fn), go(nameable_arg(~can_stay, ctx, ~of_=ty, arg)))
      |> rewrap;
    | Sum(sm) => Sum(ConstructorMap.map_preserving(go, sm)) |> rewrap
    | Prod(tys) => Prod(List.map(~f=TupleEntry.map_type(go), tys)) |> rewrap
    | TypTuple(tys) => TypTuple(List.map(~f=go, tys)) |> rewrap
    | Sig(Closed(items)) =>
      Sig(Closed(closed_items(~fuel, ~definitions, scope, items))) |> rewrap
    | Sig(Open(items)) =>
      Sig(Open(written_items(~fuel, ~definitions, scope, items))) |> rewrap
    };
  /* What a name or a path that cannot be read here is defined as, at the
     arguments it is applied to. One step, as that can have a name here. */
  let defined = ({ name, args }: IdTagged.IdTag.called): Typ.t => {
    let definition =
      switch (Typ.var_of(name)) {
      | Some(x) => Ctx.lookup_alias(ctx, x) |> Option.value(~default=name)
      | None => Typ.path_definition(ctx, name)
      };
    /* A variable that is no alias is its own definition, and what nothing
       binds has none. */
    if (fuel <= 0
        || Typ.fast_equal(definition, name)
        || Typ.is_unknown(definition)) {
      structure();
    } else {
      List.fold(args, ~init=definition, ~f=(fn, arg) =>
        Typ.beta(fn, arg)
        |> Option.value(~default=TypParamAp(fn, arg) |> Typ.temp)
      )
      |> Typ.apply_written_abs
      |> called(~fuel=fuel - 1, ~definitions, scope);
    };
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
      Typ.declared_value(item)
      |> Option.map(~f=((x, id)) => declared(ValueRoot(x), x, id))
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => None
    };
  };
  let items =
    List.map(ClosedSig.items(items), ~f=item => (item, declared(item)));
  let all = List.filter_map(items, ~f=snd);
  let siblings = List.map(all, ~f=({ root, name, _ }) => (name, root));
  let names = List.map(siblings, ~f=fst);
  let bind_type = (~kind: Ctx.kind, ctx, { name, id, _ }) =>
    Ctx.extend_tvar(
      ctx,
      {
        name,
        in_term: name,
        id,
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
  /* A type is taken to be in scope in all items, so that no name outside is
     read next to a member of that name. What it is is known after it. */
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
    ~init=new_scope(~around=(scope, names), ctx),
    ~f=(inside, (item, declared)) => {
      let item = Sig.map_typ(opened, item);
      let below =
        switch (declared, Sig.typ_of_item(item)) {
        | (Some({ name, _ } as declared), Some(typ)) =>
          new_scope(
            ~around=(inside, [name]),
            bind(inside.ctx, declared, typ),
          )
        | (Some(_), None)
        | (None, _) => inside
        };
      (
        below,
        Sig.map_typ(
          ty => closed(called(~fuel, ~definitions, inside, ty)),
          item,
        ),
      );
    },
  )
  |> ClosedSig.of_items;
}
/* Of a signature in a type as written, each item is read below those before
   it. */
and written_items = (~fuel, ~definitions, scope, items: list(Sig.t)) =>
  List.folding_map(
    items,
    ~init=scope.ctx,
    ~f=(ctx, item: Sig.t) => {
      let shown = ctx => called(~fuel, ~definitions, new_scope(ctx));
      switch (item.term) {
      | SigType(tp, def) =>
        let (head, params) = Typ.head_and_params(tp);
        let (inside, ctx) = Typ.bind_shown_alias(ctx, head, ~params, def);
        (ctx, Sig.map_typ(shown(inside), item));
      | SigLet(_)
      | SigModule(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) =>
        let below =
          switch (Sig.member_of_item(item), Typ.declared_value(item)) {
          | (Some(Val(_, typ)), Some((name, id))) =>
            fst(Typ.bind_var(ctx, ~name, ~id, ~typ, ()))
          | (Some(Val(_)), None)
          | (Some(TypeManifest(_)) | None, _) => ctx
          };
        (below, Sig.map_typ(shown(ctx), item));
      };
    },
  );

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

let called_here = (ctx: Ctx.t, ty: Typ.t): Typ.t => {
  let definitions = {
    definitions: lazy(definitions_in(~within=signatures_in(ty), ctx)),
    aliases: lazy(module_aliases_in(ctx)),
  };
  called(~definitions, new_scope(ctx), ty);
};

/* ctx for showing the definition of the alias [name] in it, which is not to be
   shown as that alias, and where the name can still mean the type itself. */
let defining = (ctx: Ctx.t, name: TyVar.t): Ctx.t =>
  Ctx.lookup_tvar_named(ctx, name)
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
  called_here(ctx, Typ.apply_written_abs(ty));

let show = (~ctx=Ctx.empty, tys: list(Typ.t)) => {
  let called_here = called_applied(ctx);
  let shown = Typ.show_vars_in(~ctx, List.map(tys, ~f=called_here));
  ty => shown(called_here(ty));
};

/* An expression's types, each in the scope of the types and values the
   expression itself binds around it (such as a `typfun` or the items of a
   module value). */
let exp = (ctx: Ctx.t, exp: TermBase.Exp.t): TermBase.Exp.t =>
  Typ.map_types_in_exp(
    {
      f_typ: called_here,
      f_binder: Typ.bind_shown,
      f_decl: (ctx, tp, def) => {
        let (head, params) = Typ.head_and_params(tp);
        let (inside, ctx) = Typ.bind_shown_alias(ctx, head, ~params, def);
        (ctx, tp, called_here(inside, def));
      },
    },
    ctx,
    exp,
  );

let any = (ctx: Ctx.t, any: TermBase.Any.t): TermBase.Any.t =>
  TermBase.Any.map_term(
    ~f_typ=(_, ty) => called_here(ctx, ty),
    ~f_exp=(_, e) => exp(ctx, e),
    any,
  );
