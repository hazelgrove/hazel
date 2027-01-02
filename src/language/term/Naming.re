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

/* Read each root in the namespace chosen at its first selection.
   Arguments of a projected type function must also be readable. */
let rec can_read = (~as_root=false, ctx: Ctx.t, name: Typ.t): bool =>
  switch (Typ.term_of(name)) {
  | Var(x) => is_readable(~as_root, ctx, x)
  | Parens(t)
  | Projector(_, t) => can_read(~as_root, ctx, t)
  | Path(Select(t, _, _)) => can_read(~as_root=true, ctx, t)
  | Path(Literal(_)) => true
  | Path(Call(_) | Instantiate(_) | Narrow(_)) =>
    Option.is_none(
      TypWalk.find_root(~f=Fn.non(is_readable(~as_root=true, ctx)), name),
    )
    && List.is_empty(TypWalk.hidden_in(name))
    && List.for_all(TypWalk.path_types(name), ~f=t =>
         List.for_all(Typ.free_vars(t), ~f=is_free_var_readable(ctx))
       )
  | ProdProjection(t, _) => can_read(ctx, t)
  | TypParamAp(fn, arg) =>
    can_read(ctx, fn)
    && List.for_all(Typ.free_vars(arg), ~f=is_free_var_readable(ctx))
  | _ => false
  };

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

/* Aliases and type members of modules in ctx, each with its definition.
   Exclude those of
   a module that has one of the signatures [within], those in the type shown: in
   what `M` is, `type U = M.U` says nothing. Whether one can be read is left to
   who uses it: it is asked in the scope there, and of the few that are of use,
   as it goes through ctx. */
let definitions_in =
    (~within: list(Typ.t), ctx: Ctx.t): list((Typ.t, Typ.t)) => {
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
        let head = Typ.recursive_site(ctx, typ);
        /* The very same signature was excluded above. The same recursive
           definition at new arguments can have new definitions. Read those
           members once before stopping descent through its children. */
        let repeated =
          Option.exists(head, ~f=h => List.mem(parents, h, ~equal=Id.equal));
        let parents = Option.to_list(head) @ parents;
        /* Prefer the owner's own name to a longer route to it. */
        let (own, children) =
          List.fold_right(
            Typ.resolved_items(~ctx, ~self=path, s),
            ~init=([], []),
            ~f=(item, (own, children) as both) =>
            switch (Sig.member_of_item(item)) {
            | Some(TypeManifest(label, def)) =>
              let member = Typ.project(path, [label]);
              /* An elaborated value from M remembers T by its declaration
                 inside M. M.T names that binder, even when the definition
                 itself is not a name. */
              let own = [(member, def), ...own];
              let own =
                switch (Sig.declared_by(item)) {
                | Some((_, name)) =>
                  switch (TyVar.site(name)) {
                  | Some(Binder(id)) when !Id.equal(id, Id.invalid) => [
                      (member, Typ.temp(Var(name))),
                      ...own,
                    ]
                  | Some(Binder(_) | Builtin | PathRoot(_))
                  | None => own
                  }
                | None => own
                };
              (own, children);
            | Some(Val(label, typ)) => (own, [(label, typ), ...children])
            | Some(TypeAbstract(_))
            | None => both
            }
          );
        repeated
          ? own
          : own
            @ List.concat_map(children, ~f=((label, typ)) =>
                go(
                  ~parents,
                  Typ.project(~last=ModuleStep, path, [label]),
                  typ,
                )
              );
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
      | TheoremEntry(_)
      | LivelitEntry(_) => [],
  );
};

/* Only an explicit alias (including one with arguments) gives
   another name at a prefix. */
let aliases_in = (ctx, definitions) =>
  List.filter_map(definitions, ~f=((other, def)) =>
    written_name(def)
    |> Option.map(~f=({ name, args }: IdTagged.IdTag.called) =>
         (
           other,
           {
             IdTagged.IdTag.name: Typ.spelled_path(~at=ctx, ctx, name),
             args,
           },
         )
       )
  );

/* One step along an alias, including one at a prefix. Equivalence of
   definitions does not introduce an edge. Only arguments to the same
   written function are compared by type. Each with what was put in for it. */
let other_names = (definitions, ctx: Ctx.t, called: IdTagged.IdTag.called) => {
  let path = applied(called);
  let via = (from, to_) => {
    let (head, args) = Typ.head_and_args(from);
    let matches = name =>
      Typ.same_path(~same_type=same_type(ctx), from, name)
      || !List.is_empty(args)
      && {
        let (fn, given) = Typ.head_and_args(name);
        Typ.fast_equal(head, fn) && List.equal(same_type(ctx), args, given);
      };
    Typ.rebase(~find=name => Option.some_if(matches(name), to_), path)
    |> Option.bind(~f=written_name)
    |> Option.map(~f=name => (to_, name));
  };
  let canonical = Typ.spelled_path(~at=ctx, ctx, called.name);
  let first =
    phys_equal(canonical, called.name)
      ? []
      : [
        (
          canonical,
          {
            ...called,
            name: canonical,
          },
        ),
      ];
  let modules =
    List.concat_map(
      Ctx.type_scope(ctx),
      ~f=
        fun
        | Ctx.VarEntry(entry) =>
          List.filter_map(Typ.aliases_of(entry), ~f=((alias, from)) =>
            via(from, alias)
          )
        | TVarEntry(_)
        | ConstructorEntry(_)
        | TheoremEntry(_)
        | LivelitEntry(_) => [],
    );
  let definitions = Lazy.force(definitions);
  first
  @ modules
  @ List.filter_map(definitions, ~f=((alias, def)) =>
      via(applied(def), alias)
    )
  @ List.filter_map(definitions, ~f=((alias, def)) =>
      via(alias, applied(def))
    );
};

/* Try names in order of distance, including an unreadable intermediate
   name only as a way to reach the next. Each spelling is tried once.

   It ends, as an alias is put in once on the way to a name: where a module is a
   member of itself, each name would lead to a longer one. */
let choose_name = (~by_name, ~written_out, ~more, names) => {
  let seen = ref([]);
  let fresh = ((called, _)) => {
    let name = applied(called);
    if (List.exists(seen^, ~f=Typ.fast_equal(name))) {
      false;
    } else {
      seen := [name, ...seen^];
      true;
    };
  };
  let further = ((called, put_in)) =>
    List.filter_map(more(called), ~f=((alias, other)) =>
      List.mem(put_in, alias, ~equal=Typ.fast_equal)
        ? None : Some((other, [alias, ...put_in]))
    );
  let rec choose = names =>
    switch (by_name(List.map(names, ~f=fst))) {
    | Some(ty) => ty
    | None when List.is_empty(names) => written_out()
    | None =>
      choose(List.concat_map(names, ~f=further) |> List.filter(~f=fresh))
    };
  choose(List.map(names, ~f=name => (name, [])) |> List.filter(~f=fresh));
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

/* A variable that is no alias is its own definition, and what nothing binds
   has none. */
let definition_of = (ctx, name: Typ.t): option(Typ.t) =>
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
      Some(Typ.head(ctx, name))
      |> Option.filter(~f=ty =>
           !Typ.is_unknown(ty) && !Typ.fast_equal(ty, name)
         ),
    )
  };
/* That, at the arguments the name is applied to. */
let apply_definition = (definition, args) =>
  Typ.is_unknown(definition)
    ? definition
    : List.fold(args, ~init=definition, ~f=(fn, arg) =>
        Typ.beta(fn, arg)
        |> Option.value(~default=TypParamAp(fn, arg) |> Typ.temp)
      )
      |> Typ.apply_written_abs;

let defined_as = (ctx, { name, args }: IdTagged.IdTag.called) =>
  Option.map(definition_of(ctx, name), ~f=ty => apply_definition(ty, args));

/* When a recursive declaration is displayed at its name, the binder
   already lives there. Only that declaration may omit it. */
let alias_body = (~id, ~name, ty) =>
  switch (Typ.term_of(ty)) {
  | Rec(binder, body)
      when
        Id.equal(TPat.rep_id(binder), id)
        && Option.equal(
             TyVar.equal,
             TPat.tyvar_of_utpat(binder),
             Some(name),
           ) => body
  /* Only a matching recursive binder is unwrapped; every other type is
     already its own body. */
  | _ => ty
  };

/* On a type taken from a declaration the syntax of the use may be
   gone. The binder itself still identifies that declaration. The normal
   checks for scope and equality below apply to this name too. */
let recursive_name = (ctx, ty) =>
  /* As in Typ.names_of, Disagree means there is no single name.
     Preserve any names the checker supplied before trying the binder. */
  switch (IdTagged.names(ty), Typ.term_of(ty)) {
  | (Names([]), Rec(binder, _)) =>
    Option.bind(TPat.tyvar_of_utpat(binder), ~f=name =>
      switch (Ctx.lookup_tvar_entry(ctx, name)) {
      | Some({ kind: Singleton(_), id, _ })
          when Id.equal(id, TPat.rep_id(binder)) =>
        Some({
          IdTagged.IdTag.name: Typ.temp(Var(name)),
          args: [],
        })
      | Some({ kind: Singleton(_) | Abstract | Called(_), _ })
      | None => None
      }
    )
  /* Only an unnamed Rec carries a declaration binder to recover; any other
     form or already-named type has no binder name to supply here. */
  | (Disagree(_) | Names([_, ..._]), _)
  | (Names([]), _) => None
  };

/* Stop at an abstract member. A recursive name in the body is still a
   name, available to open again by a separate action. */
let definition = (ctx, ty) =>
  Option.bind(
    written_name(ty),
    ~f=by => {
      let body =
        switch (Typ.var_of(by.name)) {
        | Some(x) =>
          Option.bind(Ctx.lookup_tvar_entry(ctx, x), ~f=entry =>
            Option.map(
              definition_of(ctx, by.name),
              ~f=alias_body(~id=entry.id, ~name=x),
            )
          )
        | None => Typ.member_definition(ctx, by.name)
        };
      Option.map(body, ~f=definition =>
        lazy(apply_definition(definition, by.args))
      );
    },
  );

/* [definitions]: those of [definitions_in], for the whole of the type shown.
   [written_out]: the names around this that cannot be read, and that are defined by
   themselves. Such a one is written out once. */
let rec called =
        (~written_out=[], ~definitions, scope: scope, ty: Typ.t): Typ.t =>
  TypWalk.visit(
    scope.shown,
    ty,
    () => {
      let here = () => called_in_scope(~written_out, ~definitions, scope, ty);
      switch (scope.around) {
      /* What it is called outside, if the names in that mean the same here. */
      | Some((outer, names))
          when
            !
              List.exists(
                Typ.mentioned_vars(ty),
                ~f=List.mem(names, ~equal=TyVar.equal),
              ) =>
        let outside = called(~written_out, ~definitions, outer, ty);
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
and called_in_scope = (~written_out, ~definitions, scope, ty) => {
  let ctx = scope.ctx;
  let go = called(~written_out, ~definitions, scope);
  let under = (tp: TPat.t): (Typ.t => Typ.t) =>
    called(
      ~written_out,
      ~definitions,
      new_scope(
        ~around=(scope, TPat.tyvars_of(tp)),
        Typ.bind_binders(ctx, TPat.binders_of(tp)),
      ),
    );
  let (term, rewrap) = Typ.unwrap(ty);
  /* The name of a view or an explicit type argument can be
     shadowed while every value in the path is still in scope. */
  let name_in_scope = (by: IdTagged.IdTag.called) =>
    switch (by.name.term) {
    | Path(Select(_)) => {
        ...by,
        name: TypWalk.map_path_types(go, by.name),
      }
    | _ => by
    };
  /* By one of [names], if one can be read here and is this type. */
  let by_name = names => {
    let try_name =
        ({ name, args } as called: IdTagged.IdTag.called): option(Typ.t) =>
      switch (name.term) {
      /* A failed cast can name an abstract member after its enclosing
         module has disappeared. Its bound label needs no outer name. */
      | TypeMember(_)
      | Path(Select(_, TypeStep, _))
          when Option.is_some(Typ.dependency(name)) =>
        Some(
          applied({
            ...called,
            args: List.map(args, ~f=go),
          }),
        )
      | _ when can_read(ctx, name) =>
        /* After omitting an implicit poly, its parameters are free
           in the displayed body. Reading it binds them in order of
           first use. A recovered alias must keep that order, including
           when it ignores or permutes some of its arguments. */
        let unbound = t =>
          Typ.free_vars(~types_only=true, t)
          |> List.filter(~f=x => !Typ.is_bound(ctx, x));
        let needed = unbound(ty);
        let can_stay = x =>
          is_free_var_readable(ctx, x)
          || List.mem(needed, x, ~equal=TyVar.equal);
        let by = {
          ...called,
          args:
            List.map(args, ~f=arg =>
              nameable_arg(
                ~can_stay,
                ctx,
                ~of_=ty,
                Typ.apply_written_abs(arg),
              )
            ),
        };
        let named = applied(by);
        if (same_type(ctx, named, ty)
            && List.equal(TyVar.equal, needed, unbound(named))) {
          Some(
            applied({
              name,
              args: List.map(by.args, ~f=go),
            }),
          );
        } else {
          None;
        };
      | _ => None
      };
    List.find_map(names, ~f=c => try_name(name_in_scope(c)));
  };
  let defined_as = defined_as(ctx);
  let otherwise = (~itself, ~otherwise) =>
    choose_name(
      ~by_name,
      ~written_out=otherwise,
      ~more=
        name =>
          other_names(definitions, ctx, name)
          @ (
            Option.bind(defined_as(name), ~f=written_name)
            |> Option.map(~f=definition =>
                 (applied(definition), definition)
               )
            |> Option.to_list
          ),
      itself @ Typ.names_of(ty),
    );
  /* A member of a thing that has no name here is called by it, as `X~.n`. It is a thing,
     and no type to be written out. */
  let rec argument = (x: Typ.t): Typ.t =>
    switch (x.term) {
    | Prod(_) =>
      TypWalk.map_parts(t => argument(Typ.written_spelling(ctx, t)), x)
    | Path(Select(owner, ModuleStep, label))
        when !List.is_empty(TypWalk.hidden_in(Typ.hidden_in_scope(ctx, x))) => {
        ...x,
        term: Path(Select(argument(owner), ModuleStep, label)),
      }
    | _ => go(x)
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
    /* With the view that an argument needs to be passed. */
    | Path(Call(f, x)) =>
      Path(Call(go(f), argument(Typ.written_spelling(ctx, x)))) |> rewrap
    /* What a member is taken of is a thing too: `N~.J.T`. */
    | Path(Select(owner, step, label)) =>
      Path(Select(argument(owner), step, label)) |> rewrap
    | Path(_) => TypWalk.map_parts(go, ty)
    | ProdExtension(t1, t2) => ProdExtension(go(t1), go(t2)) |> rewrap
    | Arrow(t1, t2) => Arrow(go(t1), go(t2)) |> rewrap
    | TypParamAp(fn, arg) =>
      /* What nothing binds here can have its name for the reader already. */
      let can_stay = x =>
        is_free_var_readable(ctx, x) || !Typ.is_bound(ctx, x);
      TypParamAp(go(fn), go(nameable_arg(~can_stay, ctx, ~of_=ty, arg)))
      |> rewrap;
    | Sum(sm) => Sum(ConstructorMap.map_preserving(go, sm)) |> rewrap
    | Prod(tys) => Prod(TupleEntry.map_types(go, tys)) |> rewrap
    | TypTuple(tys) => TypTuple(List.map(~f=go, tys)) |> rewrap
    | Sig(Closed(items)) =>
      Sig(Closed(closed_items(~written_out, ~definitions, scope, items)))
      |> rewrap
    | Sig(Open(items)) =>
      Sig(Open(written_items(~written_out, ~definitions, scope, items)))
      |> rewrap
    };
  /* What a name or a path that cannot be read here is defined as, at the
     arguments it is applied to. One step, as that can have a name here. */
  let defined = (called_: IdTagged.IdTag.called): Typ.t =>
    switch (defined_as(called_)) {
    | None => structure()
    | Some(definition) =>
      let comes_back =
        Option.is_some(Typ.recursive_site(ctx, applied(called_)));
      if (comes_back
          && List.mem(written_out, called_.name, ~equal=Typ.fast_equal)) {
        structure();
      } else {
        let written_out =
          comes_back ? [called_.name, ...written_out] : written_out;
        called(~written_out, ~definitions, scope, definition);
      };
    };
  let in_scope = (itself: IdTagged.IdTag.called) => {
    ...itself,
    name: Typ.hidden_in_scope(ctx, itself.name),
  };
  switch (written_name(ty)) {
  | Some(itself) when !List.is_empty(TypWalk.hidden_in(itself.name)) =>
    otherwise(~itself=[in_scope(itself)], ~otherwise=() => defined(itself))
  /* A name as written means what it reads as. */
  | Some({ name, _ }) when can_read(ctx, name) || is_as_written(name) =>
    /* It can be all that is left of another name, as `a` is of `F(a)` where
       `type F(a) = a`. */
    switch (by_name(IdTagged.called(ty))) {
    | Some(ty) => ty
    | None => structure()
    }
  | Some(itself) =>
    otherwise(~itself=[itself], ~otherwise=() => defined(itself))
  | None =>
    otherwise(
      ~itself=Option.to_list(recursive_name(ctx, ty)),
      ~otherwise=structure,
    )
  };
}
/* A member is a name like any other while its signature is gone through: a
   reference to it is made one, that ctx has with its definition or its type, and
   a reference again at the end. */
and closed_items =
    (~written_out, ~definitions, scope, items: ClosedSig.t(Sig.t))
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
    | SigHole(_)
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
          ty => closed(called(~written_out, ~definitions, inside, ty)),
          item,
        ),
      );
    },
  )
  |> ClosedSig.of_items;
}
/* Of a signature in a type as written, each item is read below those before
   it. */
and written_items = (~written_out, ~definitions, scope, items: list(Sig.t)) =>
  List.folding_map(
    items,
    ~init=scope.ctx,
    ~f=(ctx, item: Sig.t) => {
      let shown = ctx => called(~written_out, ~definitions, new_scope(ctx));
      switch (item.term) {
      | SigType(tp, _) =>
        let (head, params) = Typ.head_and_params(tp);
        let (inside, ctx) = Typ.bind_alias(ctx, head, ~params);
        (ctx, Sig.map_typ(shown(inside), item));
      | SigLet(_)
      | SigModule(_)
      | SigHole(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => (
          Typ.bind_sig_item(ctx, item),
          Sig.map_typ(shown(ctx), item),
        )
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

/* Types shown in one scope, e.g. all the rows of the context panel, can
   share the search for other names. A signature shown in a type excludes
   its own members from that search, so gets its own answer. */
let definitions_by_scope:
  Util.PhysMemo.t(list(Ctx.entry), list((Typ.t, Typ.t))) =
  Util.PhysMemo.create();

let called_here = (ctx: Ctx.t, ty: Typ.t): Typ.t => {
  let definitions =
    lazy({
      let visible =
        switch (signatures_in(ty)) {
        | [] =>
          Util.PhysMemo.find_or_add(
            definitions_by_scope, Ctx.type_scope(ctx), ~compute=() =>
            definitions_in(~within=[], ctx)
          )
        | within => definitions_in(~within, ctx)
        };
      aliases_in(ctx, visible);
    });
  called(~definitions, new_scope(ctx), ty);
};

/* A signature already named for display, with its sibling references
   opened by Typ.members_as_written. A manifest declaration supplies the
   definition that subsequent rows can open. An abstract member keeps the
   name it is already shown by, so that later rows still mean it. Values
   bind exactly as they do when the type is read. */
let in_signature = (ctx, items, ~f) =>
  List.folding_map(
    items,
    ~init=ctx,
    ~f=(ctx, item: Sig.t) => {
      let next =
        switch (item.term) {
        | SigType(tp, Some(definition)) =>
          switch (TPat.alias_head(tp)) {
          | Some((name, head, _)) =>
            Typ.bind_named(ctx, ~name, head, Singleton(definition))
          | None => ctx
          }
        | SigType(tp, None) =>
          switch (TPat.alias_head(tp)) {
          | Some((name, head, params)) =>
            Typ.bind_named(
              ctx,
              ~name,
              ~typ_kind=Sig.hidden_kind(params),
              head,
              Abstract,
            )
          | None => ctx
          }
        | SigLet(_)
        | SigModule(_)
        | SigHole(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => Typ.bind_sig_item(ctx, item)
        };
      (next, f(ctx, item));
    },
  );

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
      f_decl: (ctx, tp, def) => {
        let (head, params) = Typ.head_and_params(tp);
        let (inside, below) = Typ.bind_alias(ctx, head, ~params);
        /* In an elaborated module even a type function is a plain binder
           followed by its closed definition. Its original binding site is
           still on the pattern. The definition itself cannot use this name. */
        let below =
          switch (tp.term) {
          | Var(x) when !IdTagged.is_temp(tp) =>
            Typ.bind_named(
              ctx,
              ~name=TPat.declared_name(tp, x),
              tp,
              Singleton(def),
            )
          | Var(_)
          | Param(_)
          | Tuple(_)
          | Parens(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => below
          };
        (below, tp, called_here(inside, def));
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
