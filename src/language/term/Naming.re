open Core;
module StringMap = Util.Maps.StringMap;

/* A name and its arguments, as a type. */
let applied = ({ name, args, _ }: IdTagged.IdTag.called): Typ.t =>
  List.fold(args, ~init=name, ~f=(fn, arg) =>
    TypParamAp(fn, arg) |> Typ.temp
  );

let is_readable = (ctx: Ctx.t, x: TyVar.t): bool =>
  Option.exists(Typ.read_in(ctx, x), ~f=TyVar.equal(x));

/* Whether the path [name] (`T`, `M.T`) can be read where ctx is in scope. */
let can_read = (ctx: Ctx.t, name: Typ.t): bool =>
  Option.exists(Typ.long_path_root(name), ~f=is_readable(ctx));

/* Whether [name] is a variable no binding was found for. */
let is_as_written = (name: Typ.t): bool =>
  Typ.long_path_root(name)
  |> Option.exists(~f=root => Option.is_some(TyVar.as_written(root)));

/* How a type shows by a name that a signature hides, where that cannot be read:
   None in the module, where the name is bound. A name as written is none of the
   program's, but that of the member (Typ.mark_hidden). */
let shown_hidden =
    (ctx: Ctx.t, { name, of_, _ } as called: IdTagged.IdTag.called)
    : option(IdTagged.IdTag.called) => {
  let in_scope =
    !is_as_written(name)
    && Option.exists(Typ.long_path_root(name), ~f=Typ.is_bound(ctx));
  switch (of_) {
  | Known => None
  | Hidden => Option.some_if(!in_scope, called)
  | PartOfHidden =>
    Option.some_if(
      !in_scope,
      {
        ...called,
        name: Unknown(Internal) |> Typ.temp,
        args: [],
      },
    )
  };
};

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
        of_: Known,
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

/* A name that a definition gives a type: that of an alias, or the path of a type
   member of a module. */
type given = {
  name: Typ.t,
  /* What it is defined as, a name too, or one applied to arguments. */
  as_: IdTagged.IdTag.called,
  /* The types of the modules it is a member of. */
  modules: list(Typ.t),
};

/* The names given by [entry], of those that ctx binds. */
let given_by = (ctx: Ctx.t, entry: Ctx.entry): list(given) => {
  let given = (~modules, name, def) =>
    written_name(def)
    |> Option.map(~f=as_ =>
         {
           name,
           as_,
           modules,
         }
       )
    |> Option.to_list;
  let rec members_of = (~depth, ~modules, path: Typ.t, typ: Typ.t) =>
    if (depth == 0) {
      [];
    } else {
      switch (Typ.as_sig(ctx, typ)) {
      | None => []
      | Some(items) =>
        let modules = [typ, ...modules];
        Typ.sig_members(~self=path, Closed(items))
        |> List.concat_map(~f=(member: Sig.member) => {
             let at = label =>
               ProdProjection(path, Label(label) |> Typ.temp) |> Typ.temp;
             switch (member) {
             | TypeManifest(label, def) => given(~modules, at(label), def)
             /* It is the one of the module that hides it, by whose path it
                is known. */
             | TypeAbstract(label, _) =>
               let path = at(label);
               Typ.hidden_path(ctx, path)
               |> Option.value_map(~default=[], ~f=given(~modules, path));
             | Val(label, typ) =>
               members_of(~depth=depth - 1, ~modules, at(label), typ)
             };
           });
      };
    };
  switch (entry) {
  | TVarEntry({ name, kind: Singleton(def), _ }) =>
    given(~modules=[], Var(name) |> Typ.temp, def)
  | VarEntry({ name, typ, _ }) =>
    members_of(
      ~depth=depth_of_members,
      ~modules=[],
      Var(name) |> Typ.temp,
      typ,
    )
  | TVarEntry({ kind: Abstract, _ })
  | ConstructorEntry(_)
  | LivelitEntry(_) => []
  };
};

/* A name as text, the same for those that are equal, though a binder's site is
   not in it. */
let key_of = (name: Typ.t): option(string) =>
  Typ.path_labels(name)
  |> Option.map(~f=((root, labels)) =>
       String.concat(~sep=".", [TyVar.written(root), ...labels])
     );

/* The names given in a ctx by what they are defined as, the newest first. Not
   all of them can be read in it. */
let names_given: Ctx.t => StringMap.t(list(given)) =
  Ctx.fold_definitions(~init=StringMap.empty, ~f=(ctx, names, entry) =>
    List.fold_right(
      given_by(ctx, entry), ~init=names, ~f=({ as_, _ } as given, names) =>
      switch (key_of(as_.name)) {
      | Some(key) =>
        StringMap.update(names, key, ~f=others =>
          [given, ...Option.value(others, ~default=[])]
        )
      /* It is made by [name_of], so it is a path. */
      | None => names
      }
    )
  );

/* What [accept] makes of the first name it takes of those that stand for
   [called], which itself cannot be read here, by their definitions: that name,
   or that name at those arguments. That two types are equal does not make the
   name of one the name of the other.

   Not the name of a member of a module that has one of the signatures [within],
   those shown around the type: in what `M` is, `type U = M.U` says nothing.

   A type that a signature hides has no definition: it is known by the path that
   owns it (Typ.hidden_path), and its names are that path and the paths of the
   other names of its module. */
let other_name =
    (
      ~accept: IdTagged.IdTag.called => option(Typ.t),
      ~within: list(Typ.t),
      ctx: Ctx.t,
      { name, args, _ }: IdTagged.IdTag.called,
    )
    : option(Typ.t) => {
  let name = Typ.hidden_path(ctx, name) |> Option.value(~default=name);
  let is_within = typ => List.exists(within, ~f=same_type(ctx, typ));
  key_of(name)
  |> Option.bind(~f=StringMap.find(names_given(ctx)))
  |> Option.value(~default=[])
  |> List.find_map(~f=({ name: other, as_, modules }) => {
       Util.Work.step(1);
       let called = (args): IdTagged.IdTag.called => {
         name: other,
         args,
         of_: Known,
       };
       if (Typ.fast_equal(name, as_.name)
           && !List.exists(modules, ~f=is_within)) {
         switch (as_.args) {
         | [] => accept(called(args))
         | [_, ..._] =>
           List.equal(same_type(ctx), args, as_.args)
             ? accept(called([])) : None
         };
       } else {
         None;
       };
     });
};

/* [arg] without the variables nothing binds here, unless the type it is an
   argument of has them as well. */
let nameable_arg = (ctx: Ctx.t, ~of_: Typ.t, arg: Typ.t): Typ.t => {
  let lost = List.filter(Typ.free_vars(arg), ~f=x => !Typ.is_bound(ctx, x));
  List.for_all(lost, ~f=List.mem(Typ.free_vars(of_), ~equal=TyVar.equal))
    ? arg : Typ.unbound_to_unknown(ctx, arg);
};

/* Whether [ty] is a type function as written: `abs a -> …`. */
let rec is_abs = (ty: Typ.t): bool =>
  switch (Typ.term_of(ty)) {
  | TypAbs(_) => true
  | Parens(ty)
  | Projector(_, ty) => is_abs(ty)
  /* Any other type, or the name of one. */
  | _ => false
  };

/* What an item of a signature declares: its label, the variable its mentions
   are shown as if it is a type, and what it is, or is the type of. */
type declared = {
  label: string,
  var: option(TyVar.t),
  /* None for a type it hides. */
  typ: option(Typ.t),
};

/* A signature around a type, and what its items declare. */
type scope = {
  signature: Typ.t,
  declared: list(declared),
};

let declared_by = (items: list(Sig.t)): list(declared) =>
  List.filter_map(items, ~f=(item: Sig.t) =>
    Sig.member_of_item(item)
    |> Option.map(~f=(member: Sig.member) =>
         switch (member, item.term) {
         | (TypeManifest(label, typ), SigType(tp, _)) => {
             label,
             var: TPat.alias_head(tp) |> Option.map(~f=((x, _, _)) => x),
             typ: Some(typ),
           }
         | (TypeAbstract(label, _), SigTypeAbstract(tp)) => {
             label,
             var: TPat.alias_head(tp) |> Option.map(~f=((x, _, _)) => x),
             typ: None,
           }
         | (TypeAbstract(label, _), _) => {
             label,
             var: None,
             typ: None,
           }
         | (TypeManifest(label, typ) | Val(label, typ), _) => {
             label,
             var: None,
             typ: Some(typ),
           }
         }
       )
  );

/* Where a type is shown. */
type place = {
  ctx: Ctx.t,
  /* The signatures around the type, the innermost first. */
  scopes: list(scope),
  /* What is called already: a part that a type has many times is the same
     object. */
  done_: ObjectTable.t(Typ.t, Typ.t),
};

let place = (~scopes=[], ctx: Ctx.t): place => {
  ctx,
  scopes,
  done_: ObjectTable.create(),
};

let rec called = (~fuel=1000, place: place, ty: Typ.t): Typ.t =>
  ObjectTable.find_or_add(place.done_, ty, () =>
    called_anew(~fuel, place, ty)
  )
and called_anew =
    (~fuel, { ctx, scopes, done_: _ } as here: place, ty: Typ.t): Typ.t => {
  let go = called(~fuel, here);
  let under = (tp: TPat.t, body: Typ.t): Typ.t =>
    called(~fuel, place(~scopes, Typ.bind_shown(ctx, tp)), body);
  let (term, rewrap) = Typ.unwrap(ty);
  let as_called = ({ args, _ } as called: IdTagged.IdTag.called): Typ.t =>
    applied({
      ...called,
      args: List.map(args, ~f=go),
    });
  /* By a name, if it can be read here and is this type. */
  let by_name = ({ name, args, _ } as called: IdTagged.IdTag.called) =>
    if (can_read(ctx, name)) {
      let by = {
        ...called,
        args: List.map(args, ~f=nameable_arg(ctx, ~of_=ty)),
      };
      same_type(ctx, applied(by), ty) ? Some(as_called(by)) : None;
    } else {
      None;
    };
  let otherwise = (~itself, ~written_out: unit => Typ.t): Typ.t => {
    let names = itself @ Typ.earlier_names(ty);
    let hidden = List.find_map(names, ~f=shown_hidden(ctx));
    let names =
      List.filter(names, ~f=({ of_, _ }) =>
        switch (of_) {
        | Known
        | Hidden => true
        | PartOfHidden => false
        }
      );
    switch (List.find_map(names, ~f=by_name)) {
    | Some(ty) => ty
    | None =>
      let within = List.map(scopes, ~f=({ signature, _ }) => signature);
      switch (
        List.find_map(names, ~f=other_name(~accept=by_name, ~within, ctx))
      ) {
      | Some(ty) => ty
      | None =>
        switch (hidden) {
        | Some(called) => as_called(called)
        | None => written_out()
        }
      };
    };
  };
  /* What [ty], a name or a path that cannot be read here, or an application
     of one, is defined as. */
  let defined = () => {
    /* One step, as what it is defined as can have a name here. */
    let definition =
      switch (Typ.var_of(ty)) {
      | Some(x) => Ctx.lookup_alias(ctx, x) |> Option.value(~default=ty)
      | None => Typ.path_definition(ctx, ty)
      };
    /* A variable that is no alias is its own definition, and what nothing
       binds has none. */
    fuel <= 0 || Typ.fast_equal(definition, ty) || Typ.is_unknown(definition)
      ? ty : called(~fuel=fuel - 1, here, definition);
  };
  /* A reference to a member of a signature around the type: by the name it is
     declared with, unless a member of one further in has that name, and then as
     it is defined, which is read where it is declared. */
  let member = ({ up, path }: Grammar.member_ref): Typ.t => {
    let as_written =
      Typ.member_as_written({
        up,
        path,
      });
    switch (path, List.nth(scopes, up)) {
    | ([label, ...labels], Some({ declared, _ })) =>
      switch (
        List.find(declared, ~f=declared =>
          String.equal(declared.label, label)
        )
      ) {
      | Some({ var, typ, _ }) =>
        let hidden =
          List.exists(List.take(scopes, up), ~f=({ declared, _ }) =>
            List.exists(declared, ~f=declared =>
              String.equal(declared.label, label)
            )
          );
        let mention =
          Option.map(var, ~f=x => Typ.project(Var(x) |> Typ.temp, labels));
        let definition =
          Option.map(typ, ~f=typ =>
            List.is_empty(labels)
              ? typ : Typ.path_definition(ctx, Typ.project(typ, labels))
          )
          |> Option.filter(~f=ty => !Typ.is_unknown(ty));
        switch (definition) {
        | Some(definition) when hidden && fuel > 0 =>
          called(~fuel=fuel - 1, here, Typ.further_in(~by=up, definition))
        /* A type the signature hides has no other name in it: it shows with a
           tag where a member further in has its own. */
        | Some(_)
        | None => Option.value(mention, ~default=as_written)
        };
      | None => as_written
      }
    | _ => as_written
    };
  };
  let structure = (): Typ.t =>
    switch (term) {
    | TypeMember(path) => member(path)
    | Var(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | ExplicitNonlabel
    | Label(_)
    | ProofOf(_) => ty
    | Rec(tp, body) => Rec(tp, under(tp, body)) |> rewrap
    | Poly(tp, body) => Poly(tp, under(tp, body)) |> rewrap
    | TypAbs(tp, body) => TypAbs(tp, under(tp, body)) |> rewrap
    | Parens(ty) => Parens(go(ty)) |> rewrap
    | Projector(data, ty) => Projector(data, go(ty)) |> rewrap
    | List(ty) => List(go(ty)) |> rewrap
    | TupLabel(label, ty) => TupLabel(label, go(ty)) |> rewrap
    | ProdProjection(ty, label) => ProdProjection(go(ty), label) |> rewrap
    | ProdExtension(t1, t2) => ProdExtension(go(t1), go(t2)) |> rewrap
    | Arrow(t1, t2) => Arrow(go(t1), go(t2)) |> rewrap
    | TypParamAp(fn, arg) =>
      /* Where the function is written out here, what it is at the argument. */
      let (fn', arg') = (go(fn), go(arg));
      let reduct =
        fuel > 0 && !is_abs(fn) && is_abs(fn') ? Typ.beta(fn', arg') : None;
      switch (reduct) {
      | Some(reduct) => called(~fuel=fuel - 1, here, reduct)
      | None => TypParamAp(fn', arg') |> rewrap
      };
    | Sum(sm) => Sum(ConstructorMap.map(Option.map(~f=go), sm)) |> rewrap
    | Prod(tys) => Prod(List.map(~f=go, tys)) |> rewrap
    | TypTuple(tys) => TypTuple(List.map(~f=go, tys)) |> rewrap
    | Sig(s) =>
      let items = Sig.items(s);
      /* A type is taken to be in scope in all of them, so that no name outside
         is read next to a member of that name. */
      let ctx =
        List.fold(items, ~init=ctx, ~f=(ctx, item) =>
          switch (item.term) {
          | SigType(tp, _)
          | SigTypeAbstract(tp) =>
            TPat.alias_head(tp)
            |> Option.value_map(~default=ctx, ~f=((_, head, _)) =>
                 Typ.bind_shown(ctx, head)
               )
          | SigLet(_)
          | SigModule(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => ctx
          }
        );
      let scopes = [
        {
          signature: ty,
          declared: declared_by(items),
        },
        ...scopes,
      ];
      /* What the signature hides stays so where its definition is known, as in
         the cast to a module's own definitions. */
      let as_known = (item: Sig.t): Sig.t =>
        switch (item.term) {
        | SigType(tp, def)
            when
              List.exists(IdTagged.called(def), ~f=called =>
                Option.is_some(shown_hidden(ctx, called))
              ) => {
            ...item,
            term: Sig.abstract_item(tp, Typ.written_params(def)).term,
          }
        /* Any other item says all it does. */
        | _ => item
        };
      /* A value is in scope in the items after its own, where it can root a
         path. */
      let items =
        List.folding_map(
          items,
          ~init=ctx,
          ~f=(ctx, item) => {
            let after =
              switch (Sig.member_of_item(item)) {
              | Some(Val(name, typ)) =>
                Typ.bind_var(ctx, ~name, ~id=Sig.rep_id(item), ~typ, ())
                |> fst
              | Some(TypeManifest(_) | TypeAbstract(_))
              | None => ctx
              };
            (
              after,
              Sig.map_typ(
                called(~fuel, place(~scopes, ctx)),
                as_known(item),
              ),
            );
          },
        );
      Sig(
        switch (s) {
        | Open(_) => Open(items)
        | Closed(_) => Closed(ClosedSig.of_items(items))
        },
      )
      |> rewrap;
    };
  switch (written_name(ty)) {
  /* A name as written means what it reads as. */
  | Some({ name, args, _ }) when can_read(ctx, name) || is_as_written(name) =>
    /* It can be all that is left of another name, as `a` is of `F(a)` where
       `type F(a) = a`. */
    switch (List.find_map(IdTagged.called(ty), ~f=by_name)) {
    | Some(ty) => ty
    | None => List.is_empty(args) ? ty : structure()
    }
  | Some({ args: [], _ } as itself) =>
    otherwise(~itself=[itself], ~written_out=defined)
  | Some(itself) => otherwise(~itself=[itself], ~written_out=structure)
  | None => otherwise(~itself=[], ~written_out=structure)
  };
};

let called_here = (ctx: Ctx.t): (Typ.t => Typ.t) => called(place(ctx));

let ask = (): ((Ctx.t, list(Typ.t)) => unit) => {
  let called_here = Ctx.once_for_each(called_here);
  (ctx, tys) =>
    List.iter(tys, ~f=ty
      /* No name is looked for in any other. */
      =>
        if (!List.is_empty(Typ.shown_vars(ty))) {
          ignore(called_here(ctx, ty): Typ.t);
        }
      );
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

let show = (~ctx=Ctx.empty, tys: list(Typ.t)) => {
  let called_here = called_here(ctx);
  let shown = Typ.show_vars_in(~ctx, List.map(tys, ~f=called_here));
  ty => shown(called_here(ty));
};

/* The hooks of a walk through an expression, for the types in it, and for the
   variables a type function binds around them. */
let rec in_exp = (ctx: Ctx.t, exp: TermBase.Exp.t): TermBase.Exp.t => {
  let called_here = called_here(ctx);
  TermBase.Exp.map_term(
    ~f_typ=(_, ty) => called_here(ty),
    ~f_exp=f_exp(ctx),
    exp,
  );
}
and f_exp = (ctx, continue, exp: TermBase.Exp.t) =>
  switch (exp.term) {
  | TypFun(tp, body, name) =>
    let ctx = List.fold(TPat.binders_of(tp), ~init=ctx, ~f=Typ.bind_shown);
    {
      ...exp,
      term: TypFun(tp, in_exp(ctx, body), name),
    };
  /* Nothing else that is left once a program is elaborated binds a type
     variable; the types of a program not yet elaborated are as written. */
  | _ => continue(exp)
  };
let exp = in_exp;

let any = (ctx: Ctx.t, any: TermBase.Any.t): TermBase.Any.t => {
  let called_here = called_here(ctx);
  TermBase.Any.map_term(
    ~f_typ=(_, ty) => called_here(ty),
    ~f_exp=f_exp(ctx),
    any,
  );
};
