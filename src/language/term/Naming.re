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

/* What [ty] was written by before it was written out: an application of a type
   with names is that of each name. */
let rec earlier_names = (ty: Typ.t): list(IdTagged.IdTag.called) =>
  IdTagged.called(ty)
  @ (
    switch (Typ.term_of(ty)) {
    | TypParamAp(fn, arg) when List.is_empty(IdTagged.called(ty)) =>
      List.map(earlier_names(fn), ~f=({ args, _ } as called) =>
        {
          ...called,
          args: args @ [arg],
        }
      )
    /* No other form is made of what a name stands for in part. */
    | _ => []
    }
  );

/* How many modules deep a type member is looked for. */
let depth_of_members = 3;

/* The names that can be read where ctx is in scope, each with what it is
   defined as: the aliases, and the type members of the modules. Not those of a
   module that has one of the signatures [within], those shown around the type:
   in what `M` is, `type U = M.U` says nothing. */
let definitions_in =
    (~within: list(Typ.t), ctx: Ctx.t): list((Typ.t, Typ.t)) => {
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
  List.concat_map(
    ctx.entries,
    ~f=
      fun
      | Ctx.TVarEntry({ name, kind: Singleton(def), _ })
          when is_readable(~as_root=false, ctx, name) => [
          (Var(name) |> Typ.temp, def),
        ]
      | VarEntry({ name, typ, _ }) when is_readable(~as_root=true, ctx, name) =>
        members_of(~depth=depth_of_members, Var(name) |> Typ.temp, typ)
      | TVarEntry(_)
      | VarEntry(_)
      | ConstructorEntry(_)
      | LivelitEntry(_) => [],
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
   through, that can be read here: `N.T` for `M.T` where `module N = M`. */
let through_other_names = (ctx: Ctx.t, path: Typ.t): list(Typ.t) =>
  switch (Typ.term_of(path)) {
  | ProdProjection(_) =>
    let canonical = Typ.canonical_path(ctx, path);
    let by_name = (name: TyVar.t): option(Typ.t) => {
      let name: Typ.t = Var(name) |> Typ.temp;
      labels_after(~from=Typ.canonical_path(ctx, name), canonical)
      |> Option.map(~f=Typ.project(name));
    };
    let own = can_read(ctx, canonical) ? [canonical] : [];
    own
    @ List.filter_map(
        ctx.entries,
        ~f=
          fun
          | Ctx.VarEntry({ name, stands_for: Some(_), _ })
              when is_readable(~as_root=true, ctx, name) =>
            by_name(name)
          | VarEntry(_)
          | TVarEntry(_)
          | ConstructorEntry(_)
          | LivelitEntry(_) => None,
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
      definitions: Lazy.t(list((Typ.t, Typ.t))),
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
  @ List.filter_map(Lazy.force(definitions), ~f=((other, def)) =>
      switch (written_name(def)) {
      | Some({ name: name', args: args' })
          when Typ.fast_equal(canonical, Typ.canonical_path(ctx, name')) =>
        switch (args') {
        | [] => Some(called(other, args))
        | [_, ..._] =>
          Option.some_if(
            List.equal(same_type(ctx), args, args'),
            called(other, []),
          )
        }
      | Some(_)
      | None => None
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

/* Whether [ty] is a type function as written: `abs a -> …`. */
let rec is_abs = (ty: Typ.t): bool =>
  switch (Typ.term_of(ty)) {
  | TypAbs(_) => true
  | Parens(ty)
  | Projector(_, ty) => is_abs(ty)
  /* Any other type, or the name of one. */
  | _ => false
  };

/* What an item of a signature declares: how a reference names it, the variable
   its mentions are shown as if it is a type, and what it is, or is the type
   of. */
type declared = {
  root: Grammar.member_root,
  var: option(TyVar.t),
  typ: Typ.t,
};

/* Whether what is declared as [root] is read for the name of a reference to
   [other] that goes on by [labels], if it is declared further in. A type's name
   by itself is no value's, but a path may start at either. */
let hides = (root: Grammar.member_root, other: Grammar.member_root, labels) =>
  switch (root, other) {
  | (TypeRoot(x), TypeRoot(y))
  | (ValueRoot(x), ValueRoot(y)) => String.equal(x, y)
  | (TypeRoot(x), ValueRoot(y))
  | (ValueRoot(x), TypeRoot(y)) =>
    String.equal(x, y) && !List.is_empty(labels)
  };

/* A signature around a type, what its items declare, and the type names bound
   by `poly`/`rec`/`abs` inside it so far. */
type scope = {
  signature: Typ.t,
  declared: list(declared),
  hidden_types: list(string),
};

let hide_types = (tp: TPat.t, scopes: list(scope)): list(scope) => {
  let names = List.map(TPat.tyvars_of(tp), ~f=TyVar.written);
  List.is_empty(names)
    ? scopes
    : List.map(scopes, ~f=scope =>
        {
          ...scope,
          hidden_types: names @ scope.hidden_types,
        }
      );
};

let declared_by = (items: list(Sig.t)): list(declared) =>
  List.filter_map(items, ~f=(item: Sig.t) =>
    Sig.member_of_item(item)
    |> Option.map(~f=(member: Sig.member) =>
         switch (member, item.term) {
         | (TypeManifest(label, typ), SigType(tp, _)) => {
             root: TypeRoot(label),
             var: TPat.alias_head(tp) |> Option.map(~f=((x, _, _)) => x),
             typ,
           }
         | (TypeManifest(label, typ), _) => {
             root: TypeRoot(label),
             var: None,
             typ,
           }
         | (Val(label, typ), _) => {
             root: ValueRoot(label),
             var:
               Typ.declared_value(item)
               |> Option.map(~f=((name, id)) => TyVar.at(name, Binder(id))),
             typ,
           }
         }
       )
  );

/* Whether [ty] contains a name or form whose display can depend on enclosing
   signatures, remembered names, or expressions (not just its free variables). */
let has_context_sensitive: Typ.t => bool =
  TypWalk.somewhere(ty =>
    !List.is_empty(IdTagged.called(ty))
    || (
      switch (Typ.term_of(ty)) {
      | TypeMember(_)
      | ProofOf(_) => true
      /* Other forms depend only on their free variables. */
      | _ => false
      }
    )
  );

/* Memoization for [called] across shared type DAGs, mirroring TypWalk.visits
   while keying scope changes on written names and non-alias free variables. */
type memo = {
  steps: ref(int),
  around: option((Ctx.t, list(string), memo)),
  found: ObjectTable.t(Typ.t, Typ.t),
};

let memo_create = (): memo => {
  steps: ref(0),
  around: None,
  found: ObjectTable.create(),
};

let memo_under = (~ctx: Ctx.t, names: list(string), memo: memo): memo => {
  steps: memo.steps,
  around: Some((ctx, names, memo)),
  found: ObjectTable.create(),
};

let rec memo_table_for = (ty: Typ.t, memo: memo): ObjectTable.t(Typ.t, Typ.t) =>
  switch (memo.around) {
  | Some((outer_ctx, names, parent))
      when
        !has_context_sensitive(ty)
        && List.for_all(Typ.free_vars(ty), ~f=x =>
             !List.mem(names, TyVar.written(x), ~equal=String.equal)
             && (
               is_free_var_readable(outer_ctx, x)
               || Option.is_some(TyVar.as_written(x))
               && !Typ.is_bound(outer_ctx, x)
             )
             && Option.is_none(Ctx.lookup_alias(outer_ctx, x))
             && Option.is_none(Ctx.lookup_var_named(outer_ctx, x))
           ) =>
    memo_table_for(ty, parent)
  | Some(_)
  | None => memo.found
  };

let memo_steps_to_keep = 50;

let memo_visit = (memo: memo, ty: Typ.t, find: unit => Typ.t): Typ.t => {
  incr(memo.steps);
  incr(TypWalk.work);
  memo.steps^ > memo_steps_to_keep
    ? ObjectTable.find_or_add(memo_table_for(ty, memo), ty, find) : find();
};

/* [scopes]: the signatures around the type, the innermost first. */
let rec called =
        (
          ~apply_written: bool,
          ~fuel=1000,
          ~scopes: list(scope)=[],
          ~definitions,
          ~memo: memo,
          ctx: Ctx.t,
          ty: Typ.t,
        )
        : Typ.t => {
  let run = () => {
    let go = called(~apply_written, ~fuel, ~scopes, ~definitions, ~memo, ctx);
    let definitions_of = (scopes, ctx) =>
      lazy(
        definitions_in(
          ~within=List.map(scopes, ~f=({ signature, _ }) => signature),
          ctx,
        )
      );
    let called_in = (ctx, ty) =>
      called(
        ~apply_written,
        ~fuel,
        ~scopes,
        ~definitions=definitions_of(scopes, ctx),
        ~memo=memo_create(),
        ctx,
        ty,
      );
    let under = (tp: TPat.t, body: Typ.t): Typ.t => {
      let names = List.map(TPat.tyvars_of(tp), ~f=TyVar.written);
      let memo = memo_under(~ctx, names, memo);
      let ctx = Typ.bind_shown(ctx, tp);
      let scopes = hide_types(tp, scopes);
      called(
        ~apply_written,
        ~fuel,
        ~scopes,
        ~definitions=definitions_of(scopes, ctx),
        ~memo,
        ctx,
        body,
      );
    };
    let (term, rewrap) = Typ.unwrap(ty);
    /* By one of [names], if one can be read here and is this type. */
    let by_name = (names: list(IdTagged.IdTag.called)): option(Typ.t) =>
      List.find_map(names, ~f=({ name, args } as called) =>
        if (can_read(ctx, name)) {
          let by = {
            ...called,
            args:
              List.map(
                args,
                ~f=
                  nameable_arg(
                    ~can_stay=is_free_var_readable(ctx),
                    ctx,
                    ~of_=ty,
                  ),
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
      let names = itself @ earlier_names(ty);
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
      fuel <= 0
      || Typ.fast_equal(definition, ty)
      || Typ.is_unknown(definition)
        ? ty
        : called(
            ~apply_written,
            ~fuel=fuel - 1,
            ~scopes,
            ~definitions,
            ~memo,
            ctx,
            definition,
          );
    };
    let lookup_scope =
        (at: int, root: Grammar.member_root): option((scope, declared)) =>
      List.nth(scopes, at)
      |> Option.bind(~f=({ declared, _ } as scope) =>
           List.find(declared, ~f=declared =>
             Grammar.equal_member_root(declared.root, root)
           )
           |> Option.map(~f=declared => (scope, declared))
         );
    /* The type [labels] lead to from [typ], which is read at [scopes[at]],
       returned as read at the innermost scope (`scopes[0]`). Stepping through
       a nested signature shifts its outer member references down by one so
       their [up] stays relative to [scopes[at]]. */
    let rec member_definition =
            (~fuel, ~at: int, typ: Typ.t, labels: list(string)): Typ.t =>
      switch (Typ.term_of(typ), labels) {
      | (_, []) => Typ.further_in(~by=at, typ)
      | (Parens(inner) | Projector(_, inner), _) =>
        member_definition(~fuel, ~at, inner, labels)
      | (TypeMember({ up: u, root, path }), _) when fuel > 0 =>
        switch (lookup_scope(at + u, root)) {
        | Some((_, { typ, _ })) =>
          member_definition(~fuel=fuel - 1, ~at=at + u, typ, path @ labels)
        | None => Typ.further_in(~by=at, Typ.project(typ, labels))
        }
      | (Sig(Closed(items)), [label, ...rest]) when fuel > 0 =>
        let members = Typ.sig_members(Closed(items));
        let next =
          switch (
            rest,
            Sig.find_value(members, label),
            Sig.find_type_def(members, label),
          ) {
          | ([], _, t) => t
          | ([_, ..._], Some(v), Some(t)) =>
            let is_sig =
              switch (Typ.term_of(v)) {
              | Sig(_)
              | TypeMember(_) => true
              /* Any other form is a module only if ctx resolves it to a signature. */
              | _ => Option.is_some(Typ.head_sig(ctx, v))
              };
            is_sig ? Some(v) : Some(t);
          | ([_, ..._], Some(v), None) => Some(v)
          | ([_, ..._], None, t) => t
          };
        switch (next) {
        | Some(next) =>
          member_definition(
            ~fuel=fuel - 1,
            ~at,
            Typ.further_in(~by=-1, next),
            rest,
          )
        | None => Unknown(Internal) |> Typ.temp
        };
      /* Any other form is either an alias from ctx (unfolded once) or a tuple
         type whose projection is read in ctx at [at]. */
      | (_, [_, ..._]) when fuel > 0 =>
        let head = Typ.weak_head_normalize(ctx, typ);
        !Typ.fast_equal(head, typ)
          ? member_definition(~fuel=fuel - 1, ~at, head, labels)
          : Typ.further_in(
              ~by=at,
              Typ.path_definition(ctx, Typ.project(typ, labels)),
            );
      /* Out of fuel. */
      | (_, [_, ..._]) =>
        Typ.further_in(
          ~by=at,
          Typ.path_definition(ctx, Typ.project(typ, labels)),
        )
      };
    /* A reference to a member of a signature around the type: by the name it is
       declared with, unless a member of one further in has that name, and then as
       it is defined, which is read where it is declared. */
    let member =
        ({ up, root, path: labels } as member: Grammar.member_ref): Typ.t =>
      switch (lookup_scope(up, root)) {
      | Some((scope, { var, typ, _ })) =>
        let hidden =
          List.exists(List.take(scopes, up), ~f=({ declared, _ }) =>
            List.exists(declared, ~f=declared =>
              hides(declared.root, root, labels)
            )
          )
          || (
            switch (root) {
            | TypeRoot(name) =>
              List.mem(scope.hidden_types, name, ~equal=String.equal)
            | ValueRoot(_) => false
            }
          )
          || !
               Option.for_all(
                 var,
                 ~f=is_readable(~as_root=!List.is_empty(labels), ctx),
               );
        if (hidden && fuel > 0) {
          let definition =
            member_definition(~fuel=fuel - 1, ~at=up, typ, labels);
          called(
            ~apply_written,
            ~fuel=fuel - 1,
            ~scopes,
            ~definitions,
            ~memo,
            ctx,
            definition,
          );
        } else {
          Option.map(var, ~f=x => Typ.project(Var(x) |> Typ.temp, labels))
          |> Option.value(~default=Typ.member_as_written(member));
        };
      | None => Typ.member_as_written(member)
      };
    let structure = (): Typ.t =>
      switch (term) {
      | TypeMember(path) => member(path)
      | Var(_)
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | Deferral
      | Label(_) => ty
      | ProofOf(e) =>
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
        |> rewrap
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
        let fn' = go(fn);
        /* Where the function is written out here, what it is at the argument:
           beta-reduce before naming [arg] so [arg] is read under any binders
           [fn'] introduces and discarded arguments are not traversed. */
        let reduct =
          fuel > 0 && (apply_written || !is_abs(fn)) && is_abs(fn')
            ? Typ.beta(fn', arg) : None;
        switch (reduct) {
        | Some(reduct) =>
          called(
            ~apply_written,
            ~fuel=fuel - 1,
            ~scopes,
            ~definitions,
            ~memo,
            ctx,
            reduct,
          )
        | None =>
          /* What nothing binds here can have its name for the reader already. */
          let can_stay = x =>
            is_free_var_readable(ctx, x) || !Typ.is_bound(ctx, x);
          let arg = nameable_arg(~can_stay, ctx, ~of_=ty, arg);
          TypParamAp(fn', go(arg)) |> rewrap;
        };
      | Sum(sm) => Sum(ConstructorMap.map(Option.map(~f=go), sm)) |> rewrap
      | Prod(tys) =>
        Prod(List.map(~f=TupleEntry.map_type(go), tys)) |> rewrap
      | TypTuple(tys) => TypTuple(List.map(~f=go, tys)) |> rewrap
      | Sig(s) =>
        let items = Sig.items(s);
        /* A type is taken to be in scope in all of them, so that no name outside
           is read next to a member of that name. */
        let (ctx_sig, type_names) =
          List.fold(items, ~init=(ctx, []), ~f=((ctx, names), item) =>
            switch (item.term) {
            | SigType(tp, def) =>
              let (head, params) = Typ.head_and_params(tp);
              let added = List.map(TPat.tyvars_of(head), ~f=TyVar.written);
              (
                snd(Typ.bind_shown_alias(ctx, head, ~params, def)),
                added @ names,
              );
            | SigLet(_)
            | SigModule(_)
            | Invalid(_)
            | EmptyHole
            | MultiHole(_) => (ctx, names)
            }
          );
        let memo_sig = memo_under(~ctx, type_names, memo);
        let scopes = [
          {
            signature: ty,
            declared: declared_by(items),
            hidden_types: [],
          },
          ...scopes,
        ];
        /* A value is in scope in the items after its own, where it can root a
           path. Re-binding each type member at its own place lets it hide an
           earlier module member of the same name for later items. */
        let items =
          List.folding_map(
            items,
            ~init=(ctx_sig, memo_sig),
            ~f=((ctx, memo), item) => {
              let (after, memo_after) =
                switch (
                  item.term,
                  Sig.member_of_item(item),
                  Typ.declared_value(item),
                ) {
                | (SigType(tp, def), _, _) =>
                  let (head, params) = Typ.head_and_params(tp);
                  let added =
                    List.map(TPat.tyvars_of(head), ~f=TyVar.written);
                  (
                    snd(Typ.bind_shown_alias(ctx, head, ~params, def)),
                    memo_under(~ctx, added, memo),
                  );
                | (_, Some(Val(_, typ)), Some((name, id))) => (
                    fst(Typ.bind_var(ctx, ~name, ~id, ~typ, ())),
                    memo_under(~ctx, [name], memo),
                  )
                | (_, Some(Val(_)), None)
                | (_, Some(TypeManifest(_)) | None, _) => (ctx, memo)
                };
              let definitions = definitions_of(scopes, ctx);
              let called =
                called(
                  ~apply_written,
                  ~fuel,
                  ~scopes,
                  ~definitions,
                  ~memo,
                  ctx,
                );
              ((after, memo_after), Sig.map_typ(called, item));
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
    | Some({ name, args }) when can_read(ctx, name) || is_as_written(name) =>
      /* It can be all that is left of another name, as `a` is of `F(a)` where
         `type F(a) = a`. */
      switch (by_name(IdTagged.called(ty))) {
      | Some(ty) => ty
      | None => List.is_empty(args) ? ty : structure()
      }
    | Some({ args: [], _ } as itself) =>
      otherwise(~itself=[itself], ~written_out=defined)
    | Some(itself) => otherwise(~itself=[itself], ~written_out=structure)
    | None => otherwise(~itself=[], ~written_out=structure)
    };
  };
  fuel > 0 ? memo_visit(memo, ty, run) : run();
};

/* Once for all the types shown in one place: what is defined there is looked
   through for the first name that needs it. */
let called_in_ctx = (~apply_written: bool, ctx: Ctx.t): (Typ.t => Typ.t) => {
  let definitions = lazy(definitions_in(~within=[], ctx));
  let memo = memo_create();
  ty => called(~apply_written, ~definitions, ~memo, ctx, ty);
};

let called_here = called_in_ctx(~apply_written=true);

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

let show = (~ctx=Ctx.empty, tys: list(Typ.t)) => {
  let called_here = called_here(ctx);
  let shown = Typ.show_vars_in(~ctx, List.map(tys, ~f=called_here));
  ty => shown(called_here(ty));
};

/* The hooks of a walk through an expression, for the types in it, and for the
   variables a type function binds around them. */
let rec in_exp = (ctx: Ctx.t, exp: TermBase.Exp.t): TermBase.Exp.t => {
  let called_here = called_in_ctx(~apply_written=false, ctx);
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
  let called_here = called_in_ctx(~apply_written=false, ctx);
  TermBase.Any.map_term(
    ~f_typ=(_, ty) => called_here(ty),
    ~f_exp=f_exp(ctx),
    any,
  );
};
