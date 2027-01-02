/* Bind and resolve names in types and the terms that contain them. */

open Util;
open TypSyntax;
open TypSubstitution;

/* Whether `name` is bound in ctx: as a type, or as a value, which roots
   paths (`m` in `m.T`). Written types enter statics through
   `unbound_to_unknown`, so every type name in ctx is bound there, and
   binding a name that is not bound cannot capture anything. */
let is_bound = (ctx: Ctx.t, name: TyVar.t): bool =>
  Option.is_some(Ctx.lookup_tvar(ctx, name))
  || Option.is_some(Ctx.lookup_var_named(ctx, name));

let unbound_to_unknown = (ctx: Ctx.t, ty: t): t =>
  List.fold(free_vars(ty), ~init=ty, ~f=(ty, name) =>
    Ctx.is_alias(ctx, name)
    || Ctx.is_abstract(ctx, name)
    || Option.is_some(Ctx.lookup_var_named(ctx, name))
      ? ty
      : subst(
          Unknown(Hole(Invalid(TyVar.written(name)))) |> temp,
          Var(name) |> TPat.fresh,
          ty,
        )
  );

let forget_tokens = (~on_multi=ignore, ty: t): t =>
  map_term(
    ~f_typ=
      TypWalk.once((continue, ty: t) =>
        switch (written_term(ty)) {
        | Unknown(Hole(Invalid(_) | MultiHole([Typ(_)]))) =>
          with_term(ty, Unknown(Internal))
        /* Terms as the user wrote them, tokens included */
        | Unknown(Hole(MultiHole(_))) =>
          on_multi(ty);
          ty;
        | Unknown(
            Hole(EmptyHole) | SynSwitch | Erased(_) | Dynamic | Internal,
          )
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
        | Rec(_)
        | Poly(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | Path(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_)
        | TypeMember(_) => continue(ty)
        }
      ),
    ty,
  );

/* An expression in a type stays as the user wrote it. Equality sees through the
   folds in it, and to go through it at every type around it would take time
   that grows with the square of how deep they are nested. */
let forget_projectors = (ty: t): t =>
  map_term(
    ~f_exp=(_, e) => e,
    ~f_typ=
      TypWalk.once((continue, ty: t) => {
        let ty = continue(ty);
        switch (written_term(ty)) {
        | Projector(_, inner) => inner
        /* Any other form stays. */
        | _ => ty
        };
      }),
    ty,
  );

let bind =
    (
      ctx: Ctx.t,
      ~name: TyVar.t,
      ~in_term: TyVar.t,
      ~typ_kind: TypKind.t=TypKind.Type,
      tp: TPat.t,
      kind: Ctx.kind,
    )
    : Ctx.t =>
  Ctx.extend_tvar(
    ctx,
    {
      name,
      in_term,
      id: TPat.rep_id(tp),
      written_at: TPat.place_of_name(tp),
      kind,
      typ_kind,
    },
  );

let bind_named = (ctx: Ctx.t, ~name: TyVar.t, ~typ_kind=?, tp, kind): Ctx.t => {
  let in_term = TyVar.of_written(TyVar.written(name));
  bind(ctx, ~name, ~in_term, ~typ_kind?, tp, kind);
};

let bind_binders =
    (
      ~skip_base=false,
      ~typ_kind=?,
      ~kind=Ctx.Abstract,
      ctx: Ctx.t,
      binders: list(TPat.t),
    )
    : Ctx.t =>
  List.fold(binders, ~init=ctx, ~f=(ctx, tp) =>
    switch (TPat.tyvar_of_utpat(tp)) {
    | Some(name) when !(skip_base && Ctx.is_base_typ(name)) =>
      bind_named(ctx, ~name, ~typ_kind?, tp, kind)
    | Some(_)
    | None => ctx
    }
  );

/* [name] renamed apart from everything ctx binds, if it binds [name]. */
let unshadowed = (ctx: Ctx.t, name: TyVar.t): TyVar.t =>
  is_bound(ctx, name) ? TyVar.fresh(~taken=is_bound(ctx), name) : name;

/* A binder already given its name keeps it, as a copy of an expression has the
   names the elaborator gave its original. Inside another copy of the same
   binder it is renamed, or it would capture types of ctx that mention the
   outer one. */
let bind_tvar =
    (
      ctx: Ctx.t,
      ~name as in_term: TyVar.t,
      ~typ_kind: TypKind.t=TypKind.Type,
      tp: TPat.t,
      kind: Ctx.kind,
    )
    : (Ctx.t, TyVar.t, TPat.t) => {
  let name = unshadowed(ctx, TyVar.named_at(in_term, TPat.rep_id(tp)));
  let tp = TPat.rename(name, tp);
  (bind(ctx, ~name, ~in_term, ~typ_kind, tp, kind), name, tp);
};

let rec bind_tpat_abstract =
        (~site: bool, ~skip_base=false, ctx: Ctx.t, tp: TPat.t)
        : (Ctx.t, TPat.t) => {
  let (term, rewrap) = IdTagged.unwrap(tp);
  switch (term) {
  | Var(name) when skip_base && Ctx.is_base_typ(name) => (ctx, tp)
  | Var(name) when site =>
    let (ctx, _, tp) = bind_tvar(ctx, ~name, tp, Abstract);
    (ctx, tp);
  | Var(in_term) =>
    let name = unshadowed(ctx, in_term);
    let tp = TPat.rename(name, tp);
    (bind(ctx, ~name, ~in_term, tp, Abstract), tp);
  | Parens(inner) =>
    let (ctx, inner) = bind_tpat_abstract(~site, ~skip_base, ctx, inner);
    (ctx, (Parens(inner): TPat.term) |> rewrap);
  | Tuple(tps) =>
    let (ctx, tps) =
      List.fold_map(
        tps,
        ~init=ctx,
        ~f=bind_tpat_abstract(~site, ~skip_base),
      );
    (ctx, (Tuple(tps): TPat.term) |> rewrap);
  | Nonrec(_)
  | Param(_, _)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => (ctx, tp)
  };
};

let bind_value =
    (ctx: Ctx.t, ~name: TyVar.t, ~id: Id.t, ~typ: t, ~custom_statics)
    : (Ctx.t, TyVar.t) => (
  Ctx.extend(
    ctx,
    VarEntry({
      name,
      id,
      typ,
      custom_statics,
      known: Known.nothing,
    }),
  ),
  name,
);

let bind_var =
    (ctx: Ctx.t, ~name: string, ~id: Id.t, ~typ: t, ~custom_statics=None, ()) =>
  bind_value(
    ctx,
    ~name=TyVar.at(name, Binder(id)),
    ~id,
    ~typ,
    ~custom_statics,
  );

let bind_sig_item = (ctx: Ctx.t, item: Sig.t) =>
  switch (item.term) {
  | SigType(tp, None) =>
    switch (TPat.alias_head(tp)) {
    | Some((written, head, params)) =>
      bind_named(
        ctx,
        ~name=TyVar.named_at(written, TPat.rep_id(head)),
        ~typ_kind=Sig.hidden_kind(params),
        head,
        Abstract,
      )
    | None => ctx
    }
  | SigLet(_)
  | SigModule(_) =>
    switch (Sig.member_of_item(item), Sig.declared_value(item)) {
    | (Some(Val(_, typ)), Some((name, id))) =>
      bind_var(ctx, ~name, ~id, ~typ, ()) |> fst
    | _ => ctx
    }
  | SigType(_, Some(_))
  | SigHole(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => ctx
  };

let bind_local =
    (ctx: Ctx.t, ~name: string, ~binder: IdTagged.t('a), ~path_only, ~typ: t) => {
  /* An evaluated member and a pattern copied by the evaluator keep
     the original binding beside their fresh occurrence. A dependent
     path in a later annotation may still name that original. */
  let (id, source) =
    switch (IdTagged.ids(binder)) {
    | [id] => (id, id)
    | [id, ..._] => (id, Option.value(IdTagged.place(binder), ~default=id))
    | [] => assert(false)
    };
  bind_value(
    ctx,
    ~name=TyVar.at(name, path_only ? PathRoot(id) : Binder(id)),
    ~id=source,
    ~typ,
    ~custom_statics=None,
  );
};

let equal = (t1: t, t2: t): bool => Equality.syntactic.typ(t1, t2);

/* Whether ctx binds the name of [tp], a binder inside a type read where
   ctx is in scope, as something else. A binder is named apart only from
   the context it was written in, so ctx may since have bound its name,
   and an alias expanded under the binder may mention that binding, which
   the binder must not capture. The alias a recursive type is bound as
   (recursive_def) is not something else, as long as [body], what [tp] binds
   in, is still the alias's definition: the alias and the binder then stand
   for the same type. Under a `typfun a`, a step or a type application makes
   `rec T -> + N + C(Int, T)` of it, where T is another type. */
let shadows = (ctx: Ctx.t, tp: TPat.t, body: t): bool =>
  switch (TPat.tyvar_of_utpat(tp)) {
  | None => false
  | Some(name) =>
    switch (Ctx.lookup_tvar(ctx, name)) {
    | None => false
    | Some(Abstract | Called(_)) => true
    | Some(Singleton(def)) =>
      switch (written_term(def)) {
      | Rec(_, definition) =>
        !
          Option.equal(
            Id.equal,
            Ctx.lookup_tvar_id(ctx, name),
            Some(TPat.rep_id(tp)),
          )
        || !(phys_equal(definition, body) || equal(definition, body))
      /* The alias of a type of any other form is not recursive. */
      | _ => true
      }
    }
  };

/* ctx with [tp] bound as an abstract type variable, as it is. Only for a
   binder already named apart from ctx (by under_binder or shared_binder):
   bound as it is, a binder that shadows would capture types in ctx that
   mention the name it shadows. */
let bind_apart =
    (~typ_kind: TypKind.t=TypKind.Type, ctx: Ctx.t, tp: TPat.t): Ctx.t =>
  List.fold_left(TPat.binders_of(tp), ~init=ctx, ~f=(ctx, b) =>
    switch (TPat.tyvar_of_utpat(b)) {
    | Some(name) =>
      Ctx.extend_tvar(
        ctx,
        {
          kind: Abstract,
          typ_kind,
          name,
          in_term: name,
          id: Id.invalid,
          written_at: TPat.place_of_name(b),
        },
      )
    | None => ctx
    }
  );

/* ctx extended to read [body] under its binder [tp], with the binder and
   body to read: a binder that shadows is first renamed apart from ctx and
   from the body. */
let under_binder = (ctx: Ctx.t, tp: TPat.t, body: t): (Ctx.t, TPat.t, t) => {
  let rec go = (ctx: Ctx.t, avoid: list(TyVar.t), tp: TPat.t, body: t) => {
    let (term, rewrap) = IdTagged.unwrap(tp);
    switch (term) {
    | Parens(inner) =>
      let (ctx, inner, body) = go(ctx, avoid, inner, body);
      (ctx, (Parens(inner): TPat.term) |> rewrap, body);
    | Tuple(tps) =>
      let (ctx, rev_tps, body) =
        List.fold_left(
          tps,
          ~init=(ctx, [], body),
          ~f=((ctx, acc, body), b) => {
            let (ctx, b, body) = go(ctx, avoid, b, body);
            (ctx, [b, ...acc], body);
          },
        );
      (ctx, (Tuple(List.rev(rev_tps)): TPat.term) |> rewrap, body);
    | Var(_)
    | Nonrec(_)
    | Param(_, _)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) =>
      let (tp, body) =
        switch (TPat.tyvar_of_utpat(tp)) {
        | Some(name) when shadows(ctx, tp, body) =>
          let free = mentioned_vars(body);
          let fresh =
            TyVar.fresh(
              ~taken=
                x =>
                  is_bound(ctx, x)
                  || List.mem(free, x, ~equal=TyVar.equal)
                  || List.mem(avoid, x, ~equal=TyVar.equal),
              name,
            );
          (TPat.rename(fresh, tp), subst(Var(fresh) |> temp, tp, body));
        | Some(_)
        | None => (tp, body)
        };
      (bind_apart(ctx, tp), tp, body);
    };
  };
  go(ctx, TPat.tyvars_of(tp), tp, body);
};

/* One binder to compare the bodies of two binding forms under where ctx
   is in scope, [body1] bound by [tp1] and [body2] by [tp2], with each body
   renamed to it. Its name must not be free in either form, or renaming
   would capture that free variable, and it must not shadow, with [apart] not
   even the alias it is the definition of: the second
   binder, else the first, else one of them renamed apart. */
let shared_binder =
    (~apart=false, ctx: Ctx.t, tp1: TPat.t, body1: t, tp2: TPat.t, body2: t)
    : (TPat.t, t, t) => {
  let shadows = (ctx, tp, body) =>
    shadows(ctx, tp, body)
    || apart
    && List.exists(TPat.tyvars_of(tp), ~f=is_bound(ctx));
  let free = (tp, body) =>
    lazy(
      mentioned_vars(~bound=Option.to_list(TPat.tyvar_of_utpat(tp)), body)
    );
  let (free1, free2) = (free(tp1, body1), free(tp2, body2));
  let free_in = (x, free) =>
    List.mem(Lazy.force(free), x, ~equal=TyVar.equal);
  let rename = (x, tp, body) => subst(Var(x) |> temp, tp, body);
  /* [tp], of name [x], renamed apart from both forms and from ctx; it keeps
     its id, so the shared binder is still one written in the program. */
  let fresh_binder = (x, tp) => {
    let fresh_name =
      TyVar.fresh(
        ~taken=
          x' =>
            is_bound(ctx, x') || free_in(x', free1) || free_in(x', free2),
        x,
      );
    (
      TPat.rename(fresh_name, tp),
      rename(fresh_name, tp1, body1),
      rename(fresh_name, tp2, body2),
    );
  };
  switch (TPat.tyvar_of_utpat(tp1), TPat.tyvar_of_utpat(tp2)) {
  | (Some(x1), Some(x2))
      when TyVar.equal(x1, x2) && !shadows(ctx, tp1, body1) => (
      tp1,
      body1,
      body2,
    ) /* no renaming needed */
  | (_, Some(x2)) when !free_in(x2, free1) && !shadows(ctx, tp2, body2) => (
      tp2,
      rename(x2, tp1, body1),
      body2,
    )
  | (Some(x1), _) when !free_in(x1, free2) && !shadows(ctx, tp1, body1) => (
      tp1,
      body1,
      rename(x1, tp2, body2),
    )
  | (Some(x), _) => fresh_binder(x, tp1)
  | (None, Some(x)) => fresh_binder(x, tp2)
  | (None, None) => (tp2, body1, body2)
  };
};

/* [shared_binder] for binders that may bind several variables
   (`poly a, b -> …`), compared element-wise; None when the binder counts
   differ, unless one side does not say how many it binds
   (TPat.binds_any_number), as in the `poly ? -> ?` that a type application's
   callee is analyzed against. That side takes the other's. */
let shared_binders =
    (ctx: Ctx.t, tp1: TPat.t, body1: t, tp2: TPat.t, body2: t)
    : option((TPat.t, t, t)) => {
  switch (TPat.binders_of(tp1), TPat.binders_of(tp2)) {
  | ([_], [_]) => Some(shared_binder(ctx, tp1, body1, tp2, body2))
  | _ when TPat.binds_any_number(tp1) =>
    let (_, tp2, body2) = under_binder(ctx, tp2, body2);
    Some((tp2, body1, body2));
  | _ when TPat.binds_any_number(tp2) =>
    let (_, tp1, body1) = under_binder(ctx, tp1, body1);
    Some((tp1, body1, body2));
  | (bs1, bs2) when List.length(bs1) != List.length(bs2) => None
  | (bs1, bs2) =>
    /* All binders are renamed at once ([subst_many]): one at a time, a
       permuted list (`poly a, b` against `poly b, a`) would capture. Each
       position takes the second side's name, else the first's, as long
       as it is free in neither body, does not shadow ctx, and is not
       already taken; otherwise a fresh renaming. */
    let names = bs => List.filter_map(~f=TPat.tyvar_of_utpat, bs);
    let free1 = lazy(mentioned_vars(~bound=names(bs1), body1));
    let free2 = lazy(mentioned_vars(~bound=names(bs2), body2));
    let mem = (x, xs) => List.mem(xs, x, ~equal=TyVar.equal);
    let usable = (used, x) =>
      !is_bound(ctx, x)
      && !mem(x, Lazy.force(free1))
      && !mem(x, Lazy.force(free2))
      && !mem(x, used);
    let (rev_targets, _) =
      List.fold2_exn(
        bs1,
        bs2,
        ~init=([], []),
        ~f=((rev_targets, used), b1, b2) => {
          let target =
            switch (TPat.tyvar_of_utpat(b2), TPat.tyvar_of_utpat(b1)) {
            | (Some(x), _)
                when
                  !shadows(ctx, b2, body2)
                  && !mem(x, Lazy.force(free1))
                  && !mem(x, Lazy.force(free2))
                  && !mem(x, used) =>
              Some((x, b2))
            | (_, Some(x))
                when
                  !shadows(ctx, b1, body1)
                  && !mem(x, Lazy.force(free1))
                  && !mem(x, Lazy.force(free2))
                  && !mem(x, used) =>
              Some((x, b1))
            | (Some(x), _) =>
              let x' = TyVar.fresh(~taken=x' => !usable(used, x'), x);
              Some((x', TPat.rename(x', b2)));
            | (None, Some(x)) =>
              let x' = TyVar.fresh(~taken=x' => !usable(used, x'), x);
              Some((x', TPat.rename(x', b1)));
            | (None, None) => None
            };
          (
            [target, ...rev_targets],
            Option.value_map(target, ~default=used, ~f=((x, _)) =>
              [x, ...used]
            ),
          );
        },
      );
    let targets = List.rev(rev_targets);
    let args =
      List.map(targets, ~f=target =>
        switch (target) {
        | Some((x, _)) => Var(x) |> temp
        | None => Unknown(Internal) |> temp
        }
      );
    let binders =
      List.map2_exn(targets, bs2, ~f=(target, b2) =>
        switch (target) {
        | Some((_, b)) => b
        | None => b2
        }
      );
    Some((
      TPat.fresh(Tuple(binders)),
      subst_many(args, bs1, body1),
      subst_many(args, bs2, body2),
    ));
  };
};

/* What the parameters of a type member's name bind in its definition, with the
   name's pattern given the names they are bound as. */
let bind_member_params = (ctx: Ctx.t, tp: TPat.t): (Ctx.t, TPat.t) => {
  let rec go = (tp: TPat.t): (Ctx.t, TPat.t) => {
    let (term, rewrap) = IdTagged.unwrap(tp);
    switch (term) {
    | Nonrec(inner) =>
      let (ctx, inner) = go(inner);
      (ctx, (Nonrec(inner): TPat.term) |> rewrap);
    | Parens(inner) =>
      let (ctx, inner) = go(inner);
      (ctx, (Parens(inner): TPat.term) |> rewrap);
    | Param(head, params) =>
      let (ctx, params) =
        List.fold_map(params, ~init=ctx, ~f=(ctx, param) =>
          bind_tpat_abstract(~site=true, ~skip_base=true, ctx, param)
        );
      (ctx, (Param(head, params): TPat.term) |> rewrap);
    | Var(_)
    | Tuple(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => (ctx, tp)
    };
  };
  go(tp);
};

/* ctx where the names [tp] binds stay as they are written. */
let keep_written =
    (~arity=0, ~kind=Ctx.Abstract, ctx: Ctx.t, tp: TPat.t): Ctx.t =>
  List.fold(TPat.binders_of(tp), ~init=ctx, ~f=(ctx, b) =>
    switch (TPat.tyvar_of_utpat(b)) {
    | Some(name) =>
      Ctx.extend_tvar(
        ctx,
        {
          name,
          in_term: name,
          id: TPat.rep_id(TPat.unwrap_parens(b)),
          written_at: TPat.place_of_name(b),
          kind,
          typ_kind: TypKind.of_param_count(arity),
        },
      )
    | None => ctx
    }
  );

/* The parameters of the declaration that [tp] is the head of, and its name. */
let rec head_and_params = (tp: TPat.t): (TPat.t, list(TPat.t)) =>
  switch (TPat.unwrap_parens(tp).term) {
  | Nonrec(inner) => head_and_params(inner)
  | Param(head, params) => (head, params)
  | Var(_)
  | Tuple(_)
  | Parens(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => (tp, [])
  };

let rec is_syn = (ty: t): bool =>
  switch (ty |> written_term) {
  | Parens(x)
  | Projector(_, x) => is_syn(x)
  | Unknown(SynSwitch) => true
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Deferral
  | Label(_)
  | Var(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | List(_)
  | Arrow(_)
  | Prod(_)
  | Sum(_)
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | TypeMember(_)
  | Sig(_) => false
  };

/* Whether a value checked at `poly tp -> body` is put under a `typfun` for it:
   each binder can be named, and the body says something. */
let puts_under_typfun = (tp: TPat.t, body: t): bool => {
  let names = TPat.tyvars_of(tp);
  List.length(names) == List.length(TPat.binders_of(tp))
  && !List.contains_dup(names, ~compare=TyVar.compare)
  && !List.exists(names, ~f=Ctx.is_base_typ)
  && !is_syn(body);
};

/* ctx where the values [names] stay as they are written: a path may start at
   one (`m` in `m.T`), and statics reads it where they are bound. */
let keep_values_written = (ctx: Ctx.t, names: list(Var.t)): Ctx.t =>
  List.fold(names, ~init=ctx, ~f=(ctx, x) =>
    Ctx.extend(
      ctx,
      VarEntry({
        name: TyVar.of_written(x),
        id: Id.invalid,
        typ: Unknown(Internal) |> temp,
        custom_statics: None,
        known: Known.nothing,
      }),
    )
  );

/* Each written equation can use the first local declaration further
   down. In a hole those names stay written until statics reaches it.
   Add just the missing bindings, preserving preceding paths. */
let forward_scope = (~by_site=false, heads) => {
  let types =
    List.fold_right(heads, ~init=Ctx.TyVarMap.empty, ~f=(tp, types) =>
      switch (TPat.alias_head(tp)) {
      | Some((x, head, _)) when !Ctx.is_base_typ(x) =>
        let key = TyVar.of_written(TyVar.written(x));
        let name = by_site ? TPat.declared_name(head, x) : x;
        Ctx.TyVarMap.set(types, ~key, ~data=(name, head));
      | Some(_)
      | None => types
      }
    );
  (ctx, def) =>
    List.fold(TypWalk.type_dependencies(def), ~init=ctx, ~f=(ctx, x) =>
      switch (Ctx.TyVarMap.find(types, x)) {
      | Some((name, head))
          when !by_site || Option.is_none(Ctx.lookup_tvar(ctx, name)) =>
        bind_named(ctx, ~name, head, Abstract)
      | Some(_)
      | None => ctx
      }
    );
};

/* What is done with the types in an expression, each where ctx has the names
   that the expression itself binds above it. */
type in_exp = {
  f_typ: (Ctx.t, t) => t,
  /* The name of a `typfun`. */
  f_binder: (Ctx.t, TPat.t) => Ctx.t,
  /* The declaration `type tp = def`, and ctx below it. */
  f_decl: (~forward: Ctx.t => Ctx.t, Ctx.t, TPat.t, t) => (Ctx.t, TPat.t, t),
};
/* The names are in scope where statics has them: a variable of a pattern in
   the parts of the pattern after it too, and a function's in the function. */
let map_types_in_exp =
    ({ f_typ, f_binder, f_decl }: in_exp, ctx: Ctx.t, exp: TermBase.Exp.t)
    : TermBase.Exp.t => {
  /* These name-only contexts keep local declarations abstract. Remember
     their written bodies by binding site for source tuple labels. */
  let aliases = ref(Id.Map.empty);
  let f_decl = (~forward, ctx, tp, def) => {
    let (below, tp, def) = f_decl(~forward, ctx, tp, def);
    Option.iter(TPat.tyvar_of_utpat(tp), ~f=x =>
      Option.iter(Ctx.lookup_tvar_id(below, x), ~f=id =>
        aliases := Id.Map.set(aliases^, ~key=id, ~data=def)
      )
    );
    (below, tp, def);
  };
  let lookup = (ctx, x) =>
    switch (
      Option.bind(Ctx.lookup_tvar_id(ctx, x), ~f=Id.Map.find(aliases^))
    ) {
    | Some(_) as ty => ty
    | None => Ctx.lookup_alias(ctx, x)
    };
  let rec go = (ctx, exp) =>
    TermBase.Exp.map_term(
      ~f_exp=node(ctx),
      ~f_typ=(_, ty) => f_typ(ctx, ty),
      exp,
    )
  and node = (ctx, continue, e) =>
    TermBase.Exp.program(
      ~enter,
      ~f_exp=ordinary,
      ~f_typ=(ctx, _, ty) => f_typ(ctx, ty),
      ctx,
      continue,
      e,
    )
  and enter = (ctx, exp: TermBase.Exp.t) => {
    let (term, rewrap) = IdTagged.unwrap(exp);
    switch (term) {
    | TyAlias(tp, def, _) =>
      let (ctx, tp, def) = f_decl(~forward=Fn.id, ctx, tp, def);
      Some((
        ctx,
        (body => (TyAlias(tp, def, body): TermBase.Exp.term) |> rewrap),
      ));
    | Let(p, def, _) =>
      let (below, p, def) = binding(ctx, p, def);
      Some((
        below,
        (body => (Let(p, def, body): TermBase.Exp.term) |> rewrap),
      ));
    | ModuleExp(mp, def, _) =>
      let (below, mp, def) = module_binding(ctx, mp, def);
      Some((
        below,
        (body => (ModuleExp(mp, def, body): TermBase.Exp.term) |> rewrap),
      ));
    | _ => None
    };
  }
  and ordinary = (ctx, continue, exp: TermBase.Exp.t): TermBase.Exp.t => {
    let (term, rewrap) = IdTagged.unwrap(exp);
    switch (term) {
    | TypFun(tp, body, name) =>
      let ctx = f_binder(ctx, tp);
      (TypFun(tp, go(ctx, body), name): TermBase.Exp.term) |> rewrap;
    | Fun(p, body, typ, name) =>
      let (below, p) = pat(ctx, p);
      let typ = Option.map(typ, ~f=f_typ(ctx));
      (Fun(p, go(below, body), typ, name): TermBase.Exp.term) |> rewrap;
    | Forall(p, body) =>
      let (below, p) = pat(ctx, p);
      (Forall(p, go(below, body)): TermBase.Exp.term) |> rewrap;
    | FixF(p, body, env) =>
      let (below, p) = pat(ctx, p);
      (FixF(p, go(below, body), env): TermBase.Exp.term) |> rewrap;
    | Match(scrut, rules) =>
      let rule = ((p, body)) => {
        let (below, p) = pat(ctx, p);
        (p, go(below, body));
      };
      let scrut = go(ctx, scrut);
      (Match(scrut, List.map(rules, ~f=rule)): TermBase.Exp.term) |> rewrap;
    | Module(items) =>
      let heads = List.map(TermBase.module_equations(items), ~f=fst);
      let ahead = forward_scope(heads);
      let (_, items) = List.fold_map(items, ~init=ctx, ~f=item(~ahead));
      (Module(items): TermBase.Exp.term) |> rewrap;
    /* The forms above are the ones that bind type variables or values. */
    | _ => continue(exp)
    };
  }
  and item = (~ahead, ctx, item: TermBase.Mod.t): (Ctx.t, TermBase.Mod.t) => {
    let (term, rewrap) = IdTagged.unwrap(item);
    let map = () =>
      TermBase.Mod.map_term(
        ~f_exp=node(ctx),
        ~f_typ=(_, ty) => f_typ(ctx, ty),
        item,
      );
    switch (term) {
    | ModType(tp, def) =>
      let (ctx, tp, def) =
        f_decl(~forward=c => ahead(c, def), ctx, tp, def);
      (ctx, (ModType(tp, def): TermBase.Mod.term) |> rewrap);
    | ModLet(p, def) =>
      let (below, p, def) = binding(ctx, p, def);
      (below, (ModLet(p, def): TermBase.Mod.term) |> rewrap);
    | ModRenamed(labels, p, def) =>
      let (below, p, def) = binding(ctx, p, def);
      (below, (ModRenamed(labels, p, def): TermBase.Mod.term) |> rewrap);
    | ModuleMod(mp, def) =>
      let (below, mp, def) = module_binding(ctx, mp, def);
      (below, (ModuleMod(mp, def): TermBase.Mod.term) |> rewrap);
    | ModVal(x, _) => (keep_values_written(ctx, [x]), map())
    | ModExp(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => (ctx, map())
    };
  }
  and pat = (ctx, p: TermBase.Pat.t): (Ctx.t, TermBase.Pat.t) => {
    let (term, rewrap) = IdTagged.unwrap(p);
    let (ctx, term): (Ctx.t, TermBase.Pat.term) =
      switch (term) {
      | Var(x) => (keep_values_written(ctx, [x]), term)
      | Asc(inner, ty) =>
        let ty = f_typ(ctx, ty);
        let (ctx, inner) = pat(ctx, inner);
        (ctx, Asc(inner, ty));
      | Tuple(entries) =>
        let (ctx, entries) =
          List.fold_map(
            entries,
            ~init=ctx,
            ~f=(ctx, entry) => {
              let (ctx, value) = pat(ctx, TupleEntry.value(entry));
              (ctx, TupleEntry.map(_ => value, entry));
            },
          );
        (ctx, Tuple(entries));
      | ListLit(ps) =>
        let (ctx, ps) = List.fold_map(ps, ~init=ctx, ~f=pat);
        (ctx, ListLit(ps));
      | Cons(hd, tl) =>
        let (ctx, hd) = pat(ctx, hd);
        let (ctx, tl) = pat(ctx, tl);
        (ctx, Cons(hd, tl));
      | TypeParams(fn, tp) =>
        let (ctx, fn) = pat(ctx, fn);
        (ctx, TypeParams(fn, tp));
      | Ap(fn, arg) =>
        let (ctx, fn) = pat(ctx, fn);
        let (ctx, arg) = pat(ctx, arg);
        (ctx, Ap(fn, arg));
      | Parens(inner) =>
        let (ctx, inner) = pat(ctx, inner);
        (ctx, Parens(inner));
      | Projector(data, inner) =>
        let (ctx, inner) = pat(ctx, inner);
        (ctx, Projector(data, inner));
      | Qualified(_)
      | Constructor(_)
      | MultiHole(_) =>
        let p =
          TermBase.Pat.map_term(
            ~f_exp=node(ctx),
            ~f_typ=(_, ty) => f_typ(ctx, ty),
            p,
          );
        (ctx, p.term);
      | Invalid(_)
      | EmptyHole
      | Wild
      | Atom(_)
      | LabelLit(_) => (ctx, term)
      };
    (ctx, term |> rewrap);
  }
  /* `let p = def`. In `let f(x)(y) : t = def` each parameter is in scope after
     it, t and def included, and f with them. */
  and binding =
      (ctx, p: TermBase.Pat.t, def): (Ctx.t, TermBase.Pat.t, TermBase.Exp.t) =>
    switch (SugaredLet.detect(p)) {
    | Some(_) =>
      let below =
        keep_values_written(ctx, Pat.bound_vars(SugaredLet.binder(p)));
      let rec spine = (p: TermBase.Pat.t): (Ctx.t, TermBase.Pat.t) =>
        switch (p.term) {
        | TypeParams(fn, tp) =>
          let (ctx, fn) = spine(fn);
          (
            f_binder(ctx, tp),
            {
              ...p,
              term: TypeParams(fn, tp),
            },
          );
        | Ap(fn, arg) =>
          let (ctx, fn) = spine(fn);
          let (ctx, arg) = pat(ctx, arg);
          (
            ctx,
            {
              ...p,
              term: Ap(fn, arg),
            },
          );
        /* What the parameters are applied to is the name, by SugaredLet.detect. */
        | _ => (below, snd(pat(ctx, p)))
        };
      let (within, p) =
        switch (p.term) {
        | Asc({ term: Ap(_) | TypeParams(_), _ } as inner, ret) =>
          let (within, inner) = spine(inner);
          (
            within,
            {
              ...p,
              term: (Asc(inner, f_typ(within, ret)): TermBase.Pat.term),
            },
          );
        /* Without a type for its result, it is the applications itself. */
        | _ => spine(p)
        };
      (below, p, go(within, def));
    | None =>
      let (below, p) = pat(ctx, p);
      let def =
        if (RecursiveBinding.possible(Pat.get_num_of_vars(p), def)) {
          let group = RecursiveBinding.group(~lookup=lookup(ctx), p, def);
          let inside =
            keep_values_written(ctx, List.map(group.functions, ~f=fst));
          TermBase.Exp.map_term(
            ~f_typ=(_, ty) => f_typ(inside, ty),
            ~f_exp=
              (continue, e) =>
                RecursiveBinding.outside(group, e)
                  ? go(ctx, e) : node(inside, continue, e),
            def,
          );
        } else {
          go(ctx, def);
        };
      (below, p, def);
    }
  and module_binding =
      (ctx, mp: TermBase.MPat.t, def)
      : (Ctx.t, TermBase.MPat.t, TermBase.Exp.t) => {
    /* This walk also runs before printing. Map a parameterized header
       under exactly the scopes of a let, then put its module syntax back. */
    let p = MPat.to_pat(mp);
    if (Option.is_some(SugaredLet.detect(p))) {
      let (below, p, def) = binding(ctx, p, def);
      (below, Option.value_exn(MPat.of_pat(p)), def);
    } else {
      let below = keep_values_written(ctx, Option.to_list(MPat.name(mp)));
      (
        below,
        TermBase.MPat.map_term(~f_typ=(_, ty) => f_typ(ctx, ty), mp),
        go(
          RecursiveBinding.possible(Pat.get_num_of_vars(p), def)
            ? below : ctx,
          def,
        ),
      );
    };
  };
  go(ctx, exp);
};

let type_function = (params: list(TPat.t), body: t): t =>
  switch (params) {
  | [] => body
  | [param] => TypAbs(param, body) |> temp
  | [_, ..._] => TypAbs(TPat.fresh(Tuple(params)), body) |> temp
  };

/* A declaration in a malformed type can itself introduce constructors,
   hiding earlier module names. Only their names are needed here.
   Keep the sum in scope in case a later alias reintroduces them. */
let rec declared_sum = (ctx, ty) =>
  switch (written_term(strip_wrappers(ty))) {
  | Sum(ctrs) => Some(ctrs)
  | TypAbs(tp, body)
  | Rec(tp, body) => declared_sum(keep_written(ctx, tp), body)
  | Var(x) => Option.bind(Ctx.lookup_alias(ctx, x), ~f=declared_sum(ctx))
  | _ => None
  };

/* The variable a selection (`m.T`, `m.P.T`, `S(Int)..T`) is rooted at. */
let rec long_path_root = (ty: t): option(TyVar.t) =>
  switch (written_term(ty)) {
  | Var(root) => Some(root)
  /* What has ended is no name in a context. */
  | Path(Literal(_) | Hidden(_) | This) => None
  | Parens(ty)
  | Projector(_, ty)
  | TypParamAp(ty, _)
  | Path(
      Select(ty, _, _) | Call(ty, _) | Instantiate(ty, _) | Narrow(ty, _),
    )
  | ProdProjection(ty, _) => long_path_root(ty)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Deferral
  | List(_)
  | Arrow(_)
  | Prod(_)
  | ProdExtension(_)
  | Sum(_)
  | Rec(_)
  | Poly(_)
  | TypAbs(_)
  | TypTuple(_)
  | Sig(_)
  | TypeMember(_) => None
  };

let at_this = (this: t, path: t): t =>
  switch (written_term(path)) {
  | Path(This) => this
  | _ => path
  };
let resolved = (~this: t, k) =>
  Known.map_members(~f=TypWalk.map_roots(at_this(this)), k);

/* The places of a name that are other modules, itself first if it is one, each with
   that one's path. What is in a module that is at two of them is at the first. */
let aliases_of: Ctx.var_entry => list((t, t)) = {
  let found = ObjectTable.create();
  entry =>
    ObjectTable.find_or_add(
      found,
      entry,
      () => {
        let owner = temp(Var(entry.name));
        List.map(
          Known.first_places(resolved(~this=owner, entry.known)),
          ~f=((first, place)) =>
          (project(~last=ModuleStep, owner, place), first)
        );
      },
    );
};

/* The other module that is at the place [path] of a name. */
let alias_at = ({ name, known, _ }: Ctx.var_entry, path): option(t) => {
  let rec go = (path: t): option(Known.t) =>
    switch (written_term(path)) {
    | Var(x) => Option.some_if(TyVar.equal(x, name), known)
    | Path(Select(p, ModuleStep, { term: Label(member), _ })) =>
      Option.map(go(p), ~f=Known.member(_, member))
    | Parens(p)
    | Projector(_, p) => go(p)
    /* No other path is a place of a name. */
    | _ => None
    };
  Option.bind(go(path), ~f=it => it.at)
  |> Option.map(~f=TypWalk.map_roots(at_this(temp(Var(name)))));
};

/* The name that a path was written by, where it can still be read. */
let written_spelling = (scope, alias) =>
  List.find_map(IdTagged.called(alias), ~f=({ name, _ }) =>
    Option.some_if(List.for_all(free_vars(name), ~f=is_bound(scope)), name)
  )
  |> Option.value(~default=alias);

/* VALID in the scope: the places there of each hidden name, the first one first. */
let places_in_scope: (Ctx.t, TyVar.t) => list(t) = {
  let by_scope = ObjectTable.create();
  (ctx, h) =>
    switch (Ctx.type_scope(ctx)) {
    | [] => []
    | [_, ..._] as scope =>
      Hashtbl.find_or_add(
        ObjectTable.find_or_add(by_scope, scope, Hashtbl.Poly.create),
        h,
        ~default=() =>
        List.fold(scope, ~init=[], ~f=(found, entry: Ctx.entry) =>
          switch (entry) {
          | VarEntry(entry) =>
            List.find_map(aliases_of(entry), ~f=((place, path)) =>
              switch (written_term(path)) {
              | Path(Hidden({ name, _ })) when TyVar.equal(name, h) =>
                Some(place)
              | _ => None
              }
            )
            |> Option.value_map(~default=found, ~f=place => [place, ...found])
          | TVarEntry(_)
          | ConstructorEntry(_)
          | TheoremEntry(_)
          | LivelitEntry(_) => found
          }
        )
      )
    };
};
let place_in_scope = (ctx, h) => List.hd(places_in_scope(ctx, h));
let at_places = place_of =>
  TypWalk.map_roots(path =>
    switch (written_term(path)) {
    | Path(Hidden({ name, _ })) =>
      Option.value(place_of(name), ~default=path)
    | _ => path
    }
  );
let hidden_in_scope = ctx => at_places(place_in_scope(ctx));

/* Give the first names of the modules selected by [resolve] and keep the
   views needed to pass the arguments. When leaving a scope, only names
   ending there need to be replaced. [place_of]: the place of a hidden name. */
let spell_path = (~at: Ctx.t, ~resolve, ~place_of, ctx: Ctx.t, path: t): t => {
  let by = (p, alias: option(t)) =>
    switch (alias) {
    /* A hole can stand for either of two different things. It gives neither
       another name, even if both M and M.x have it as their path. */
    | Some(alias) when Known.is_a_hole(alias) => p
    | Some(alias) =>
      switch (written_term(alias)) {
      | Path(Call(_) | Instantiate(_)) => written_spelling(at, alias)
      | _ => alias
      }
    | None => p
    };
  TypWalk.map_value_path(
    (below, p) => {
      let p = below(p);
      switch (written_term(p)) {
      | Parens(p)
      | Projector(_, p) => p
      /* A view is required at an argument. Adding it at the root
         of an ordinary selection changes the preferred spelling
         and can keep inserting another view under the last one. */
      | Prod(_) => TypWalk.map_parts(written_spelling(at), p)
      | Path(Call(f, x)) =>
        let arg = written_spelling(at, x);
        phys_equal(x, arg) ? p : with_term(p, Path(Call(f, arg)));
      | Var(x) when resolve(x) =>
        Ctx.lookup_var_named(ctx, x)
        |> Option.bind(~f=(entry: Ctx.var_entry) => entry.known.at)
        |> by(p)
      | Path(Select(_, ModuleStep, _)) =>
        long_path_root(p)
        |> Option.filter(~f=resolve)
        |> Option.bind(~f=Ctx.lookup_var_named(ctx))
        |> Option.bind(~f=alias_at(_, p))
        |> by(p)
      /* No other step supplies a name to replace. */
      | _ => p
      };
    },
    path,
  )
  |> at_places(place_of)
  |> (spelled => equal(spelled, path) ? path : spelled);
};

let spelled_path = (~at, ctx, path) =>
  spell_path(
    ~at,
    ~resolve=_ => true,
    ~place_of=place_in_scope(ctx),
    ctx,
    path,
  );
