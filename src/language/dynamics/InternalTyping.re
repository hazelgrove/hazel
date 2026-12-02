open Util;

[@deriving (show({with_path: false}), sexp, yojson)]
type term =
  | Exp(DHExp.t)
  | Pat(Pat.t);

[@deriving (show({with_path: false}), sexp, yojson)]
type info = {
  term,
  ty: Ty.t,
  co_ctx: CoCtx.t,
  failed_cast: option(Ty.t),
};

[@deriving (show({with_path: false}), sexp, yojson)]
type t = Id.Map.t(info);

let ty_of = (id: Id.t, m: t): option(Ty.t) =>
  Id.Map.find_opt(id, m) |> Option.map(~f=info => info.ty);

/* The terms a failing cast casts, each by its representative id */
let failed_casts = (m: t): list(Id.t) =>
  Id.Map.fold(
    (id, info, ids) =>
      switch (info) {
      | {failed_cast: Some(_), term: Exp(d), _}
          when Id.equal(id, DHExp.rep_id(d)) => [
          id,
          ...ids,
        ]
      | {failed_cast: Some(_) | None, _} => ids
      },
    m,
    [],
  );

let co_ctx_of = (id: Id.t, m: t): CoCtx.t =>
  Id.Map.find_opt(id, m)
  |> Option.value_map(~default=CoCtx.empty, ~f=info => info.co_ctx);

let unknown = () => Ty.unknown(Internal);

let meet_all = (ctx: Ctx.t, tys: list(Ty.t)): Ty.t =>
  Ty.meet_all(~empty=unknown(), ctx, tys) |> Option.value(~default=unknown());

/* A variable's type, where the term is typed */
type scope = Var.t => option(Ty.t);

let extend = (scope: scope, bindings: list((Var.t, Ty.t))): scope =>
  x =>
    switch (List.Assoc.find(bindings, x, ~equal=Var.equal)) {
    | Some(ty) => Some(ty)
    | None => scope(x)
    };

let scope_of_ctx = (ctx: Ctx.t): scope =>
  x =>
    Ctx.lookup_var(ctx, x)
    |> Option.map(~f=(entry: Ctx.var_entry) => entry.typ);

/* The variables [p] binds, at their types when [p] matches a [ty], with
   each of [p]'s nodes recorded in [m] at the type it matches */
let rec bindings =
        (ctx: Ctx.t, p: Pat.t, ty: Ty.t, m: t): (list((Var.t, Ty.t)), t) => {
  let m =
    List.fold_left(IdTagged.ids(p), ~init=m, ~f=(m, id) =>
      Id.Map.add(
        id,
        {
          term: Pat(p),
          ty,
          co_ctx: CoCtx.empty,
          failed_cast: None,
        },
        m,
      )
    );
  let all = (pats_tys, m) =>
    List.fold_left(
      pats_tys,
      ~init=([], m),
      ~f=((bound, m), (p, ty)) => {
        let (bound', m) = bindings(ctx, p, ty, m);
        (bound @ bound', m);
      },
    );
  switch (Pat.term_of(p)) {
  | Var(x) => ([(x, ty)], m)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | Label(_)
  | Constructor(_) => ([], m)
  | Parens(p)
  | Projector(_, p) => bindings(ctx, p, ty, m)
  | Asc(p, t) => bindings(ctx, p, t, m)
  | ListLit(ps) =>
    let elem = MatchedTyp.list_tolerant(ctx, ty);
    all(List.map(ps, ~f=p => (p, elem)), m);
  | Cons(hd, tl) =>
    all([(hd, MatchedTyp.list_tolerant(ctx, ty)), (tl, ty)], m)
  /* Elaboration orders a tuple's entries as its type's */
  | Tuple(entries) =>
    let tys =
      switch (MatchedTyp.args(ctx, ty, List.length(entries))) {
      | Ok(tys) => tys
      | Error(_) => List.map(entries, ~f=_ => unknown())
      };
    all(List.zip_exn(List.map(entries, ~f=TupleEntry.value), tys), m);
  | Ap(ctr, arg) =>
    let payload =
      switch (Pat.term_of(ctr), Ty.get_sum_constructors(ctx, ty)) {
      | (Constructor(name, _), Some(variants)) =>
        List.find_map(variants, ~f=variant =>
          switch (variant) {
          | ConstructorMap.Variant(c, _, payload)
              when Constructor.equal(c, name) => payload
          | Variant(_)
          | BadEntry(_) => None
          }
        )
      | (_, _) => None
      };
    bindings(ctx, arg, Option.value(payload, ~default=unknown()), m);
  };
};

let without = (co_ctx: CoCtx.t, bound: list((Var.t, Ty.t))): CoCtx.t =>
  VarMap.filter(
    ((x, _)) => !List.Assoc.mem(bound, x, ~equal=Var.equal),
    co_ctx,
  );

let only = (ty_of_one: Ty.t => Ty.t, tys: list(Ty.t)): Ty.t =>
  switch (tys) {
  | [ty] => ty_of_one(ty)
  | _ => unknown()
  };

/* A subterm's type and co-context; go adds the subterm */
type typed = {
  ty: Ty.t,
  co_ctx: CoCtx.t,
};

let rec go = (ctx: Ctx.t, scope: scope, d: DHExp.t, m: t): (typed, t) => {
  let go' = (~scope=scope, d, m) => go(ctx, scope, d, m);
  let union = infos => CoCtx.union(List.map(infos, ~f=info => info.co_ctx));
  /* [ds] typed in this scope, and a type from theirs */
  let of_children = (ty_of_children, ds, m) => {
    let (infos, m) =
      List.fold_right(
        ds,
        ~init=([], m),
        ~f=(d, (infos, m)) => {
          let (info, m) = go'(d, m);
          ([info, ...infos], m);
        },
      );
    let ty = ty_of_children(List.map(infos, ~f=info => info.ty));
    (
      {
        ty,
        co_ctx: union(infos),
      },
      m,
    );
  };
  /* [body] typed with [p]'s bindings, which its co-context leaves out */
  let under = (p, p_ty, body, m) => {
    let (bound, m) = bindings(ctx, p, p_ty, m);
    let (body, m) = go'(~scope=extend(scope, bound), body, m);
    (
      {
        ...body,
        co_ctx: without(body.co_ctx, bound),
      },
      m,
    );
  };
  let leaf = ty => (
    {
      ty,
      co_ctx: CoCtx.empty,
    },
    m,
  );
  let (info, m) =
    switch (DHExp.term_of(d)) {
    | Var(x) =>
      let ty = scope(x) |> Option.value(~default=unknown());
      (
        {
          ty,
          co_ctx: CoCtx.singleton(x, DHExp.rep_id(d), ty),
        },
        m,
      );
    | Atom(a) => leaf(Ty.atom(Atom.cls_of_t(a)))
    | LabelLit(name) => leaf(Ty.temp(Label(name)))
    | DrvQuote(_, sort) => leaf(Ty.temp(DrvQuoteTy(sort)))
    | BuiltinFun(name) =>
      Option.bind(Var.of_string(name), ~f=x =>
        Ctx.lookup_var(Builtins.ctx_init(None), x)
      )
      |> Option.value_map(~default=unknown(), ~f=(entry: Ctx.var_entry) =>
           entry.typ
         )
      |> leaf
    /* What statics recorded: a constructor's type */
    | Constructor(_, Some(Some(t))) => leaf(t)
    | Constructor(_, Some(None) | None)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | MetaVar(_)
    | Deferral
    | Undefined
    | LivelitName(_)
    | Module(_) => leaf(unknown())
    | Test(d1) => of_children(_ => Ty.prod([]), [d1], m)
    | HintedTest(d1, hint) => of_children(_ => Ty.prod([]), [d1, hint], m)
    | ListLit(ds) => of_children(tys => Ty.list(meet_all(ctx, tys)), ds, m)
    | Cons(hd, tl) =>
      of_children(
        fun
        | [hd, tl] => meet_all(ctx, [Ty.list(hd), tl])
        | _ => unknown(),
        [hd, tl],
        m,
      )
    | ListConcat(d1, d2) => of_children(meet_all(ctx), [d1, d2], m)
    | Tuple(entries) =>
      of_children(
        tys =>
          Ty.temp(
            Prod(
              List.map2_exn(entries, tys, ~f=(entry, ty) =>
                switch (TupleEntry.label_name(entry)) {
                | Some(name) => Ty.labeled_entry(name, ty)
                | None => TyBase.Unlabeled(ty)
                }
              ),
            ),
          ),
        List.map(entries, ~f=TupleEntry.value),
        m,
      )
    | TupleExtension(d1, d2) =>
      of_children(
        fun
        | [t1, t2] =>
          switch (
            Ty.weak_head_normalize(ctx, t1).term,
            Ty.weak_head_normalize(ctx, t2).term,
          ) {
          | (Prod(es1), Prod(es2)) =>
            Ty.temp(Ty.product_extension(es1, es2))
          | (_, _) => unknown()
          }
        | _ => unknown(),
        [d1, d2],
        m,
      )
    | Dot(d1, label) =>
      of_children(
        only(t =>
          switch (Ty.weak_head_normalize(ctx, t).term, Label.name(label)) {
          | (Prod(entries), Some(name)) =>
            Ty.find_entry(name, entries) |> Option.value(~default=unknown())
          | (_, _) => unknown()
          }
        ),
        [d1],
        m,
      )
    | Ap(_, f, arg) =>
      of_children(
        fun
        | [f, _] => snd(MatchedTyp.arrow_tolerant(ctx, f))
        | _ => unknown(),
        [f, arg],
        m,
      )
    | DeferredAp(f, args) =>
      of_children(
        _ => unknown(),
        [f, ...List.map(args, ~f=TupleEntry.value)],
        m,
      )
    | TypAp(f, t) =>
      of_children(
        only(f => {
          let (binder, body) = MatchedTyp.poly_pair_tolerant(ctx, f);
          switch (Option.bind(binder, ~f=b => b.term)) {
          | Some(name) => Ty.subst(t, name, body)
          | None => body
          };
        }),
        [f],
        m,
      )
    | UnOp(op, d1) =>
      of_children(
        _ =>
          switch (Operators.semantics_of_un_op(op)) {
          | Defined(_, out, _) => Ty.atom(Atom.cls_of_kind(out))
          | Undefined(_) => unknown()
          },
        [d1],
        m,
      )
    | BinOp(op, d1, d2) =>
      of_children(
        _ =>
          switch (Operators.semantics_of_bin_op(op)) {
          | Defined(_, _, out, _) => Ty.atom(Atom.cls_of_kind(out))
          | DefinedPoly(Equals | NotEquals) => Ty.atom(Bool)
          | Undefined(_) => unknown()
          },
        [d1, d2],
        m,
      )
    | If(cond, d1, d2) =>
      of_children(
        fun
        | [_, t1, t2] => meet_all(ctx, [t1, t2])
        | _ => unknown(),
        [cond, d1, d2],
        m,
      )
    | Seq(d1, d2) =>
      of_children(
        fun
        | [_, t] => t
        | _ => unknown(),
        [d1, d2],
        m,
      )
    /* What statics recorded: the type a cast casts to. The cast fails
       when its operand's type is inconsistent with it, as the evaluator
       decides (Ascriptions). */
    | Asc(d1, t) =>
      let (operand, m) = go'(d1, m);
      let m =
        Ty.is_consistent(Ctx.empty, operand.ty, t)
          ? m
          : List.fold_left(DHExp.info_ids(d1), ~init=m, ~f=(m, id) =>
              Id.Map.update(
                id,
                Option.map(~f=info =>
                  {
                    ...info,
                    failed_cast: Some(t),
                  }
                ),
                m,
              )
            );
      (
        {
          ty: t,
          co_ctx: operand.co_ctx,
        },
        m,
      );
    | Parens(d1)
    | Projector(_, d1)
    | DynamicErrorHole(d1, _)
    | ProofObject(d1)
    | TyAlias(_, _, d1)
    | Use(_, d1) => of_children(only(Fn.id), [d1], m)
    | Filter(kind, d1) =>
      let conds =
        switch (kind) {
        | Filter({pat, _}) => [pat]
        | Residue(_) => []
        };
      of_children(
        tys => List.last(tys) |> Option.value(~default=unknown()),
        conds @ [d1],
        m,
      );
    /* What statics recorded: a function's whole type */
    | Fun(p, body, fun_ty, _) =>
      let ty = Option.value(fun_ty, ~default=unknown());
      let (dom, _) = MatchedTyp.arrow_tolerant(ctx, ty);
      let (body, m) = under(p, dom, body, m);
      (
        {
          ty,
          co_ctx: body.co_ctx,
        },
        m,
      );
    | TypFun(tp, body, _) =>
      let binder = Typ.binder_of_tpat(tp);
      let (body, m) =
        go(Ctx.extend_dummy_tvar(ctx, binder.term), scope, body, m);
      (
        {
          ...body,
          ty: Ty.temp(Poly(binder, body.ty)),
        },
        m,
      );
    | Let(p, def, body)
    | Theorem(p, def, body) =>
      let (def, m) = go'(def, m);
      let (body, m) = under(p, def.ty, body, m);
      (
        {
          ...body,
          co_ctx: union([def, body]),
        },
        m,
      );
    | ModuleExp(_, def, body) =>
      let (def, m) = go'(def, m);
      let (body, m) = go'(body, m);
      (
        {
          ...body,
          co_ctx: union([def, body]),
        },
        m,
      );
    /* A recursive function's name has the function's type */
    | FixF(p, body, _) =>
      let ty =
        switch (DHExp.term_of(body)) {
        | Fun(_, _, Some(t), _) => t
        | _ => unknown()
        };
      let (body, m) = under(p, ty, body, m);
      (
        {
          ...body,
          ty,
        },
        m,
      );
    | Forall(p, body) =>
      let (body, m) = under(p, unknown(), body, m);
      (
        {
          ...body,
          ty: unknown(),
        },
        m,
      );
    | Match(scrut, rules) =>
      let (scrut, m) = go'(scrut, m);
      let (rules, m) =
        List.fold_right(
          rules,
          ~init=([], m),
          ~f=((p, d), (infos, m)) => {
            let (info, m) = under(p, scrut.ty, d, m);
            ([info, ...infos], m);
          },
        );
      let ty = meet_all(ctx, List.map(rules, ~f=info => info.ty));
      (
        {
          ty,
          co_ctx: union([scrut, ...rules]),
        },
        m,
      );
    /* A closure's variables are its environment's values, each typed once,
       when first used */
    | Closure(env, d1) =>
      let env_tys =
        Environment.map(
          v => lazy(fst(go(ctx, scope, v, Id.Map.empty)).ty),
          env,
        );
      let env_scope = x =>
        switch (Environment.lookup(env_tys, x)) {
        | Some(ty) => Some(Lazy.force(ty))
        | None => scope(x)
        };
      go'(~scope=env_scope, d1, m);
    };
  let m =
    List.fold_left(DHExp.info_ids(d), ~init=m, ~f=(m, id) =>
      Id.Map.add(
        id,
        {
          term: Exp(d),
          ty: info.ty,
          co_ctx: info.co_ctx,
          failed_cast: None,
        },
        m,
      )
    );
  (info, m);
};

let mk = (ctx: Ctx.t, d: DHExp.t): t =>
  snd(go(ctx, scope_of_ctx(ctx), d, Id.Map.empty));

let ty = (ctx: Ctx.t, d: DHExp.t): Ty.t =>
  fst(go(ctx, scope_of_ctx(ctx), d, Id.Map.empty)).ty;
