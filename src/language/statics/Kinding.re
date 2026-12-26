/* Kinds of types: a type function has an arrow kind, every other type
   `Type`. Type variables take their kind from the context. */

/* The kind of [ty] in [ctx]. A free type variable has the unknown kind,
   so `L(a)` with `L` unbound gets only the free-variable mark, not also
   one for applying it. [judge_operand]: what is done to the operand of a
   projection before the projection is reduced to find its kind, as only
   well-kinded types are reduced (erase_kind_errors). */
let rec kind_with =
        (
          ~judge_operand: (Ctx.t, Typ.t) => Typ.t,
          ~kinds: TypWalk.visits(TypKind.t),
          ~forms: Typ.normal_forms,
          ctx: Ctx.t,
          ty: Typ.t,
        )
        : TypKind.t =>
  TypWalk.visit(kinds, ty, () =>
    find_kind(~judge_operand, ~kinds, ~forms, ctx, ty)
  )
and find_kind = (~judge_operand, ~kinds, ~forms, ctx, ty) => {
  let kind_of_typ = kind_with(~judge_operand, ~kinds, ~forms);
  let kind_under = tp =>
    kind_with(
      ~judge_operand,
      ~kinds=TypWalk.under(TPat.tyvars_of(tp), kinds),
      ~forms=Typ.under_names(TPat.tyvars_of(tp), forms),
    );
  let slot_kinds = (ctx, arg) =>
    List.map(TypDeferral.slots(arg), ~f=slot =>
      TypDeferral.is_deferral(slot) ? None : Some(kind_of_typ(ctx, slot))
    );
  let type_ = TypKind.Type;
  switch (ty.term) {
  | Unknown(_)
  /* Only its signature says what it refers to. */
  | TypeMember(_) => TypKind.Unknown
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Deferral => type_
  | Var(name) =>
    switch (Ctx.lookup_tvar_typ_kind(ctx, name)) {
    | Some(kind) => kind
    | None when Ctx.is_base_typ(name) => TypKind.Type
    | None => TypKind.Unknown
    }
  | Parens(t)
  | Splice(t)
  | Projector(_, t) => kind_of_typ(ctx, t)
  | ProdProjection(operand, label) =>
    /* `M.T` has the kind of what the module's signature says it is, so a
       parameterized member's is `(Type, …) -> Type`. */
    let resolved =
      Typ.weak_head_normalize(
        ~forms,
        ctx,
        {
          ...ty,
          term: ProdProjection(judge_operand(ctx, operand), label),
        },
      );
    switch (resolved.term) {
    | ProdProjection(_) => type_
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Deferral
    | Var(_)
    | Parens(_)
    | Projector(_)
    | Splice(_)
    | List(_)
    | Arrow(_)
    | ProdExtension(_)
    | Prod(_)
    | Sum(_)
    | Poly(_)
    | ProofOf(_)
    | Sig(_)
    | TypeMember(_)
    | TypTuple(_)
    | TypAbs(_)
    | TypParamAp(_)
    | Rec(_) => kind_of_typ(ctx, resolved)
    };
  | List(_)
  | Arrow(_)
  | ProdExtension(_)
  | Prod(_)
  | Sum(_)
  | Poly(_)
  | ProofOf(_)
  | Sig(_) => type_
  | TypTuple(_) =>
    /* No kind on its own — only ever the second arg of `TypParamAp`,
       checked there. `Type` is a neutral fallback so an isolated
       `TypTuple` doesn't poison surrounding kind checks. */
    type_
  | TypAbs(param, body) =>
    let n = List.length(TPat.binders_of(param));
    let body_ctx = Typ.bind_apart(ctx, param);
    TypKind.arrows(
      List.init(n, ~f=_ => type_),
      kind_under(param, body_ctx, body),
    );
  | TypParamAp(fn, arg) =>
    TypKind.apply_slots_kind(kind_of_typ(ctx, fn), slot_kinds(ctx, arg))
  | Rec(param, body) =>
    /* `rec R -> body` has the kind of its body, and so has R. The parameters
       of a type function all have kind Type, so the body shows its kind with
       R's left unknown. Where it is R's own (`rec R -> R`) it stays unknown. */
    let body_ctx = Typ.bind_apart(~typ_kind=TypKind.Unknown, ctx, param);
    kind_under(param, body_ctx, body);
  };
};

let kind_of_judged = (~forms, ctx, ty) =>
  kind_with(
    ~judge_operand=(_, ty) => ty,
    ~kinds=TypWalk.visits(),
    ~forms,
    ctx,
    ty,
  );

/* The `?` for a written type of which nothing is known: a hole, as a `?` that
   is written is one. An internal unknown says that nobody wrote a type, and at
   a `let` statics would then read the definition as if it had no annotation. */
let written_unknown: Typ.term = Unknown(Hole(EmptyHole));

/* The type function [ty] names, at `?` for each of its arguments, whatever
   arguments [ty] gives it, `Either(?, ?)` for `Either` and `Either(Int)`, held
   by a `?` (Typ.ill_kinded). Just `?` if [ty] names no type function. [ty]
   is judged. */
let at_unknown_args = (~forms, ctx: Ctx.t, ty: Typ.t): Typ.t => {
  let rec callee = (ty: Typ.t): Typ.t =>
    switch (ty.term) {
    | Parens(ty)
    | Splice(ty)
    | Projector(_, ty)
    | TypParamAp(ty, _) => callee(ty)
    | Atom(_)
    | Unknown(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | TypAbs(_)
    | TypTuple(_)
    | Sum(_)
    | Prod(_)
    | Deferral
    | Label(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypeMember(_)
    | Sig(_) => ty
    };
  let rec apply = (ty: Typ.t, kind: TypKind.t): Typ.t =>
    switch (kind) {
    | Arrow(params, result) =>
      let arg =
        switch (
          List.map(params, ~f=_ => (Unknown(Internal): Typ.term) |> Typ.temp)
        ) {
        | [arg] => arg
        | args => TypTuple(args) |> Typ.temp
        };
      apply(TypParamAp(ty, arg) |> Typ.temp, result);
    | Type
    | Unknown => ty
    };
  let fn = callee(ty);
  switch (kind_of_judged(~forms, ctx, fn)) {
  | Arrow(_) as kind => Typ.ill_kinded(apply(fn, kind))
  | Type
  | Unknown => written_unknown |> Typ.temp
  };
};

/* What one judgement keeps: the judged form and the kind of each type, and the
   normal forms that finding kinds takes; and [own], the names in scope that
   recursive types have for themselves. */
type judged = {
  types: TypWalk.visits((Typ.t, TypKind.t)),
  forms: Typ.normal_forms,
  own: list(TyVar.t),
};

/* [ty], a type that must be a proper type, with each ill-kinded part
   replaced by `?`: an unapplied type function (`let x : Option`), a type
   application with the wrong number or kind of arguments (`Either(Int)`,
   `Option(Option)`), or one whose callee is not a type function
   (`Int(Bool)`), and an application with deferred slots
   (`Result(String, _)`), a type function unless applied. The callee of
   a well-kinded application is a type function, with ill-kinded parts of
   its own: `Result(Option, _)(Int)` is `?(Int)`, which is `?`. Those parts
   already carry a kind mark, so analyzing against `?` there keeps that
   mark from cascading into a mismatch on the annotated term. The `?` holds
   the type function that was written (Typ.ill_kinded), so that its
   constructors are known: a module's are in no context. With [any_kind],
   [ty] is an alias definition, which may itself be a type function
   (`abs a -> …`, `Result(String)`), and [own] the name it defines.

   INVARIANT: only well-kinded types are normalized. An ill-kinded one may have
   no normal form: `abs a -> (a(a), a(a))` applied to itself doubles at each
   step. So no part of a type may be passed over here. A signature's items are
   judged where its earlier members are bound, when it is closed
   (TypeDecl.close); and a projection or an extension is of types already
   judged, as its own kind is found by reducing it. */
let rec erase_kind_errors =
        (~any_kind=false, ~own=[], ctx: Ctx.t, ty: Typ.t): Typ.t =>
  erase(
    ~any_kind,
    ~judged={
      types: TypWalk.visits(),
      forms: Typ.new_normal_forms(),
      own,
    },
    ctx,
    ty,
  )
and erase = (~any_kind=false, ~judged as visits, ctx, ty) => {
  let (judged, kind) = judge(~judged=visits, ctx, ty);
  switch (kind) {
  | TypKind.Arrow(_) when !any_kind =>
    /* [judged] and not [ty], as what the `?` holds is normalized with it. */
    at_unknown_args(~forms=visits.forms, ctx, judged)
  | TypKind.Arrow(_)
  | TypKind.Type
  | TypKind.Unknown => judged
  };
}
/* [ty], of whatever kind, with its ill-kinded parts replaced, and the kind it
   has as written. Both at once, as finding the kind of a projection takes the
   other. */
and judge = (~judged, ctx: Ctx.t, ty: Typ.t): (Typ.t, TypKind.t) =>
  TypWalk.visit(judged.types, ty, () => judge_within(~judged, ctx, ty))
and judge_within = (~judged, ctx, ty) => {
  let go = erase(~judged, ctx);
  let judge_under = judge;
  let judge = judge(~judged);
  /* The body of a binder [tp], in the ctx it is read in. */
  let under = (~own=[], tp) => {
    types: TypWalk.under(TPat.tyvars_of(tp), judged.types),
    forms: Typ.under_names(TPat.tyvars_of(tp), judged.forms),
    own: own @ judged.own,
  };
  let kind_of_judged = kind_of_judged(~forms=judged.forms);
  let at_unknown_args = at_unknown_args(~forms=judged.forms);
  let rewrap = (term: Typ.term): Typ.t => {
    ...ty,
    term,
  };
  let proper = (term: Typ.term) => (rewrap(term), TypKind.Type);
  /* What takes entries of [tys]. Those of a parameter, or of a variable of a
     `poly`, cannot be known where they are taken: that is marked, and is `?`.
     Those of a recursive type inside itself can. */
  let reduced = (tys, term: Typ.term) => {
    let is_unknown = ty =>
      switch (Typ.weak_head_normalize(ctx, ty).term) {
      | Var(x) =>
        Ctx.is_abstract(ctx, x)
        && !List.mem(judged.own, x, ~equal=TyVar.equal)
      /* It has entries, or has none. */
      | _ => false
      };
    let ty =
      rewrap(List.exists(tys, ~f=is_unknown) ? written_unknown : term);
    (ty, kind_of_judged(ctx, ty));
  };
  switch (ty.term) {
  | TypParamAp(fn, arg) =>
    let (fn, fn_kind) = judge(ctx, fn);
    let slots =
      List.map(TypDeferral.slots(arg), ~f=slot =>
        TypDeferral.is_deferral(slot)
          ? (slot, None)
          : {
            let (slot, kind) = judge(ctx, slot);
            (slot, Some(kind));
          }
      );
    let slot_kinds = List.map(slots, ~f=snd);
    let ap =
      switch (List.map(slots, ~f=fst), TypDeferral.group(arg)) {
      | ([arg], None) => rewrap(TypParamAp(fn, arg))
      | (slots, _) =>
        rewrap(
          TypParamAp(
            fn,
            {
              ...arg,
              term: TypTuple(slots),
            },
          ),
        )
      };
    (
      Option.is_some(TypKind.apply_slots(fn_kind, slot_kinds))
        ? ap : at_unknown_args(ctx, ap),
      TypKind.apply_slots_kind(fn_kind, slot_kinds),
    );
  | Parens(t) =>
    let (t, kind) = judge(ctx, t);
    (rewrap(Parens(t)), kind);
  | Splice(t)
  | Projector(_, t) => judge(ctx, t)
  | TypAbs(tp, body) =>
    let (body, kind) =
      judge_under(~judged=under(tp), Typ.bind_apart(ctx, tp), body);
    let params = List.map(TPat.binders_of(tp), ~f=_ => TypKind.Type);
    (rewrap(TypAbs(tp, body)), TypKind.arrows(params, kind));
  | Arrow(t1, t2) => proper(Arrow(go(t1), go(t2)))
  | Prod(ts) => proper(Prod(List.map(~f=TupleEntry.map_type(go), ts)))
  | List(t) => proper(List(go(t)))
  | Sum(variants) =>
    proper(Sum(ConstructorMap.map_preserving(go, variants)))
  | Poly(tp, body) =>
    proper(
      Poly(tp, erase(~judged=under(tp), Typ.bind_apart(ctx, tp), body)),
    )
  /* A recursive type's name has the kind of the type. */
  | Rec(tp, body) =>
    let kind = kind_of_typ(ctx, ty);
    let ctx = Typ.bind_apart(~typ_kind=kind, ctx, tp);
    let judged = under(~own=TPat.tyvars_of(tp), tp);
    (rewrap(Rec(tp, erase(~any_kind=true, ~judged, ctx, body))), kind);
  | TypTuple(ts) => proper(TypTuple(List.map(~f=go, ts)))
  | Sig(Closed(_)) => proper(ty.term)
  | Sig(Open(_)) => raise(Sig.OpenSignature)
  | ProdProjection(t, label) =>
    let t = go(t);
    reduced([t], ProdProjection(t, label));
  | ProdExtension(t1, t2) =>
    let (t1, t2) = (go(t1), go(t2));
    reduced([t1, t2], ProdExtension(t1, t2));
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | Deferral
  | Var(_)
  | TypeMember(_)
  | ProofOf(_) => (ty, kind_of_judged(ctx, ty))
  };
}
/* Its own operand is all that judging a projection adds, so this ends. */
and kind_of_typ = (ctx: Ctx.t, ty: Typ.t): TypKind.t =>
  kind_with(
    ~judge_operand=erase_kind_errors(~any_kind=false),
    ~kinds=TypWalk.visits(),
    ~forms=Typ.new_normal_forms(),
    ctx,
    ty,
  );
