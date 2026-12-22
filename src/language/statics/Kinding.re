/* Kinds of types: a type function has an arrow kind, every other type
   `Type`. Type variables take their kind from the context. */

/* The kind of [ty] in [ctx]. A free type variable has the unknown kind,
   so `L(a)` with `L` unbound gets only the free-variable mark, not also
   one for applying it. */
let rec kind_of_typ = (ctx: Ctx.t, ty: Typ.t): TypKind.t => {
  let type_ = TypKind.Type;
  switch (ty.term) {
  | Unknown(_) => TypKind.Unknown
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | ExplicitNonlabel => type_
  | Var(name) =>
    switch (Ctx.lookup_tvar_typ_kind(ctx, name)) {
    | Some(kind) => kind
    | None when Ctx.is_base_typ(name) => TypKind.Type
    | None => TypKind.Unknown
    }
  | Parens(t)
  | Projector(_, t) => kind_of_typ(ctx, t)
  | ProdProjection(_) =>
    /* `M.T`: resolve through the module's labeled-tuple exports so
       a parameterized export reports its full `(Type, …) -> Type`
       kind. Same path `weak_head_normalize` follows. */
    let resolved = Typ.weak_head_normalize(ctx, ty);
    switch (resolved.term) {
    | ProdProjection(_) => type_
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | ExplicitNonlabel
    | Var(_)
    | Parens(_)
    | Projector(_)
    | List(_)
    | Arrow(_)
    | TupLabel(_)
    | ProdExtension(_)
    | Prod(_)
    | Sum(_)
    | Poly(_)
    | ProofOf(_)
    | Sig(_)
    | TypTuple(_)
    | TypAbs(_)
    | TypParamAp(_)
    | Rec(_) => kind_of_typ(ctx, resolved)
    };
  | List(_)
  | Arrow(_)
  | TupLabel(_)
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
    TypKind.arrows(List.init(n, ~f=_ => type_), kind_of_typ(body_ctx, body));
  | TypParamAp(fn, arg) =>
    TypKind.apply_slots_kind(kind_of_typ(ctx, fn), slot_kinds(ctx, arg))
  | Rec(param, body) =>
    /* `rec R -> body` has the kind of its body, and so has R. The parameters
       of a type function all have kind Type, so the body shows its kind with
       R's left unknown. Where it is R's own (`rec R -> R`) it stays unknown. */
    let body_ctx = Typ.bind_apart(~typ_kind=TypKind.Unknown, ctx, param);
    kind_of_typ(body_ctx, body);
  };
}
/* The kinds of the argument slots of a type application's argument
   [arg], None for a deferred slot (`_`). */
and slot_kinds = (ctx, arg: Typ.t): list(option(TypKind.t)) =>
  List.map(TypDeferral.slots(arg), ~f=slot =>
    TypDeferral.is_deferral(slot) ? None : Some(kind_of_typ(ctx, slot))
  );

/* Whether the type application `fn(arg)` is well kinded: the callee is a
   type function (or of unknown kind, already marked as free) and takes as
   many arguments as given, supplied or deferred, of matching kinds. Unless
   [any_kind], it must also return a proper type, so it defers no slot. */
let well_kinded_ap =
    (~any_kind=false, ctx: Ctx.t, fn: Typ.t, arg: Typ.t): bool =>
  switch (TypKind.apply_slots(kind_of_typ(ctx, fn), slot_kinds(ctx, arg))) {
  | Some(result) => any_kind || TypKind.consistent(result, TypKind.Type)
  | None => false
  };

/* The type function [ty] names, at `?` for each of its arguments, whatever
   arguments [ty] gives it: `Either(?, ?)` for `Either` and `Either(Int)`.
   None if [ty] names no type function. */
let at_unknown_args = (ctx: Ctx.t, ty: Typ.t): option(Typ.t) => {
  let rec callee = (ty: Typ.t): Typ.t =>
    switch (ty.term) {
    | Parens(ty)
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
    | ExplicitNonlabel
    | Label(_)
    | TupLabel(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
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
  switch (kind_of_typ(ctx, fn)) {
  | Arrow(_) as kind => Some(apply(fn, kind))
  | Type
  | Unknown => None
  };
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
   mark from cascading into a mismatch on the annotated term. With [hold],
   the `?` holds the type function that was written (Typ.ill_kinded), so
   that its constructors are known: a module's are in no context. With
   [any_kind], [ty] is an alias definition, which may itself be a type
   function (`abs a -> …`, `Result(String)`). */
let rec erase_kind_errors =
        (~any_kind=false, ~hold=false, ctx: Ctx.t, ty: Typ.t): Typ.t => {
  let erase_kind_errors = erase_kind_errors(~hold);
  let go = erase_kind_errors(~any_kind=false, ctx);
  let unknown = () =>
    (hold ? at_unknown_args(ctx, ty) : None)
    |> Option.value_map(
         ~default=(Unknown(Internal): Typ.term) |> Typ.temp,
         ~f=Typ.ill_kinded,
       );
  let rewrap = (term: Typ.term): Typ.t => {
    ...ty,
    term,
  };
  let kind = kind_of_typ(ctx, ty);
  switch (kind) {
  | TypKind.Arrow(_) when !any_kind => unknown()
  | TypKind.Arrow(_)
  | TypKind.Type
  | TypKind.Unknown =>
    switch (ty.term) {
    | TypParamAp(fn, arg) when !well_kinded_ap(~any_kind, ctx, fn, arg) =>
      unknown()
    | TypParamAp(fn, arg) =>
      let arg =
        switch (TypDeferral.group(arg)) {
        | Some(args) => {
            ...arg,
            term: (TypTuple(List.map(~f=go, args)): Typ.term),
          }
        | None => go(arg)
        };
      rewrap(TypParamAp(erase_kind_errors(~any_kind=true, ctx, fn), arg));
    | Parens(t) => rewrap(Parens(erase_kind_errors(~any_kind, ctx, t)))
    | Projector(p, t) =>
      rewrap(Projector(p, erase_kind_errors(~any_kind, ctx, t)))
    | TypAbs(tp, body) =>
      rewrap(
        TypAbs(
          tp,
          erase_kind_errors(~any_kind=true, Typ.bind_apart(ctx, tp), body),
        ),
      )
    | Arrow(t1, t2) => rewrap(Arrow(go(t1), go(t2)))
    | Prod(ts) => rewrap(Prod(List.map(~f=go, ts)))
    | List(t) => rewrap(List(go(t)))
    | TupLabel(l, t) => rewrap(TupLabel(l, go(t)))
    | Sum(variants) =>
      rewrap(Sum(ConstructorMap.map(Option.map(~f=go), variants)))
    | Poly(tp, body) =>
      rewrap(
        Poly(
          tp,
          erase_kind_errors(~any_kind=false, Typ.bind_apart(ctx, tp), body),
        ),
      )
    /* A recursive type's name has the kind of the type. A signature's type
       member `type L(a) = ... L(a) ...` is a `rec` of a type function by the
       time it is judged (Typ.desugar_sig). */
    | Rec(tp, body) =>
      rewrap(
        Rec(
          tp,
          erase_kind_errors(
            ~any_kind,
            Typ.bind_apart(~typ_kind=kind, ctx, tp),
            body,
          ),
        ),
      )
    | TypTuple(ts) => rewrap(TypTuple(List.map(~f=go, ts)))
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | ExplicitNonlabel
    | Var(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | ProofOf(_)
    | Sig(_) => ty
    }
  };
};
