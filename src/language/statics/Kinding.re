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
    let fn_kind = kind_of_typ(ctx, fn);
    let arg_kinds =
      switch (arg.term) {
      | TypTuple(ts) => List.map(~f=kind_of_typ(ctx), ts)
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | Label(_)
      | ExplicitNonlabel
      | Var(_)
      | Parens(_)
      | Projector(_)
      | ProdProjection(_)
      | List(_)
      | Arrow(_)
      | TupLabel(_)
      | ProdExtension(_)
      | Prod(_)
      | Sum(_)
      | Poly(_)
      | ProofOf(_)
      | Sig(_)
      | TypAbs(_)
      | TypParamAp(_)
      | Rec(_) => [kind_of_typ(ctx, arg)]
      };
    switch (TypKind.apply_all(fn_kind, arg_kinds)) {
    | Some(result) => result
    | None => type_
    };
  | Rec(param, body) =>
    let body_ctx = Typ.bind_apart(ctx, param);
    kind_of_typ(body_ctx, body);
  };
};

/* Whether the type application `fn(arg)` is well kinded: the callee is a
   type function (or of unknown kind, already marked as free) and takes as
   many arguments as given, of matching kinds. Unless [any_kind], it must
   also return a proper type. */
let well_kinded_ap =
    (~any_kind=false, ctx: Ctx.t, fn: Typ.t, arg: Typ.t): bool => {
  let arg_kinds =
    switch (arg.term) {
    | TypTuple(ts) => List.map(~f=kind_of_typ(ctx), ts)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | ExplicitNonlabel
    | Var(_)
    | Parens(_)
    | Projector(_)
    | ProdProjection(_)
    | List(_)
    | Arrow(_)
    | TupLabel(_)
    | ProdExtension(_)
    | Prod(_)
    | Sum(_)
    | Poly(_)
    | ProofOf(_)
    | Sig(_)
    | TypAbs(_)
    | TypParamAp(_)
    | Rec(_) => [kind_of_typ(ctx, arg)]
    };
  switch (kind_of_typ(ctx, fn)) {
  | TypKind.Unknown => true
  | TypKind.Type => false
  | TypKind.Arrow(expected, result) =>
    List.length(expected) == List.length(arg_kinds)
    && List.for_all2_exn(expected, arg_kinds, ~f=TypKind.consistent)
    && (any_kind || TypKind.consistent(result, TypKind.Type))
  };
};

/* [ty], a type that must be a proper type, with each ill-kinded part
   replaced by `?`: an unapplied type function (`let x : Option`), a type
   application with the wrong number or kind of arguments (`Either(Int)`),
   or one whose callee is not a type function (`Int(Bool)`). Those parts
   already carry a kind mark, so analyzing against `?` there keeps that
   mark from cascading into a mismatch on the annotated term. With
   [any_kind], [ty] is an alias definition, which may itself be a type
   function (`abs a -> …`, `Result(String)`). */
let rec erase_kind_errors = (~any_kind=false, ctx: Ctx.t, ty: Typ.t): Typ.t => {
  let go = erase_kind_errors(ctx);
  let unknown = (Unknown(Internal): Typ.term) |> Typ.temp;
  let rewrap = (term: Typ.term): Typ.t => {
    ...ty,
    term,
  };
  switch (kind_of_typ(ctx, ty)) {
  | TypKind.Arrow(_) when !any_kind => unknown
  | TypKind.Arrow(_)
  | TypKind.Type
  | TypKind.Unknown =>
    switch (ty.term) {
    | TypParamAp(fn, arg) when !well_kinded_ap(~any_kind, ctx, fn, arg) => unknown
    | TypParamAp(fn, {term: TypTuple(args), _} as arg) =>
      rewrap(
        TypParamAp(
          fn,
          {
            ...arg,
            term: TypTuple(List.map(~f=go, args)),
          },
        ),
      )
    | TypParamAp(fn, arg) => rewrap(TypParamAp(fn, go(arg)))
    | Parens(t) => rewrap(Parens(erase_kind_errors(~any_kind, ctx, t)))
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
      rewrap(Poly(tp, erase_kind_errors(Typ.bind_apart(ctx, tp), body)))
    | Rec(tp, body) =>
      rewrap(
        Rec(
          tp,
          erase_kind_errors(~any_kind, Typ.bind_apart(ctx, tp), body),
        ),
      )
    | TypTuple(ts) => rewrap(TypTuple(List.map(~f=go, ts)))
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | ExplicitNonlabel
    | Var(_)
    | Projector(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | ProofOf(_)
    | Sig(_) => ty
    }
  };
};
