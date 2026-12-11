include StaticsBase;

let free_constructor_syn_ty = (name: Constructor.t): Typ.t =>
  Sum([
    ConstructorMap.Variant(
      name,
      ConstructorMap.mk_variant_ann(~ids=[Id.invalid], ()),
      None,
    ),
    ConstructorMap.BadEntry(SynTy.unknown_internal()),
  ])
  |> Typ.temp;

let syn_marks_match =
    (ctx: Ctx.t, tys: list(Typ.t), ids: list(Id.t)): (Typ.t, list(Mark.t)) =>
  switch (Typ.meet_all(~empty=Unknown(Internal) |> Typ.fresh, ctx, tys)) {
  | None => (
      SynTy.meet_of(Id, SynTy.unknown_internal()),
      [Mark.NoMeet(Id, Typ.add_source(ids, tys))],
    )
  | Some(ty) => (ty, [])
  };

let ctr_ana_typ =
    (ctx: Ctx.t, ty_ana: Typ.t, ctr: Constructor.t): option(Typ.t) => {
  Util.OptUtil.Syntax.(
    /* Normalize the head so an alias for an arrow (or a parenthesized
       arrow) is recognized as one. */
    switch (Typ.term_of(Typ.weak_head_normalize(ctx, ty_ana))) {
    | Arrow(_, ty_out) =>
      let* ctrs = Typ.get_sum_constructors(ctx, ty_out);
      let* ty_entry = ConstructorMap.get_entry(ctr, ctrs);
      switch (ty_entry) {
      | None => None
      | Some(ty_in) => Some(Arrow(ty_in, ty_out) |> Typ.temp)
      };
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Sum(_)
    | Prod(_)
    | ExplicitNonlabel
    | Label(_)
    | TupLabel(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Sig(_) =>
      let* ctrs = Typ.get_sum_constructors(ctx, ty_ana);
      let+ ty_entry = ConstructorMap.get_entry(ctr, ctrs);
      switch (ty_entry) {
      | None => ty_ana
      | Some(ty_in) => Arrow(ty_in, ty_ana) |> Typ.temp
      };
    }
  );
};

type ana_ctr_decl =
  | NotInAna
  | DeclaredInAna(option(Id.t));

/* Whether the sum that the expected type [ana] (or its result, for
   `C(arg)`) denotes declares a constructor named [name], and if so,
   that variant's declaration id (when valid). */
let ana_ctr_decl = (ctx: Ctx.t, name: Constructor.t, ana: Typ.t): ana_ctr_decl => {
  let rec result = (ty: Typ.t): Typ.t => {
    let ty = Typ.weak_head_normalize(ctx, ty);
    switch (Typ.term_of(ty)) {
    | Arrow(_, out) => result(out)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Sum(_)
    | Prod(_)
    | ExplicitNonlabel
    | Label(_)
    | TupLabel(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Sig(_) => ty
    };
  };
  switch (Typ.get_sum_constructors(ctx, result(ana))) {
  | None => NotInAna
  | Some(ctrs) =>
    switch (
      List.find_map(ctrs, ~f=(v: ConstructorMap.variant(Typ.t)) =>
        switch (v) {
        | Variant(ctr, {ids, _}, _) when String.equal(ctr, name) =>
          switch (ids) {
          | [id, ..._] when !Id.equal(id, Id.invalid) => Some(Some(id))
          | []
          | [_, ..._] => Some(None)
          }
        | Variant(_)
        | BadEntry(_) => None
        }
      )
    ) {
    | None => NotInAna
    | Some(id_opt) => DeclaredInAna(id_opt)
    }
  };
};

/* The constructor entry named [name] that the expected type [ana]
   selects. When [ana] denotes a sum that declares [name], return only
   the ctx entry matching that declaration's id — returning [None] if
   [ana] declares its own [name] not in [ctx] (e.g. an anonymous sum or
   module type reusing a prelude constructor name). When [ana] does not
   declare [name], fall back to the innermost entry in [ctx]. */
let lookup_ctr_for_ana =
    (ctx: Ctx.t, name: Constructor.t, ana: Typ.t): option(Ctx.var_entry) =>
  switch (Ctx.lookup_ctrs(ctx, name)) {
  | [] => None
  | [innermost, ..._] as entries =>
    switch (ana_ctr_decl(ctx, name, ana)) {
    | NotInAna => Some(innermost)
    | DeclaredInAna(Some(id)) =>
      List.find(entries, ~f=(entry: Ctx.var_entry) => Id.equal(entry.id, id))
    | DeclaredInAna(None) => None
    }
  };

let syn_marks_ctr =
    (ctx: Ctx.t, name: Constructor.t, ana: Typ.t, ty: option(option(Typ.t)))
    : (Typ.t, list(Mark.t)) =>
  switch (ty) {
  | Some(Some(ty)) => (ty, [])
  | Some(None) => (
      free_constructor_syn_ty(name),
      [Mark.FreeConstructor(name)],
    )
  | None =>
    switch (ctr_ana_typ(ctx, ana, name)) {
    | Some(ty) => (ty, [])
    | None =>
      switch (lookup_ctr_for_ana(ctx, name, ana)) {
      | Some({typ, _}) => (typ, [])
      | None => (
          free_constructor_syn_ty(name),
          [Mark.FreeConstructor(name)],
        )
      }
    }
  };

/* Head and left-to-right type-application spine of a `TypParamAp` chain.
   The multi-arg form `TypParamAp(T, TypTuple([a, b]))` flattens to
   `[a, b]`; a curried chain `TypParamAp(TypParamAp(T, a), b)` flattens
   to the same. Looks through `Parens`/`Projector` wrappers on callees. */
let typ_param_ap_head_and_spine = (ty: Typ.t): (Typ.t, list(Typ.t)) => {
  let rec go = (ty: Typ.t, acc) =>
    switch (ty.term) {
    | Parens(inner)
    | Projector(_, inner) => go(inner, acc)
    | TypParamAp(fn, {term: TypTuple(args), _}) => go(fn, args @ acc)
    | TypParamAp(fn, arg) => go(fn, [arg, ...acc])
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
    | Sig(_) => (ty, acc)
    };
  go(ty, []);
};

/* Type-parameter arity of a constructor's schema. A multi-parameter
   alias has a single `Poly(TPat.Tuple([…]), …)` binder; arity is the
   length of that tuple. */
let schema_arity = (ty: Typ.t): int => {
  let rec go = (ty: Typ.t, n) =>
    switch (ty.term) {
    | Poly(b, body) =>
      let arity = List.length(TPat.binders_of(b));
      go(body, n + arity);
    | _ => n
    };
  go(ty, 0);
};

/* Build a `TypAp` around `ctor` that supplies `args` as a single
   tuple-argument bundle (`TypAp(ctor, arg)` for one arg, else
   `TypAp(ctor, TypTuple(args))`). The outer node uses `rewrap` so it
   preserves the source constructor's id for probes (opening the probe span
   before specialization and closing with the specialized `Constructor`).
   Callers inserting an implicit instantiation give the inner `ctor` an
   implicit id so `ImplicitQuantification.is_implicit_typap` recognizes it. */
let wrap_typ_param_aps =
    (~rewrap: Exp.term => Exp.t=Exp.fresh, ctor: Exp.t, args: list(Typ.t))
    : Exp.t =>
  switch (args) {
  | [] => ctor
  | [arg] => TypAp(ctor, arg) |> rewrap
  | _ => TypAp(ctor, TypTuple(args) |> Typ.temp) |> rewrap
  };

/* Weak-head reduce [ty] until its head is [Var(owner)] (or a
   `TypParamAp` spine whose head is [Var(owner)]) or no further
   non-owner alias/projection/beta step applies. Unlike
   `Typ.weak_head_normalize`, this never expands `Var(owner)` itself,
   so `Option(MyFn)` stays `Option(MyFn)` (preserving `[MyFn]`), while
   wrapper, reordering, partial, and module aliases (`Flip(Int, Bool)`,
   `Id(Option(Int))`, `Box(Bool)`, `StringResult(MyFn)`,
   `IntEither(MyFn)`, `M.Opt(Int)`) reduce to the owning alias's spine
   with its true arguments. */
let rec unfold_to_owner =
        (~rec_counter=0, ctx: Ctx.t, ~owner: TyVar.t, ty: Typ.t): Typ.t =>
  if (rec_counter > 1000) {
    ty;
  } else {
    switch (ty.term) {
    | Parens(inner)
    | Projector(_, inner) =>
      unfold_to_owner(~rec_counter=rec_counter + 1, ctx, ~owner, inner)
    | TupLabel({term: ExplicitNonlabel, _}, inner) =>
      unfold_to_owner(~rec_counter=rec_counter + 1, ctx, ~owner, inner)
    | Var(name) =>
      if (TyVar.equal(name, owner)) {
        ty;
      } else {
        switch (Ctx.lookup_tvar(ctx, name)) {
        | Some(Singleton(aliased)) =>
          unfold_to_owner(~rec_counter=rec_counter + 1, ctx, ~owner, aliased)
        | Some(Abstract)
        | None => ty
        };
      }
    | TypParamAp(fn, arg) =>
      let fn' =
        unfold_to_owner(~rec_counter=rec_counter + 1, ctx, ~owner, fn);
      switch (Typ.beta(fn', arg)) {
      | Some(reduced) =>
        unfold_to_owner(~rec_counter=rec_counter + 1, ctx, ~owner, reduced)
      | None => TypParamAp(fn', arg) |> Typ.temp
      };
    | ProdProjection(base, label) =>
      let base' =
        unfold_to_owner(~rec_counter=rec_counter + 1, ctx, ~owner, base);
      let projected =
        switch (base'.term) {
        | Prod(tys) =>
          switch (label.term) {
          | Label(l) => Typ.project_type(tys, l)
          | Atom(_)
          | Unknown(_)
          | DrvQuoteTy(_)
          | Var(_)
          | List(_)
          | Arrow(_)
          | TypAbs(_)
          | TypParamAp(_)
          | TypTuple(_)
          | Sum(_)
          | Prod(_)
          | ExplicitNonlabel
          | TupLabel(_)
          | Parens(_)
          | Projector(_)
          | Rec(_)
          | Poly(_)
          | ProofOf(_)
          | ProdProjection(_)
          | ProdExtension(_)
          | Sig(_) => None
          }
        | Atom(_)
        | Unknown(_)
        | DrvQuoteTy(_)
        | Var(_)
        | List(_)
        | Arrow(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | Sum(_)
        | ExplicitNonlabel
        | Label(_)
        | TupLabel(_)
        | Parens(_)
        | Projector(_)
        | Rec(_)
        | Poly(_)
        | ProofOf(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_) => None
        };
      switch (projected) {
      | Some(projected) =>
        unfold_to_owner(~rec_counter=rec_counter + 1, ctx, ~owner, projected)
      | None => ty
      };
    | Atom(_)
    | Unknown(_)
    | DrvQuoteTy(_)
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
    | ProdExtension(_)
    | Sig(_) => ty
    };
  };

let rec result_of_arrow_to_owner =
        (ctx: Ctx.t, ~owner: TyVar.t, ty: Typ.t): Typ.t => {
  let ty = unfold_to_owner(ctx, ~owner, ty);
  switch (ty.term) {
  | Arrow(_, out) => result_of_arrow_to_owner(ctx, ~owner, out)
  | Atom(_)
  | Unknown(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sum(_)
  | Prod(_)
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => ty
  };
};

let is_poly = (ty: Typ.t): bool =>
  switch (ty.term) {
  | Poly(_, _) => true
  | Atom(_)
  | Unknown(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Sum(_)
  | Prod(_)
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
  };

/* Instantiation args for a polymorphic constructor whose schema arity
   is `n` and whose result-type's surface form names an owning alias.
   Returns `[]` for monomorphic constructors and for the `Poly(_, _)`
   analysis case (the surrounding `Statics.TypAp` will instantiate
   explicitly). When the analysis target reduces to the owning alias's
   `TypParamAp` spine with matching arity, returns those arguments;
   otherwise falls back to `Unknown(Internal)` for each argument without
   stealing arguments from unrelated expected types. */
let instantiation_args_for =
    (ctx: Ctx.t, name: Constructor.t, ana: Typ.t): list(Typ.t) =>
  switch (lookup_ctr_for_ana(ctx, name, ana)) {
  | Some({typ, _}) when schema_arity(typ) > 0 =>
    let arity = schema_arity(typ);
    let fallback = () =>
      List.init(arity, ~f=_ => Unknown(Internal) |> Typ.temp);
    switch (Ctx.result_head_name_of(typ)) {
    | None => is_poly(Typ.strip_wrappers(ana)) ? [] : fallback()
    | Some(owner) =>
      let ana_head = unfold_to_owner(ctx, ~owner, ana);
      if (is_poly(ana_head)) {
        [];
      } else {
        let target = result_of_arrow_to_owner(ctx, ~owner, ana_head);
        let (head, args) = typ_param_ap_head_and_spine(target);
        switch (Typ.var_of(head)) {
        | Some(head_name)
            when TyVar.equal(head_name, owner) && List.length(args) == arity => args
        | Some(_)
        | None => fallback()
        };
      };
    };
  | Some(_)
  | None => []
  };
