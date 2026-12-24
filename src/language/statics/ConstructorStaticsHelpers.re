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
      let+ ty_in = ty_entry;
      Arrow(ty_in, ty_out) |> Typ.temp;
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Sum(_)
    | Prod(_)
    | Deferral
    | Label(_)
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
    switch (MatchedTyp.ana_ctr_decl(ctx, name, ana)) {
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
  /* The type elaboration recorded, its names read where the constructor now
     stands, as an ascription's are. */
  | Some(Some(ty)) => (Typ.resolve_vars(ctx, ty), [])
  | Some(None) => (
      free_constructor_syn_ty(name),
      [Mark.FreeConstructor(name)],
    )
  | None =>
    switch (ctr_ana_typ(ctx, ana, name)) {
    | Some(ty) => (ty, [])
    | None =>
      switch (lookup_ctr_for_ana(ctx, name, ana)) {
      | Some({ typ, _ }) => (typ, [])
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
    | TypParamAp(fn, { term: TypTuple(args), _ }) => go(fn, args @ acc)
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
    | Deferral
    | Label(_)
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
    /* Only a `Poly` quantifies, so the count ends at any other type. */
    | _ => n
    };
  go(ty, 0);
};

/* Build a `TypAp` around `ctor` that supplies `args` as a single
   tuple-argument bundle (`TypAp(ctor, arg)` for one arg, else
   `TypAp(ctor, TypTuple(args))`). The outer node uses `rewrap` so it
   preserves the source constructor's id for probes. */
let wrap_typ_param_aps =
    (~rewrap: Exp.term => Exp.t=Exp.fresh, ctor: Exp.t, args: list(Typ.t))
    : Exp.t =>
  switch (args) {
  | [] => ctor
  | [arg] => TypAp(ctor, arg) |> rewrap
  | [_, _, ..._] => TypAp(ctor, TypTuple(args) |> Typ.temp) |> rewrap
  };

/* Weak-head reduce [ty] until its head is [Var(owner)] (or a
   `TypParamAp` spine whose head is [Var(owner)]) or no further
   non-owner alias/projection/beta/unrolling step applies. Unlike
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
    let step = unfold_to_owner(~rec_counter=rec_counter + 1, ctx, ~owner);
    switch (ty.term) {
    | Parens(inner)
    | Projector(_, inner) => step(inner)
    | Var(name) =>
      if (TyVar.equal(name, owner)) {
        ty;
      } else {
        switch (Ctx.lookup_tvar(ctx, name)) {
        | Some(Singleton(aliased)) => step(aliased)
        | Some(Abstract)
        | None => ty
        };
      }
    | TypParamAp(fn, arg) =>
      let fn' = step(fn);
      switch (Typ.beta(fn', arg)) {
      | Some(reduced) => step(reduced)
      | None => TypParamAp(fn', arg) |> Typ.temp
      };
    | ProdProjection(base, label) =>
      let base' = step(base);
      let projected =
        switch (base'.term) {
        | Prod(tys) =>
          switch (label.term) {
          | Label(l) => Typ.project_type(tys, l)
          | ExplicitNonlabel
          | EmptyHole
          | Invalid(_)
          | MultiHole(_) => None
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
        | Deferral
        | Label(_)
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
      | Some(projected) => step(projected)
      | None => ty
      };
    /* The owner's own recursive type is the owner: an expected type comes
       with the owner's name expanded when it is a payload of the unrolled
       type, or names the owner's type otherwise, as `Tree` does where the
       owner is `T`, for `type T = Tree`. Any other unrolls to its
       definition, which may be the owner's spine: `type T = Either(T, Int)`
       unrolls to `Either(T, Int)`, and the family in
       `type T = Either(T(Int), _)` to `abs d -> Either(T(Int), d)`, so
       `T(Bool)` reduces to `Either(T(Int), Bool)`. A self-loop has no
       unrolling. */
    | Rec(_) =>
      let owner = Var(owner) |> Typ.temp;
      if (Typ.equal_up_to_aliases(ctx, ty, owner)) {
        owner;
      } else {
        switch (Typ.unroll(ctx, ty)) {
        | Some(unrolled) => step(unrolled)
        | None => ty
        };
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
    | Deferral
    | Label(_)
    | Poly(_)
    | ProofOf(_)
    | Sig(_) => ty
    | ProdExtension(_, _) => Typ.weak_head_normalize(ctx, ty)
    };
  };

/* The number of arrows in a constructor's schema: none for a nullary
   constructor, one for a constructor with a payload. */
let rec schema_arrows = (ty: Typ.t): int =>
  switch (ty.term) {
  | Poly(_, body) => schema_arrows(body)
  | Arrow(_, out) => 1 + schema_arrows(out)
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
  | Deferral
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => 0
  };

/* The result of the arrow [ty] after at most [arrows] arrows. [ty] is
   already unfolded toward [owner], as is the result. The bound matters
   for a recursive arrow, `type T(a) = Int -> T((a, a))`, which has a
   result for every unrolling, each larger than the last. */
let rec result_of_arrow_to_owner =
        (ctx: Ctx.t, ~owner: TyVar.t, ~arrows: int, ty: Typ.t): Typ.t =>
  switch (ty.term) {
  | Arrow(_, out) when arrows > 0 =>
    result_of_arrow_to_owner(
      ctx,
      ~owner,
      ~arrows=arrows - 1,
      unfold_to_owner(ctx, ~owner, out),
    )
  | Arrow(_)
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
  | Deferral
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => ty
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
  | Deferral
  | Label(_)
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
    (~allow_poly=true, ctx: Ctx.t, name: Constructor.t, ana: Typ.t)
    : list(Typ.t) =>
  switch (lookup_ctr_for_ana(ctx, name, ana)) {
  | Some({ typ, _ }) when schema_arity(typ) > 0 =>
    let arity = schema_arity(typ);
    let fallback = () =>
      List.init(arity, ~f=_ => Unknown(Internal) |> Typ.temp);
    switch (Ctx.result_head_name_of(typ)) {
    | None =>
      allow_poly && is_poly(Typ.strip_wrappers(ana)) ? [] : fallback()
    | Some(owner) =>
      let ana_head = unfold_to_owner(ctx, ~owner, ana);
      if (allow_poly && is_poly(ana_head)) {
        [];
      } else {
        let target =
          result_of_arrow_to_owner(
            ctx,
            ~owner,
            ~arrows=schema_arrows(typ),
            ana_head,
          );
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

/* The schema of constructor [name] at [ana]'s type arguments, or [syn] when
   it takes none there. */
let at_type_args =
    (~allow_poly, ctx: Ctx.t, name: Constructor.t, ana: Typ.t, ~syn: Typ.t)
    : Typ.t =>
  switch (
    lookup_ctr_for_ana(ctx, name, ana),
    instantiation_args_for(~allow_poly, ctx, name, ana),
  ) {
  | (Some({ typ: { term: Poly(binder, body), _ }, _ }), [_, ..._] as args) =>
    let binders = TPat.binders_of(binder);
    List.length(args) == List.length(binders)
      ? Typ.subst_many(args, binders, body) : syn;
  /* Without a quantified schema and arguments for it, there is nothing to
     instantiate. */
  | (Some(_) | None, _) => syn
  };

let exp_typ =
    (ctx: Ctx.t, name: Constructor.t, ana: Typ.t, ty: option(option(Typ.t)))
    : (Typ.t, list(Mark.t)) => {
  let (syn, marks) = syn_marks_ctr(ctx, name, ana, ty);
  (
    Option.is_none(ty)
      ? at_type_args(~allow_poly=true, ctx, name, ana, ~syn) : syn,
    marks,
  );
};

let pat_typ =
    (
      ~is_ap_head: bool,
      ctx: Ctx.t,
      name: Constructor.t,
      ana: Typ.t,
      ty: option(option(Typ.t)),
    )
    : (Typ.t, list(Mark.t)) => {
  let (syn, marks) = syn_marks_ctr(ctx, name, ana, ty);
  /* When the expected type says nothing about a polymorphic constructor's
     type arguments (`case o | Some(n) => …` with `o` unannotated), it is
     used at unknown ones, as in expressions, rather than as its `poly`
     schema. */
  let syn =
    Option.is_none(ty) && is_poly(syn)
      ? at_type_args(~allow_poly=false, ctx, name, ana, ~syn) : syn;
  /* Only the head of a constructor application pattern may have an arrow
     type: a bare constructor pattern matches a value of the sum type, so a
     constructor that takes an argument needs one here, even when the
     scrutinee is itself a function (issue 1547). */
  let missing_arg =
    !is_ap_head
    && List.is_empty(marks)
    && Typ.is_arrow(Typ.weak_head_normalize(ctx, syn));
  (syn, missing_arg ? [Mark.CtrPatMissingArg(name)] : marks);
};

/* The constructor that `e` is, or is applied to an argument or to some of
   them, if `e` leaves its type and its type arguments out. */
type written_constructor =
  | Bare(Constructor.t)
  | Applied(Constructor.t)
  | Deferred(Constructor.t);

let written_constructor = (e: Exp.t): option(written_constructor) => {
  let unannotated = (e: Exp.t) =>
    switch (Exp.strip_wrappers(e).term) {
    | Constructor(name, None) => Some(name)
    /* anything else is no constructor, or says its type */
    | _ => None
    };
  switch (e.term) {
  | Ap(_, fn, _) => unannotated(fn) |> Option.map(~f=name => Applied(name))
  | DeferredAp(fn, _) =>
    unannotated(fn) |> Option.map(~f=name => Deferred(name))
  /* itself, or neither */
  | _ => unannotated(e) |> Option.map(~f=name => Bare(name))
  };
};

let written_constructor_name =
  fun
  | Bare(name)
  | Applied(name)
  | Deferred(name) => name;

type openness =
  | Settled
  | OpenConstructor
  | OpenWithin;

let openness = (ctx: Ctx.t, e: Exp.t): openness => {
  let rec go = (~local_type, e: Exp.t): openness => {
    let is_open = (~local_type=local_type, part) =>
      switch (go(~local_type, part)) {
      | Settled => false
      | OpenConstructor
      | OpenWithin => true
      };
    let within = (~local_type=local_type, parts) =>
      List.exists(parts, ~f=is_open(~local_type)) ? OpenWithin : Settled;
    switch (e.term) {
    | Constructor(_)
    | Ap(_)
    | DeferredAp(_) =>
      switch (written_constructor(e)) {
      | Some(written) =>
        let name = written_constructor_name(written);
        /* A type declared inside the expression may bind a polymorphic
           constructor of this name, shadowing an outer monomorphic
           constructor or variable. */
        if (local_type) {
          OpenConstructor;
        } else {
          switch (Ctx.newest_var_or_ctr(ctx, name)) {
          | Some(`Ctr(_)) =>
            /* An expected type can select an outer polymorphic constructor
               even when a later monomorphic sum reuses the name. */
            List.exists(Ctx.lookup_ctrs(ctx, name), ~f=({ typ, _ }) =>
              is_poly(typ)
            )
              ? OpenConstructor : Settled
          | Some(`Var(_))
          | None => Settled
          };
        };
      | None => Settled
      }
    | Parens(e)
    | Projector(_, e) => go(~local_type, e)
    | Tuple(entries) => within(List.map(entries, ~f=TupleEntry.value))
    | ListLit(es) => within(es)
    | Cons(e1, e2)
    | ListConcat(e1, e2) => within([e1, e2])
    | Fun(_, body, _, _)
    | TypFun(_, body, _)
    | FixF(_, body, _) => within([body])
    | TyAlias(_, _, body) => within(~local_type=true, [body])
    | If(_)
    | Match(_)
    | Let(_)
    | Theorem(_)
    | Use(_)
    | Seq(_)
    | Filter(_)
    | ModuleExp(_) => within(LabeledTupleStaticsHelpers.value_positions(e))
    /* Their types do not depend on what is expected of them, or are not known. */
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | LabelLit(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | ProofObject(_)
    | Forall(_)
    | TypAp(_)
    | Test(_)
    | HintedTest(_)
    | Closure(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | TupleExtension(_)
    | Asc(_)
    | Module(_) => Settled
    };
  };
  go(~local_type=false, e);
};

/* Whether [ty] itself (without stripping arrows) denotes a sum declaring
   [name] at declaration [id]. */
let has_sum_decl =
    (ctx: Ctx.t, name: Constructor.t, id: Id.t, ty: Typ.t): bool =>
  switch (Typ.get_sum_constructors(ctx, ty)) {
  | None => false
  | Some(ctrs) =>
    switch (
      List.find_map(ctrs, ~f=(v: ConstructorMap.variant(Typ.t)) =>
        switch (v) {
        | Variant(ctr, { ids: [id', ..._], _ }, _)
            when String.equal(ctr, name) && !Id.equal(id', Id.invalid) =>
          Some(id')
        | Variant(_)
        | BadEntry(_) => None
        }
      )
    ) {
    | Some(id') => Id.equal(id, id')
    | None => false
    }
  };

let ana_beside = (ctx: Ctx.t, e: Exp.t, ana: Typ.t, ~beside: Typ.t): Typ.t =>
  switch (written_constructor(e)) {
  | None => ana
  | Some(written) =>
    let name = written_constructor_name(written);
    switch (
      Ctx.newest_var_or_ctr(ctx, name),
      lookup_ctr_for_ana(ctx, name, ana),
    ) {
    | (Some(`Ctr(_)), Some({ id, typ, _ })) when is_poly(typ) =>
      /* Only take type arguments when [beside] has the same arrow shape as [e]:
         the sum itself for a value (`N`, `S(arg)`), or a single arrow to that
         sum for a constructor still expecting its argument (`S`, `S(_, _)`). */
      let says =
        switch (written, schema_arrows(typ)) {
        | (Bare(_), 0)
        | (Applied(_), 1) =>
          has_sum_decl(ctx, name, id, beside) ? Some(beside) : None
        | (Bare(_) | Deferred(_), 1) =>
          switch (MatchedTyp.arrow(ctx, beside)) {
          | Some((_, out)) when has_sum_decl(ctx, name, id, out) =>
            Some(Arrow(Unknown(Internal) |> Typ.temp, out) |> Typ.temp)
          | Some(_)
          | None => None
          }
        /* Ill-typed applications of nullary constructors, or any other arity */
        | (Applied(_) | Deferred(_), 0)
        | (Bare(_) | Applied(_) | Deferred(_), _) => None
        };
      switch (says) {
      | Some(says) => Typ.meet(ctx, ana, says) |> Option.value(~default=ana)
      | None => ana
      };
    /* Another constructor of that name, one without type arguments, or nothing
       said of them */
    | (Some(`Ctr(_) | `Var(_)) | None, _) => ana
    };
  };
