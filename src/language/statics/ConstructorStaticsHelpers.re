include StaticsBase;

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
    | TypeMember(_)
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
  | Some(None) => (SynTy.unknown_internal(), [Mark.FreeConstructor(name)])
  | None =>
    switch (ctr_ana_typ(ctx, ana, name)) {
    | Some(ty) => (ty, [])
    | None =>
      switch (lookup_ctr_for_ana(ctx, name, ana)) {
      | Some({ typ, _ }) => (typ, [])
      | None => (SynTy.unknown_internal(), [Mark.FreeConstructor(name)])
      }
    }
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
        | Some(Abstract | Called(_))
        | None => ty
        };
      }
    | TypParamAp(fn, arg) =>
      let fn' = step(fn);
      switch (Typ.beta(fn', arg)) {
      | Some(reduced) => step(reduced)
      | None => TypParamAp(fn', arg) |> Typ.temp
      };
    | ProdProjection(_) when Option.is_some(Typ.member_definition(ctx, ty)) =>
      step(Typ.path_definition(ctx, ty))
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
        | TypeMember(_)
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
    | TypeMember(_)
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
  | TypeMember(_)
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
  | TypeMember(_)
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
  | TypeMember(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
  };

/* The applications a type is written by, directly or as names kept
   when it was expanded. T(a, b) and T(a)(b) give the same slots. */
let applications = ty => {
  let (name, args) = Typ.head_and_args(ty);
  [
    {
      IdTagged.IdTag.name,
      args,
    },
    ...Typ.names_of(ty),
  ];
};
let slots = List.concat_map(~f=TypDeferral.slots);

/* What [ty], or its result after [arrows] arrows, has where [owner] has its
   parameters, if it is [owner] applied. The meet of two such types is written
   out, and says by its names that it is one. */
let args_of_owner =
    (~arrows=0, ctx: Ctx.t, ~owner: TyVar.t, ty: Typ.t): option(list(Typ.t)) => {
  let result =
    unfold_to_owner(ctx, ~owner, ty)
    |> result_of_arrow_to_owner(ctx, ~owner, ~arrows);
  List.find_map(applications(result), ~f=({ name, args }) =>
    Option.exists(Typ.var_of(name), ~f=TyVar.equal(owner))
      ? Some(slots(args)) : None
  );
};

/* A name can still say what its arguments were when its definition
   discards them, as in type Q(u) = + Q(Int). Either type can be the one
   written by an alias of the other's name, as in type P(u) = Q(u). */
let shared_arguments = (ctx, ty, other) =>
  applications(ty)
  @ applications(other)
  |> List.filter_map(~f=({ IdTagged.IdTag.name, _ }) => Typ.var_of(name))
  |> List.stable_dedup(~compare=TyVar.compare)
  |> List.concat_map(~f=owner =>
       switch (args_of_owner(ctx, ~owner, ty)) {
       | Some(args) when List.exists(args, ~f=Typ.is_open) =>
         switch (
           Option.map(args_of_owner(ctx, ~owner, other), ~f=List.zip(args))
         ) {
         | Some(Ok(pairs)) => pairs
         | Some(Unequal_lengths)
         | None => []
         }
       | Some(_)
       | None => []
       }
     );

/* Only a matching result type supplies an instance here. Otherwise
   expressions keep the schema for Inference.instantiate. */
let expected_instance = (ctx, name, ana) =>
  Util.OptUtil.Syntax.(
    let* entry = lookup_ctr_for_ana(ctx, name, ana);
    switch (entry.typ.term) {
    | Poly(binder, body) =>
      let args =
        Option.bind(Ctx.result_head_name_of(entry.typ), ~f=owner =>
          args_of_owner(~arrows=schema_arrows(entry.typ), ctx, ~owner, ana)
        );
      let binders = TPat.binders_of(binder);
      switch (args) {
      | Some(args) when List.length(args) == List.length(binders) =>
        Some((entry.typ, args, Typ.subst_many(args, binders, body)))
      | Some(_)
      | None => Some((entry.typ, [], entry.typ))
      };
    /* Monomorphic constructors need no instance. */
    | _ => None
    }
  );

let exp_instance = (ctx, name, ana, ty) => {
  let (syn, marks) = syn_marks_ctr(ctx, name, ana, ty);
  switch (Option.is_none(ty) ? expected_instance(ctx, name, ana) : None) {
  /* An open argument of the enclosing call is still a question. Let
     the payload answer first, as for any other nested application. */
  | Some((schema, args, _)) when List.exists(args, ~f=Typ.is_open) => (
      (schema, [], schema),
      marks,
    )
  | Some(instance) => (instance, marks)
  | None => ((syn, [], syn), marks)
  };
};

let exp_typ = (ctx, name, ana, ty) => {
  let ((_, _, typ), marks) = exp_instance(ctx, name, ana, ty);
  (typ, marks);
};

/* Patterns eliminate a sum. For an unknown scrutinee, project each
   parameter from it, so a use of the bound variable can learn its type
   in the same walk as the scrutinee. */
let pattern_schema = (ctx, name, ana) =>
  switch (expected_instance(ctx, name, ana)) {
  | Some((typ, [], _)) => Some(typ)
  | Some(_)
  | None => None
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
  let syn =
    switch (ty, syn.term) {
    | (None, Poly(_)) =>
      let result =
        is_ap_head ? snd(MatchedTyp.arrow_tolerant(ctx, ana)) : ana;
      let owner = Ctx.result_head_name_of(syn);
      snd(
        MatchedTyp.instantiate_polys(ctx, syn, ~args_of=(offset, binders) =>
          List.mapi(binders, ~f=(i, _) =>
            switch (owner) {
            | Some(owner) =>
              Typ.part_of_unknown(Argument(owner, offset + i), result)
            | None => Unknown(Internal) |> Typ.temp
            }
          )
        ),
      );
    /* Explicit instances and monomorphic patterns already have their type. */
    | _ => syn
    };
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
