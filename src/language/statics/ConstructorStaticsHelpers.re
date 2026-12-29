include StaticsBase;

let ctr_ana_typ = (ctx, ana, ctr) =>
  snd(MatchedTyp.constructor(ctx, ctr, ana));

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
  | Path(_)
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
      Typ.unfold_to_family(ctx, ~owner, out),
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
  | Path(_)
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
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => false
  };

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
    Typ.unfold_to_family(ctx, ~owner, ty)
    |> result_of_arrow_to_owner(ctx, ~owner, ~arrows);
  List.find_map(applications(result), ~f=({ name, args }) =>
    Option.exists(Typ.var_of(name), ~f=TyVar.equal(owner))
      ? Some(slots(args)) : None
  );
};

/* Normalization records each name with the arguments at that point
   in the expansion. For P(u) = Q([u]), P(Int) is called Q([Int]),
   even when Q ignores its argument. Compare the checked paths, not
   the bodies of the two type functions, which can be identical. */
let shared_arguments = (ctx, ty, other) => {
  let names = ty => Typ.names_of(Typ.normalize(ctx, ty));
  let given = names(other);
  List.concat_map(names(ty), ~f=({ IdTagged.IdTag.name, args }) =>
    if (!List.exists(args, ~f=Typ.is_open)) {
      [];
    } else {
      List.find_map(given, ~f=({ IdTagged.IdTag.name: other, args: actual }) =>
        if (Typ.fast_equal(name, other)) {
          switch (List.zip(slots(args), slots(actual))) {
          | Ok(pairs) => Some(pairs)
          | Unequal_lengths => None
          };
        } else {
          None;
        }
      )
      |> Option.value(~default=[]);
    }
  );
};

/* A matching result can supply an instance. Otherwise an expression
   keeps the schema until its arguments are inferred. A pattern projects
   the parameters from the scrutinee, even if it is still open. */
let instantiation_args_for = (~allow_poly, ctx, typ, binder, ana) => {
  let binders = TPat.binders_of(binder);
  let owner = Ctx.result_head_name_of(typ);
  let arrows = schema_arrows(typ);
  switch (
    Option.bind(owner, ~f=owner => args_of_owner(~arrows, ctx, ~owner, ana))
  ) {
  | Some(args)
      when
        List.length(args) == List.length(binders)
        && !(allow_poly && List.exists(args, ~f=Typ.is_open)) => args
  | _ when allow_poly => []
  | _ =>
    let result =
      arrows == 0 ? ana : snd(MatchedTyp.arrow_tolerant(ctx, ana));
    List.mapi(binders, ~f=(i, _) =>
      switch (owner) {
      | Some(owner) => Typ.part_of_unknown(Argument(owner, i), result)
      | None => Unknown(Internal) |> Typ.temp
      }
    );
  };
};

/* The constructors, each with its argument type, and the groups of
   parameters that quantify them. Every binder on the way is abstract in ctx,
   so a definition that leads back to itself ends at a variable. */
let constructors =
    (~own=?, ctx: Ctx.t, typ: Typ.t)
    : option((list(list(TPat.t)), Typ.sum_map)) => {
  let rec go = (~above=[], ctx: Ctx.t, ty: Typ.t) => {
    let ty = Typ.weak_head_normalize(~apply=false, ctx, ty);
    switch (Typ.term_of(ty)) {
    | Sum(ctrs) => Some((List.rev(above), ctrs))
    /* A disputed member keeps its variants under its parameters. */
    | Unknown(Hole(MultiHole([Typ({ term: Sum(ctrs), _ })])))
        when Option.is_none(own) =>
      Some((List.rev(above), ctrs))
    | TypAbs(params, body) =>
      let (ctx, params, body) = Typ.under_binder(ctx, params, body);
      let group = TPat.binders_of(params);
      go(~above=[group, ...above], ctx, body);
    | Rec(binder, body) =>
      let (ctx, binder, body) = Typ.under_binder(ctx, binder, body);
      go(~above, ctx, body)
      |> Option.map(~f=((groups, ctrs)) => {
           /* A family's own constructors refer to it by its name, which is
              in scope wherever they are. */
           let head = Option.value_map(own, ~default=typ, ~f=snd);
           let by_name =
             !List.is_empty(groups)
             && Option.exists(own, ~f=((id, _)) =>
                  Id.equal(id, TPat.rep_id(binder))
                );
           /* In T = rec R -> abs a -> rec S -> ... , R stands for T
              and S for T(a). Keep the arguments even when they occur
              only in recursive calls. */
           let self =
             List.is_empty(groups)
               ? ty : Ctx.result_type_for_params(head, List.rev(above));
           (
             groups,
             by_name
               ? ctrs
               : ConstructorMap.map_preserving(Typ.subst(self, binder), ctrs),
           );
         });
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Deferral
    | Var(_)
    | Parens(_)
    | Projector(_)
    | Path(_)
    | ProdProjection(_)
    | List(_)
    | Arrow(_)
    | ProdExtension(_)
    | Prod(_)
    | Poly(_)
    | ProofOf(_)
    | Sig(_)
    | TypeMember(_)
    | TypTuple(_)
    /* Not reached for Parens and Projector: normalizing has gone through
       them. */
    | TypParamAp(_) => None
    };
  };
  go(ctx, typ);
};

/* A type application does not introduce constructors in the context.
   It can still say which family declared one. Prefer its written name,
   M.T in M.T(Int). An alias may apply that family indirectly. */
let constructor_schema = (ctx, ~id, name, result) => {
  let at = head =>
    switch (constructors(ctx, head)) {
    | Some(([_, ..._] as groups, ctrs)) =>
      List.find_map(
        ctrs,
        ~f=
          fun
          | ConstructorMap.Variant(c, ann, payload)
              when
                Constructor.equal(c, name)
                && Option.for_all(id, ~f=id =>
                     Option.exists(List.hd(ann.ids), ~f=Id.equal(id))
                   ) =>
            Some(Ctx.constructor_schema(head, groups, payload))
          | ConstructorMap.Variant(_)
          | BadEntry(_) => None,
      )
    | Some(([], _))
    | None => None
    };
  let from = ({ IdTagged.IdTag.name: head, args }) =>
    Option.map(at(head), ~f=schema => (schema, slots(args)));
  /* Read the arguments at the same name that supplied the schema.
     An alias P(u) = M.T([u]) can change the arguments on the way. */
  let direct = Typ.weak_head_normalize(~apply=false, ctx, result);
  switch (List.find_map(applications(direct), ~f=from)) {
  | Some(_) as found => found
  | None =>
    switch (
      List.find_map(Typ.names_of(Typ.normalize(ctx, result)), ~f=from)
    ) {
    | Some(_) as found => found
    | None =>
      Typ.find_family(ctx, result, ~f=at)
      |> Option.map(~f=schema => (schema, []))
    }
  };
};

type resolved = {
  annotation: Typ.t,
  type_args: list(Typ.t),
  typ: Typ.t,
  marks: list(Mark.t),
};

/* The declaration and the type at this use come from the same expected
   sum. Use its declaration to choose a schema. An anonymous sum may
   supply a type with no declaration in scope, even when another sum
   declares the same name. */
let resolve =
    (
      ~allow_poly=true,
      ~explicit=false,
      ctx: Ctx.t,
      name: Constructor.t,
      ana: Typ.t,
      ty,
    )
    : resolved => {
  let at = (typ, marks) => {
    annotation: typ,
    type_args: [],
    typ,
    marks,
  };
  let free = () =>
    at(SynTy.unknown_internal(), [Mark.FreeConstructor(name)]);
  switch (ty) {
  /* Elaboration already recorded which constructor this was. */
  | Some(Some(typ)) => at(Typ.resolve_vars(ctx, typ), [])
  | Some(None) => free()
  | None =>
    let (decl, expected) = MatchedTyp.constructor(ctx, name, ana);
    let visible = () => Ctx.lookup_ctr(ctx, name);
    let entry =
      switch (decl) {
      | NotInAna => visible()
      | DeclaredInAna(Some(id)) =>
        List.find(Ctx.lookup_ctrs(ctx, name), ~f=(entry: Ctx.var_entry) =>
          Id.equal(entry.id, id)
        )
      | DeclaredInAna(None) => None
      };
    /* Both spellings start from the same declaration. The checked
       path M.T names a family whose constructors need not be in scope. */
    let family =
      switch (entry, decl, expected) {
      | (Some(entry), _, _) => Some((entry.typ, []))
      | (None, DeclaredInAna(id), Some(typ)) when allow_poly =>
        let result =
          switch (typ.term) {
          | Arrow(_, result) => result
          /* A nullary constructor already has the result type. */
          | _ => typ
          };
        constructor_schema(ctx, ~id, name, result);
      | _ => None
      };
    switch (family, expected) {
    | (None, None) => free()
    | (None, Some(typ)) =>
      /* A structural sum such as (+ None + Some(Int)) has no schema
         of its own. @<Int> still applies to the visible constructor. */
      switch (explicit ? visible() : None) {
      | Some(entry) when is_poly(entry.typ) => at(entry.typ, [])
      | Some(_)
      | None => at(typ, [])
      }
    | (Some((schema, _)), _) when explicit => at(schema, [])
    | (Some((schema, supplied)), _) =>
      let syn = Option.value(expected, ~default=schema);
      switch (schema.term) {
      /* A pattern already given its type by the scrutinee needs no
         instantiation. A bare polymorphic pattern gets unknown arguments. */
      | Poly(binder, body) when allow_poly || is_poly(syn) =>
        let binders = TPat.binders_of(binder);
        let type_args =
          !List.is_empty(supplied)
          && List.length(supplied) == List.length(binders)
          && !List.exists(supplied, ~f=Typ.is_open)
            ? supplied
            : instantiation_args_for(~allow_poly, ctx, schema, binder, ana);
        let typ =
          !List.is_empty(type_args)
          && List.length(type_args) == List.length(binders)
            ? Typ.subst_many(type_args, binders, body) : schema;
        {
          annotation: schema,
          type_args,
          typ,
          marks: [],
        };
      /* Only a quantified schema takes arguments. */
      | _ => at(syn, [])
      };
    };
  };
};

let declaration_if_unsaid = (~allow_poly, ctx, name, ana) =>
  switch (resolve(~allow_poly, ctx, name, ana, None)) {
  | { annotation, type_args: [_, ..._] as args, _ }
      when List.for_all(args, ~f=Typ.is_unknown) =>
    Some(annotation)
  | { type_args: _, _ } => None
  };

/* A module name can also be written like a constructor. Use the class
   resolved by statics before looking up a declaration for display. */
let typ_if_unsaid = (info: Info.t) =>
  switch (info) {
  | InfoExp({
      cls: Exp(Constructor),
      user_term: { term: Constructor(name, _), _ },
      ctx,
      syn_ty,
      _,
    }) =>
    /* A bare constructor has its schema. For an instance the arguments
       can come from the payload as well as from the expected result. */
    is_poly(syn_ty)
      ? Some(syn_ty)
      : declaration_if_unsaid(~allow_poly=true, ctx, name, syn_ty)
  | InfoPat({
      cls: Pat(Constructor),
      user_term: { term: Constructor(name, _), _ },
      ctx,
      ana,
      _,
    }) =>
    declaration_if_unsaid(~allow_poly=false, ctx, name, ana)
  /* Only a constructor can be used at unsaid type arguments. */
  | _ => None
  };

let exp_typ = (ctx, name, ana, ty) => {
  let { typ, marks, _ } = resolve(ctx, name, ana, ty);
  (typ, marks);
};

let pat_typ = (~is_ap_head, ctx, name, ana, ty) => {
  let { typ: syn, marks, _ } =
    resolve(~allow_poly=false, ctx, name, ana, ty);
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
