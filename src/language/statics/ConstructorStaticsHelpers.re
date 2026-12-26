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
    | Splice(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Named(_)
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
      switch (Ctx.lookup_ctr(ctx, name)) {
      | Some({ typ, _ }) => (typ, [])
      | None => (
          free_constructor_syn_ty(name),
          [Mark.FreeConstructor(name)],
        )
      }
    }
  };

/* Whether [name] is one of the builtin type aliases (HTML, Attr, Cmd, Sub)
   and still names the builtin, which is bound at the builtin site: a
   binder keeps its written name, so the lookup goes by it. */
let builtin_alias_named = (ctx: Ctx.t, name: TyVar.t): bool =>
  List.exists(BuiltinsADT.type_aliases, ~f=((n, _)) =>
    String.equal(n, TyVar.written(name))
  )
  && Option.equal(
       Id.equal,
       Ctx.lookup_tvar_id(
         ctx,
         Option.value(Typ.lookup_written(ctx, name), ~default=name),
       ),
       Some(Id.invalid),
     );

/* Replace Rec("name", ...) with Var("name") for unshadowed builtin type
   aliases (HTML, Attr, Cmd, Sub). Builtin aliases use Var references in
   Ctx.add_ctrs so constructor type annotations stay compact. Compactness
   enables the Var-Var fast path in Typ.meet during post-eval statics —
   without it, statics on full HTML apps takes ~2s instead of ~4ms.
   Ascriptions.re resolves the Var lazily via weak_head_normalize. */
let rec compact_builtin_recs = (ctx: Ctx.t, ty: Typ.t): Typ.t => {
  let is_builtin_alias = (name: TyVar.t): bool =>
    builtin_alias_named(ctx, name);
  switch (Typ.term_of(ty)) {
  | Rec(tp, _) =>
    switch (TPat.tyvar_of_utpat(tp)) {
    | Some(name) when is_builtin_alias(name) => Var(name) |> Typ.temp
    | _ => ty
    }
  | Arrow(t1, t2) =>
    let t1' = compact_builtin_recs(ctx, t1);
    let t2' = compact_builtin_recs(ctx, t2);
    if (phys_equal(t1', t1) && phys_equal(t2', t2)) {
      ty;
    } else {
      Arrow(t1', t2') |> Typ.temp;
    };
  | List(t) =>
    let t' = compact_builtin_recs(ctx, t);
    if (phys_equal(t', t)) {
      ty;
    } else {
      List(t') |> Typ.temp;
    };
  | Prod(ts) =>
    let ts' = List.map(~f=compact_builtin_recs(ctx), ts);
    if (List.for_all2_exn(ts, ts', ~f=phys_equal)) {
      ty;
    } else {
      Prod(ts') |> Typ.temp;
    };
  | TupLabel(l, t) =>
    let t' = compact_builtin_recs(ctx, t);
    if (phys_equal(t', t)) {
      ty;
    } else {
      TupLabel(l, t') |> Typ.temp;
    };
  | Parens(t) =>
    let t' = compact_builtin_recs(ctx, t);
    if (phys_equal(t', t)) {
      ty;
    } else {
      Parens(t') |> Typ.temp;
    };
  | _ => ty
  };
};

/* Normalize a constructor's type annotation, but keep it compact when the
   constructor's return type is a builtin alias. If the type already has a
   compact builtin Var return, leave it alone. Otherwise compact any
   expanded builtin Rec types back to Var; if no compaction happened, fall
   back to plain normalize. */
let rec normalize_ctr_type = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  switch (Typ.term_of(ty)) {
  /* Nothing in a base type to keep compact: the common annotation, as in
     `fun x : Int -> ...`, normalized as plainly as it was before. */
  | Atom(_)
  | Unknown(_) => Typ.normalize(ctx, ty)
  | _ => normalize_compound_ctr_type(ctx, ty)
  }
and normalize_compound_ctr_type = (ctx: Ctx.t, ty: Typ.t): Typ.t => {
  let return_type_name =
    switch (Typ.term_of(ty)) {
    | Var(name) => Some(name)
    | Arrow(_, { term: Var(name), _ }) => Some(name)
    | _ => None
    };
  /* A path into a builtin module, `Html.T`, is compact in the same way a
     builtin alias is: the module is a builtin variable (id Id.invalid). */
  let is_builtin_path = (t: Typ.t) =>
    switch (Typ.term_of(t)) {
    | ProdProjection({ term: Var(m), _ }, { term: Label(_), _ }) =>
      TyVar.as_written(m)
      |> Option.bind(~f=Ctx.lookup_var(ctx))
      |> Option.map(~f=(v: Ctx.var_entry) => Id.equal(v.id, Id.invalid))
      |> Option.value(~default=false)
    | _ => false
    };
  let returns_builtin_path =
    switch (Typ.term_of(ty)) {
    | Arrow(_, ret) => is_builtin_path(ret)
    | _ => is_builtin_path(ty)
    };
  /* A livelit command type, ViewCmd(t) or UpdateCmd(t), is builtin in the
     same way: a Rec whose binder ($ViewCmd, $UpdateCmd) no user can write.
     Normalizing it expands the Html.T and Attr.T paths inside every arm,
     so Pure(...) against a ViewCmd synthesized a type ~90x the size of
     the compact one -- 6 MB printed -- and every check met the two.
     Measured: most of the statics time on the livelit slides. */
  let returns_builtin_cmd =
    switch (Typ.term_of(ty)) {
    | Arrow(_, ret) => Option.is_some(BuiltinsADT.monad_of_typ(ret))
    | _ => Option.is_some(BuiltinsADT.monad_of_typ(ty))
    };
  switch (return_type_name) {
  | _ when returns_builtin_path || returns_builtin_cmd => ty
  | Some(name) when builtin_alias_named(ctx, name) => ty
  | _ =>
    let compacted = compact_builtin_recs(ctx, ty);
    if (!phys_equal(compacted, ty)) {
      compacted;
    } else {
      Typ.normalize(ctx, ty);
    };
  };
};
