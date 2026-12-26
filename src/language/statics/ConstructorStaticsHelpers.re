include StaticsBase;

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
    (~pattern=false, ctx: Ctx.t, ty_ana: Typ.t, ctr: Constructor.t)
    : option(Typ.t) => {
  Util.OptUtil.Syntax.(
    /* Normalize the head so an alias for an arrow (or a parenthesized
       arrow) is recognized as one. */
    switch (Typ.term_of(Typ.weak_head_normalize(ctx, ty_ana))) {
    | Arrow(_, ty_out) =>
      let* ctrs = Typ.get_sum_constructors(~pattern, ctx, ty_out);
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
    | Path(_)
    | TypeMember(_)
    | Sig(_) =>
      let* ctrs = Typ.get_sum_constructors(~pattern, ctx, ty_ana);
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
    (
      ~pattern=false,
      ctx: Ctx.t,
      name: Constructor.t,
      ana: Typ.t,
      ty: option(option(Typ.t)),
    )
    : (Typ.t, list(Mark.t)) =>
  switch (ty) {
  /* The type elaboration recorded, its names read where the constructor now
     stands, as an ascription's are. */
  | Some(Some(ty)) => (Typ.resolve_vars(ctx, ty), [])
  | Some(None) => (SynTy.unknown_internal(), [Mark.FreeConstructor(name)])
  | None =>
    switch (ctr_ana_typ(~pattern, ctx, ana, name)) {
    | Some(ty) => (ty, [])
    | None =>
      switch (lookup_ctr_for_ana(ctx, name, ana)) {
      | Some({ typ, _ }) => (typ, [])
      | None => (SynTy.unknown_internal(), [Mark.FreeConstructor(name)])
      }
    }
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
        | Path(_)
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
    | Path(_)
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
  | Path(_)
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
  | Path(_)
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
  | Path(_)
  | TypeMember(_)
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
        let (head, args) = Typ.head_and_args(target);
        /* `T(a, b)` and `T(a)(b)` give the same. */
        let args = List.concat_map(args, ~f=TypDeferral.slots);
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

let exp_typ_of_syn =
    (
      ctx: Ctx.t,
      name: Constructor.t,
      ana: Typ.t,
      ty: option(option(Typ.t)),
      ~syn: Typ.t,
    )
    : Typ.t =>
  Option.is_none(ty)
    ? at_type_args(~allow_poly=true, ctx, name, ana, ~syn) : syn;

let typ_if_unsaid =
    (ctx: Ctx.t, name: Constructor.t, ana: Typ.t): option(Typ.t) =>
  switch (
    lookup_ctr_for_ana(ctx, name, ana),
    instantiation_args_for(ctx, name, ana),
  ) {
  | (Some({ typ, _ }), [_, ..._] as args)
      when List.for_all(args, ~f=Typ.is_unknown) =>
    Some(typ)
  | (Some(_) | None, _) => None
  };

let exp_typ =
    (ctx: Ctx.t, name: Constructor.t, ana: Typ.t, ty: option(option(Typ.t)))
    : (Typ.t, list(Mark.t)) => {
  let (syn, marks) = syn_marks_ctr(ctx, name, ana, ty);
  (exp_typ_of_syn(ctx, name, ana, ty, ~syn), marks);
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
  let (syn, marks) = syn_marks_ctr(~pattern=true, ctx, name, ana, ty);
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

/* A suggestion must be usable without first making a value of the type.
   Inspect the closed signature so sibling references identify this member
   even under a parameter binder or inside another signature. */
let maker = (members, name) => {
  let refers = (r: Grammar.member_ref) =>
    switch (r.root, r.path) {
    | (TypeRoot(x), []) => String.equal(x, name)
    | _ => false
    };
  let needs = input => {
    let found = ref(false);
    ignore(
      Typ.map_member_refs(
        input,
        ~f=(r, t) => {
          if (refers(r)) {
            found := true;
          };
          t;
        },
      ),
    );
    found^;
  };
  let rec makes = (applied, ty) =>
    switch (Typ.term_of(Typ.strip_wrappers(ty))) {
    | Poly(_, body) => makes(applied, body)
    | Arrow(input, output) => !needs(input) && makes(true, output)
    /* Only arrows and quantifiers introduce arguments. */
    | _ =>
      applied
      && (
        switch (Typ.term_of(Typ.callee(ty))) {
        | TypeMember(r) => refers(r)
        /* Other heads do not name this sibling. */
        | _ => false
        }
      )
    };
  List.find_map(
    members,
    ~f=
      fun
      | Sig.Val(x, ty) when makes(false, ty) => Some(x)
      /* Only a value can be called as a maker. */
      | _ => None,
  );
};

/* This is a diagnostic after lookup fails. A readonly name never enters
   the constructor context, even through a type alias. */
let pattern_only = (ctx: Ctx.t, ctr, ana) => {
  let from = (path, name, members) => {
    let declares = ty =>
      switch (Typ.term_of(Sig.sum_body(ty))) {
      | Sum(cs) => Option.is_some(ConstructorMap.get_entry(ctr, cs))
      /* Only a sum declares constructors. */
      | _ => false
      };
    switch (Sig.patterns(members, name)) {
    | Some(def) when declares(def) =>
      Some(
        Mark.HiddenType(
          PatternOnly(
            ctr,
            Typ.pretty_print(path),
            name,
            maker(members, name),
          ),
        ),
      )
    | _ => None
    };
  };
  let ty =
    switch (Typ.term_of(Typ.weak_head_normalize(ctx, ana))) {
    | Arrow(_, result) => result
    /* Only a function expectation describes the result separately. */
    | _ => ana
    };
  switch (
    Typ.hidden_path(ctx, Typ.callee(Typ.weak_head_normalize(ctx, ty)))
  ) {
  | Some((path, name, _)) =>
    Option.bind(Typ.path_sig(ctx, path), ~f=items =>
      from(path, name, Sig.members(ClosedSig.items(items)))
    )
  | None =>
    /* Two paths with this constructor would make the hint ambiguous.
       Shared submodules need visiting at most twice, even when their
       parents have several names too. */
    let visits = ObjectTable.create();
    let rec search = (path, s) => {
      let seen = Option.value(ObjectTable.find(visits, s), ~default=0);
      if (seen >= 2) {
        [];
      } else {
        ObjectTable.set(visits, s, seen + 1);
        let members = Sig.members(Sig.items(s));
        List.concat_map(members, ~f=(member: Sig.member) =>
          switch (member) {
          | Type(label, Hidden(_, Some(_))) =>
            Option.to_list(from(path, label, members))
          | Val(label, { term: Sig(inner), _ }) =>
            search(Typ.project(path, [label]), inner)
          | Type(_)
          | Val(_) => []
          }
        );
      };
    };
    switch (
      List.concat_map(
        Ctx.filter_shadowed(ctx).entries,
        ~f=
          fun
          | VarEntry({ typ: { term: Sig(s), _ }, name, _ }) =>
            search(Typ.temp(Var(name)), s)
          | VarEntry(_)
          | TVarEntry(_)
          | LivelitEntry(_)
          | ConstructorEntry(_) => [],
      )
    ) {
    | [hint] => Some(hint)
    | []
    | [_, _, ..._] => None
    };
  };
};
