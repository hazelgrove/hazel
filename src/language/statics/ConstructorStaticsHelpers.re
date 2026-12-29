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

let ctr_ana_typ = (ctx, ana, ctr) =>
  snd(MatchedTyp.constructor(ctx, ctr, ana));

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
        (ctx: Ctx.t, ~owner: Typ.t, ~arrows: int, ty: Typ.t): Typ.t =>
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

/* An exported constructor names its declaring type. The checked path
   supplies the family at the use, including any hidden siblings. */
type qualified = {
  family: Typ.t,
  schema: Typ.t,
};
type selection =
  | Field(Typ.t)
  | Variant(qualified)
  | NeedsPath
  | Missing;
type exports = {
  labels: list(string),
  constructors: list(string),
  with_payload: list(string),
  select: (~self: Typ.t=?, ~before_dot: bool, string) => selection,
};

/* Use the arguments of the owning alias at the result, or an unknown
   per parameter when nothing is said about them. A constructor expected
   at a poly type stays polymorphic until explicitly instantiated. */
let instantiation_args_for =
    (~allow_poly, ~qualified, ctx: Ctx.t, typ: Typ.t, ana: Typ.t) => {
  let arity = schema_arity(typ);
  let fallback = () =>
    List.init(arity, ~f=_ => Unknown(Internal) |> Typ.temp);
  let owner =
    switch (qualified) {
    | None =>
      Option.map(Ctx.result_head_name_of(typ), ~f=x => Typ.temp(Var(x)))
    | Some({ family, _ }) => Some(family)
    };
  switch (owner) {
  | None => allow_poly && is_poly(Typ.strip_wrappers(ana)) ? [] : fallback()
  | Some(owner) =>
    let ana_head = Typ.unfold_to_family(ctx, ~owner, ana);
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
      List.length(args) == arity && Typ.equal(head, owner)
        ? args : fallback();
    };
  };
};

/* The constructors, each with its argument type, and the groups of
   parameters that quantify them. Every binder on the way is abstract in ctx,
   so a definition that leads back to itself ends at a variable. */
let constructors =
    (~own=?, ctx: Ctx.t, typ: Typ.t)
    : option((list(list(TPat.t)), Typ.sum_map)) => {
  let rec go = (ctx: Ctx.t, ty: Typ.t) => {
    let ty = Typ.weak_head_normalize(~apply=false, ctx, ty);
    switch (Typ.term_of(ty)) {
    | Sum(ctrs) => Some(([], ctrs))
    /* A disputed member keeps its variants under its parameters. */
    | Unknown(Hole(MultiHole([Typ({ term: Sum(ctrs), _ })])))
        when Option.is_none(own) =>
      Some(([], ctrs))
    | TypAbs(params, body) =>
      let (ctx, params, body) = Typ.under_binder(ctx, params, body);
      go(ctx, body)
      |> Option.map(~f=((groups, ctrs)) =>
           ([TPat.binders_of(params), ...groups], ctrs)
         );
    | Rec(binder, body) =>
      let (ctx, binder, body) = Typ.under_binder(ctx, binder, body);
      go(ctx, body)
      |> Option.map(~f=((groups, ctrs)) => {
           /* A family's own constructors refer to it by its name, which is
              in scope wherever they are. */
           let by_name =
             !List.is_empty(groups)
             && Option.exists(own, ~f=Id.equal(TPat.rep_id(binder)));
           (
             groups,
             by_name
               ? ctrs
               : ConstructorMap.map_preserving(Typ.subst(ty, binder), ctrs),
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

let qualified = (ctx, ~self, label, def, name) => {
  open Util.OptUtil.Syntax;
  let* (groups, variants) = constructors(ctx, def);
  let+ payload = ConstructorMap.get_entry(name, variants);
  let family = Typ.project(self, [label]);
  {
    family,
    schema: Ctx.constructor_schema(family, groups, payload),
  };
};

/* The signature alone determines the offered names. Index the
   declaring label, never a representation or a schema at another path.
   As in the body, the later type supplies a repeated constructor. */
let exports = {
  module Index = Stdlib.Hashtbl;
  let cache = ObjectTable.create();
  let build = (ctx, s) => {
    let members = Typ.sig_members(s);
    let values = Sig.value_names(members);
    let owners = Index.create(8);
    let names = ref([]);
    List.iter(members, ~f=(m: Sig.member) =>
      switch (m) {
      | TypeManifest(label, ty) =>
        Option.iter(constructors(ctx, ty), ~f=((_, variants)) =>
          List.iter(
            variants,
            ~f=
              fun
              | ConstructorMap.Variant(ctr, _, payload) => {
                  if (!Index.mem(owners, ctr)) {
                    names := [ctr, ...names^];
                  };
                  Index.replace(
                    owners,
                    ctr,
                    (label, Option.is_some(payload)),
                  );
                }
              | BadEntry(_) => (),
          )
        )
      | Val(_)
      | TypeAbstract(_) => ()
      }
    );
    let constructors = List.rev(names^);
    let offered =
      List.filter(constructors, ~f=x =>
        Option.is_none(Sig.find_value(members, x))
      );
    {
      labels: List.is_empty(offered) ? values : values @ offered,
      constructors,
      with_payload:
        List.filter(constructors, ~f=x => snd(Index.find(owners, x))),
      select: (~self=?, ~before_dot, x) => {
        let root: Grammar.member_root =
          switch (Index.find_opt(owners, x)) {
          | Some((label, _))
              when !before_dot || Option.is_none(Sig.find_value(members, x)) =>
            TypeRoot(label)
          | _ => ValueRoot(x)
          };
        switch (root, Typ.sig_member(~self?, s, root), self) {
        | (TypeRoot(label), Manifest(def), Some(self)) =>
          Option.value_map(
            qualified(ctx, ~self, label, def, x), ~default=Missing, ~f=q =>
            Variant(q)
          )
        | (TypeRoot(_), Manifest(_), None) => NeedsPath
        | (ValueRoot(_), Manifest(ty), _) => Field(ty)
        | _ => Missing
        };
      },
    };
  };
  (ctx, s) => {
    let by_context =
      ObjectTable.find_or_add(cache, Sig.closed(s), ObjectTable.create);
    ObjectTable.find_or_add(by_context, ctx, () => build(ctx, s));
  };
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
  switch (
    at(Typ.callee(Typ.weak_head_normalize(~apply=false, ctx, result)))
  ) {
  | Some(_) as found => found
  | None => Typ.find_family(ctx, result, ~f=at)
  };
};

/* Explicit type arguments already instantiate a polymorphic constructor
   in scope, even at a structural result such as (+ None + Some(Int)).
   Where there is none, the result can supply its declaration. */
let explicit_type = (ctx, name, ana) =>
  switch (Ctx.lookup_ctr(ctx, name)) {
  | Some({ typ, _ }) when is_poly(typ) => Some(typ)
  | visible =>
    switch (MatchedTyp.constructor(ctx, name, ana)) {
    | (DeclaredInAna(id), Some(typ)) =>
      let result =
        switch (typ.term) {
        | Arrow(_, result) => result
        /* A nullary constructor already has the result type. */
        | _ => typ
        };
      Some(
        Option.value(
          constructor_schema(ctx, ~id, name, result),
          ~default=typ,
        ),
      );
    | (DeclaredInAna(_), None)
    | (NotInAna, _) => Option.map(visible, ~f=entry => entry.typ)
    }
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
      ~qualified: option(qualified)=?,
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
  let instance = (schema: Typ.t, expected) => {
    let syn = Option.value(expected, ~default=schema);
    switch (schema.term) {
    /* A pattern already given its type by the scrutinee needs no
       instantiation. A bare polymorphic pattern gets unknown arguments. */
    | Poly(binder, body) when allow_poly || is_poly(syn) =>
      let type_args =
        instantiation_args_for(~allow_poly, ~qualified, ctx, schema, ana);
      let binders = TPat.binders_of(binder);
      let typ =
        !List.is_empty(type_args)
        && List.length(type_args) == List.length(binders)
          ? Typ.subst_many(type_args, binders, body) : syn;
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
  switch (ty, qualified) {
  /* Elaboration already recorded which constructor this was. */
  | (Some(Some(typ)), _) => at(Typ.resolve_vars(ctx, typ), [])
  | (Some(None), _) => free()
  | (None, Some({ schema, _ })) =>
    explicit ? at(schema, []) : instance(schema, None)
  | (None, None) when explicit =>
    switch (explicit_type(ctx, name, ana)) {
    | Some(typ) => at(typ, [])
    | None => free()
    }
  | (None, None) =>
    let (decl, expected) = MatchedTyp.constructor(ctx, name, ana);
    let entry =
      switch (decl) {
      | NotInAna => Ctx.lookup_ctr(ctx, name)
      | DeclaredInAna(Some(id)) =>
        List.find(Ctx.lookup_ctrs(ctx, name), ~f=(entry: Ctx.var_entry) =>
          Id.equal(entry.id, id)
        )
      | DeclaredInAna(None) => None
      };
    switch (entry, expected) {
    | (None, None) => free()
    | (None, Some(typ)) => at(typ, [])
    | (Some({ typ: schema, _ }), _) => instance(schema, expected)
    };
  };
};

let declaration_if_unsaid = (ctx, name, ana) =>
  switch (resolve(ctx, name, ana, None)) {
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
      ana,
      _,
    })
  | InfoPat({
      cls: Pat(Constructor),
      user_term: { term: Constructor(name, _), _ },
      ctx,
      ana,
      _,
    }) =>
    declaration_if_unsaid(ctx, name, ana)
  /* Only a constructor expression or pattern can be used at unsaid type arguments. */
  | _ => None
  };

let exp_typ = (ctx, name, ana, ty) => {
  let { typ, marks, _ } = resolve(ctx, name, ana, ty);
  (typ, marks);
};

let pat_typ = (~is_ap_head, ~qualified=?, ctx, name, ana, ty) => {
  let { typ: syn, marks, _ } =
    resolve(~allow_poly=false, ~qualified?, ctx, name, ana, ty);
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
