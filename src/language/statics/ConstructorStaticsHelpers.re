include StaticsBase;

let syn_marks_match =
    (~joining=?, ctx: Ctx.t, tys: list(Typ.t), ids: list(Id.t))
    : (Typ.t, list(Mark.t)) =>
  switch (
    Typ.meet_all(~joining?, ~empty=Unknown(Internal) |> Typ.fresh, ctx, tys)
  ) {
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
    switch (Typ.written_term(ty)) {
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
  switch (Typ.written_term(ty)) {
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
  | Path(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => 0
  };

/* The arguments of [owner] in the result of [ty] after at most [arrows] arrows.
   The bound matters for a recursive arrow, `type T(a) = Int -> T((a, a))`, which
   has a result for every unrolling, each larger than the last. */
let rec owner_args =
        (ctx: Ctx.t, ~owner: Typ.t, ~arrows: int, ty: Typ.t)
        : option(list(Typ.t)) =>
  switch (Typ.called_by_family(ctx, ~owner, ty)) {
  | Some(args) => Some(args)
  | None =>
    switch (Typ.view(ctx, ty)) {
    | Arrow(_, out) when arrows > 0 =>
      owner_args(ctx, ~owner, ~arrows=arrows - 1, out)
    /* Nothing else has a result. */
    | _ => None
    }
  };

let is_poly = (ty: Typ.t): bool =>
  switch (Typ.written_term(ty)) {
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
    switch (owner_args(ctx, ~owner, ~arrows=schema_arrows(typ), ana)) {
    | Some(args) =>
      /* `T(a, b)` and `T(a)(b)` give the same. */
      let args = List.concat_map(args, ~f=TypDeferral.slots);
      List.length(args) == arity ? args : fallback();
    | None => allow_poly && is_poly(Typ.head(ctx, ana)) ? [] : fallback()
    }
  };
};

/* The constructors, each with its argument type, and the groups of
   parameters that quantify them. [disputed]: also those of a type member that
   is `?` for being declared in two ways. */
let constructors =
    (~disputed=true, ctx: Ctx.t, typ: Typ.t)
    : option((list(list(TPat.t)), Typ.sum_map)) => {
  open Util.OptUtil.Syntax;
  let rec go = (opened, ctx: Ctx.t, source: Typ.t) => {
    let* ty = Typ.written_head(ctx, source);
    switch (Typ.written_term(ty)) {
    | Sum(ctrs) => Some(([], ctrs))
    /* A disputed member keeps its variants under its parameters. */
    | Unknown(Hole(MultiHole([Typ(sum)]))) when disputed =>
      switch (Typ.written_term(sum)) {
      | Sum(ctrs) => Some(([], ctrs))
      /* Recover alternatives only from a disputed sum. */
      | _ => None
      }
    | TypAbs(params, body) =>
      /* Returning to an abstraction without applying it can never lead to a sum. */
      let site = Typ.recursive_site(ctx, source);
      if (Option.exists(site, ~f=List.mem(opened, ~equal=Id.equal))) {
        None;
      } else {
        let (ctx, params, body) = Typ.under_binder(ctx, params, body);
        let+ (groups, ctrs) = go(Option.to_list(site) @ opened, ctx, body);
        ([TPat.binders_of(params), ...groups], ctrs);
      };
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
    | Sig(_)
    | TypeMember(_)
    | TypTuple(_)
    /* It is never a head. */
    | Rec(_)
    | TypParamAp(_) => None
    };
  };
  go([], ctx, typ);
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

/* What a signature offers by name. [declared_by]: the label of the type that declares a
   constructor. */
type offer = {
  /* Its values, and the constructors that no value has the name of. */
  all: list(string),
  declared: list(string),
  with_payloads: list(string),
  declared_by: string => option(string),
};

/* The signature alone determines the offered names. Index the
   declaring label, never a representation or a schema at another path.
   As in the body, the later type supplies a repeated constructor. */
let offer: (Ctx.t, TermBase.signature) => offer = {
  module Index = Stdlib.Hashtbl;
  let build = (ctx, s) => {
    let members = Typ.sig_members(~ctx, s);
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
    let declared = List.rev(names^);
    {
      all:
        Sig.value_names(members)
        @ List.filter(declared, ~f=x =>
            Option.is_none(Sig.find_value(members, x))
          ),
      declared,
      with_payloads:
        List.filter(declared, ~f=x => snd(Index.find(owners, x))),
      declared_by: x => Option.map(Index.find_opt(owners, x), ~f=fst),
    };
  };
  /* VALID for as long as the names in the signature mean the same, so what a module
     offers is found once, and not again below each line after it. */
  let found = ObjectTable.create();
  (ctx, s) => {
    let (names, without_names, by_scope) =
      ObjectTable.find_or_add(found, Sig.closed(s), () =>
        (
          TypWalk.free_vars(Typ.temp(Sig(s))),
          ref(None),
          ObjectTable.create(),
        )
      );
    switch (Ctx.scope_of(ctx, names), without_names^) {
    | ([], Some(offer)) => offer
    | ([], None) =>
      let offer = build(ctx, s);
      without_names := Some(offer);
      offer;
    | ([_, ..._] as scope, _) =>
      ObjectTable.find_or_add(by_scope, scope, () => build(ctx, s))
    };
  };
};

let exports = (ctx, s): exports => {
  let { all, declared, with_payloads, declared_by } = offer(ctx, s);
  let is_value = x =>
    Option.is_some(Sig.find_value(Sig.members(Sig.items(s)), x));
  {
    labels: all,
    constructors: declared,
    with_payload: with_payloads,
    select: (~self=?, ~before_dot, x) => {
      let root: Grammar.member_root =
        switch (declared_by(x)) {
        | Some(label) when !before_dot || !is_value(x) => TypeRoot(label)
        | _ => ValueRoot(x)
        };
      switch (root, Typ.sig_member(~ctx, ~self?, s, root), self) {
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
  switch (at(Typ.callee(Typ.last_call(ctx, result)))) {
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
        switch (Typ.written_term(typ)) {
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
    switch (Typ.written_term(schema)) {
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
      when List.for_all(args, ~f=Typ.written_unknown) =>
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

/* Fast-path concrete heads so ordinary constructor applications avoid
   building a Definition scope; delegate named/recursive types to
   Typ.is_function, which handles cyclic `poly` definitions. */
let rec takes_no_argument = (ctx, ty) =>
  if (Typ.is_own_head(ty)) {
    switch (Typ.view(ctx, ty)) {
    | Unknown(_)
    | Arrow(_) => false
    | Poly(tp, body) => takes_no_argument(Typ.bind_apart(ctx, tp), body)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | List(_)
    | Prod(_)
    | Sum(_)
    | TypAbs(_)
    | Sig(_)
    | TypTuple(_)
    | Variable(_)
    | Hidden(_) => true
    };
  } else {
    !Typ.is_function(ctx, ty);
  };

let applied_marks = (~applied, ctx, name, typ, marks) =>
  applied && List.is_empty(marks) && takes_no_argument(ctx, typ)
    ? [Mark.CtrExtraArg(name)] : marks;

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
    !is_ap_head && List.is_empty(marks) && Typ.is_arrow(ctx, syn);
  (
    syn,
    missing_arg
      ? [Mark.CtrPatMissingArg(name)]
      : applied_marks(~applied=is_ap_head, ctx, name, syn, marks),
  );
};
