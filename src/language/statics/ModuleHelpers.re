/* Helpers for checking a module body (Statics' `Module` arm): what a
   signature expects of its items, what the body exports, and how the two
   compare. Signature types are closed (Typ.close). */

/* The module variables a type [typ], as written at [id], refers to as path
   roots (`M` in `M.T`): its free variables that are bound as values. */
let collect_module_refs_in_typ = (ctx: Ctx.t, id: Id.t, typ: Typ.t): CoCtx.t => {
  Typ.free_vars(typ)
  |> List.filter_map(~f=TyVar.as_written)
  |> List.filter_map(~f=name =>
       switch (Ctx.lookup_var(ctx, name)) {
       | Some(_) =>
         Some(CoCtx.singleton(name, id, Unknown(Internal) |> Typ.temp))
       | None => None
       }
     )
  |> CoCtx.union;
};

/* The module variables the annotations in [pat] refer to. */
let rec collect_pat_type_refs = (ctx: Ctx.t, pat: Pat.t): CoCtx.t =>
  switch (pat.term) {
  | Asc(p, ann) =>
    CoCtx.union([
      collect_module_refs_in_typ(ctx, Typ.rep_id(ann), ann),
      collect_pat_type_refs(ctx, p),
    ])
  | Tuple(ps)
  | ListLit(ps) => CoCtx.union(List.map(~f=collect_pat_type_refs(ctx), ps))
  | Cons(p1, p2)
  | TupLabel(p1, p2)
  | Ap(p1, p2) =>
    CoCtx.union([
      collect_pat_type_refs(ctx, p1),
      collect_pat_type_refs(ctx, p2),
    ])
  | Parens(p)
  | Projector(_, p) => collect_pat_type_refs(ctx, p)
  | _ => CoCtx.empty
  };

/* Type names the body declares. The exported signature is closed: these
   are expanded in the exported member types. */
let declared_type_names = (items: list(Mod.t)): list(Var.t) =>
  items
  |> List.filter_map(~f=(item: Mod.t) =>
       switch (item.term) {
       | ModType({term: Var(n), _}, _) => Some(TyVar.written(n))
       | _ => None
       }
     )
  |> Util.ListUtil.dedup_f(String.equal);

/* Whether a later item declares type member [name] again. */
let type_declared_later = (name: Var.t, later: list(Mod.t)): bool =>
  List.exists(~f=String.equal(name), declared_type_names(later));

/* The signature's abstract type members the body [declared]: a member
   typed by one is checked against the body's definition. */
let abstract_members =
    (~declared: list(Var.t), ana_items: list(Sig.t)): list(Var.t) =>
  Sig.members(ana_items)
  |> List.filter_map(~f=(m: Sig.member) =>
       switch (m) {
       | TypeAbstract(name)
           when List.exists(~f=String.equal(name), declared) =>
         Some(name)
       | TypeAbstract(_)
       | TypeManifest(_)
       | Val(_) => None
       }
     );

/* What the signature expects of each member, read in the body's context:
   an outer alias named like a type the body [declared] is expanded, so the
   body's does not capture it. An abstract member's leaf, kept through that
   reading, becomes the body's own name for it, read where the member is
   checked. */
let expected_members =
    (~ctx: Ctx.t, ~declared: list(Var.t), ana_items: list(Sig.t))
    : list(Sig.member) => {
  /* by written name: a renamed outer alias is still named like it */
  let expand = name =>
    List.exists(~f=String.equal(TyVar.written(name)), declared);
  let own =
    abstract_members(~declared, ana_items)
    |> List.map(~f=name =>
         (name, (Var(TyVar.of_written(name)): Typ.term) |> Typ.temp)
       );
  let read = ty =>
    Typ.resolve_type_members(own, Typ.normalize(~expand, ctx, ty));
  Sig.members(ana_items)
  |> List.map(~f=(m: Sig.member) =>
       switch (m) {
       | Val(name, ty) => Sig.Val(name, read(ty))
       | TypeManifest(name, ty) => Sig.TypeManifest(name, read(ty))
       | TypeAbstract(name) => Sig.TypeAbstract(name)
       }
     );
};

/* The [expected] members, read where an item of the body is checked in
   [ctx]: an abstract member's name in them means the body's own definition
   of it, which part 1 binds under a fresh name when an outer type has its
   name. */
let expected_in_body =
    (ctx: Ctx.t, expected: list(Sig.member)): list(Sig.member) => {
  let own =
    List.filter_map(
      ~f=
        (m: Sig.member) =>
          switch (m) {
          | TypeAbstract(name) => Some(name)
          | TypeManifest(_)
          | Val(_) => None
          },
      expected,
    );
  let read = ty =>
    List.fold_left(
      ~f=
        (ty, name) => {
          let written = TyVar.of_written(name);
          switch (Typ.lookup_written(ctx, written)) {
          | Some(bound) when !TyVar.equal(bound, written) =>
            Typ.subst(
              Var(bound) |> Typ.temp,
              (Var(written): TPat.term) |> TPat.fresh,
              ty,
            )
          | Some(_)
          | None => ty
          };
        },
      ~init=ty,
      own,
    );
  List.map(
    ~f=
      (m: Sig.member) =>
        switch (m) {
        | Val(name, ty) => Sig.Val(name, read(ty))
        | TypeManifest(name, ty) => Sig.TypeManifest(name, read(ty))
        | TypeAbstract(_) => m
        },
    expected,
  );
};

/* An expectation on a binder pattern and the names it holds to it. */
type pat_expectation = {
  ty: Typ.t,
  names: list(Var.t),
};

/* Expectations on one component, met in order. One that does not meet the
   expectation so far is dropped with its names, so the signature it comes
   from is reported on the module as a whole. */
let meet_expectations =
    (~ctx: Ctx.t, es: list(option(pat_expectation)))
    : option(pat_expectation) =>
  List.fold_left(
    ~f=
      (acc, e) =>
        switch (acc, e) {
        | (None, e) => e
        | (acc, None) => acc
        | (Some(acc), Some(e)) =>
          switch (Typ.meet(ctx, acc.ty, e.ty)) {
          | Some(ty) =>
            Some({
              ty,
              names: acc.names @ e.names,
            })
          | None => Some(acc)
          }
        },
    ~init=None,
    es,
  );

/* The type path an expression is, if it is one: a module variable (the
   newest binding of its name, not a type), or a member of one, `M.P`. A
   capitalized module name is written as a constructor until statics reads
   it as the variable it is bound as. */
let rec path_of_exp = (ctx: Ctx.t, e: Exp.t): option(Typ.t) =>
  switch (Exp.term_of(e)) {
  | Parens(e) => path_of_exp(ctx, e)
  | Var(name)
  | Constructor(name, _) =>
    /* a value is named as written: the newest binding of its name */
    switch (Typ.lookup_root(ctx, TyVar.of_written(name))) {
    | Some(bound) =>
      switch (Ctx.newest_tvar_or_var(ctx, bound)) {
      | Some(`Var(_)) => Some(Var(bound) |> Typ.temp)
      | Some(`TVar(_))
      | None => None
      }
    | None => None
    }
  | Dot(e, {term: Label(label), _}) =>
    path_of_exp(ctx, e)
    |> Option.map(~f=path =>
         ProdProjection(path, Label(label) |> Typ.temp) |> Typ.temp
       )
  | Dot(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | LivelitName(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Projector(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Module(_)
  | ModuleExp(_) => None
  };

/* The expectation on a binder pattern, assembled from the signature's
   expectations on the names it binds: none when it binds none of them. A
   component the signature says nothing about is left to synthesis. */
let rec expected_pat_type =
        (~ctx: Ctx.t, expected: list(Sig.member), pat: Pat.t)
        : option(pat_expectation) => {
  let go = expected_pat_type(~ctx, expected);
  let list_of = (e: pat_expectation) => {
    ...e,
    ty: List(e.ty) |> Typ.temp,
  };
  switch (pat.term) {
  | Var(x) =>
    Sig.find_value(expected, x)
    |> Option.map(~f=ty =>
         {
           ty,
           names: [x],
         }
       )
  /* `let implicit M = ...`: the instance is expected at the member's type,
     like a plain binder of its name. */
  | Implicit(mp) =>
    MPat.name(mp)
    |> Option.bind(_, ~f=x =>
         Sig.find_value(expected, x)
         |> Option.map(~f=ty =>
              {
                ty,
                names: [x],
              }
            )
       )
  | Asc(p, _)
  | Parens(p)
  | Projector(_, p) => go(p)
  | TupLabel({term: Label(l), _}, p) =>
    go(p)
    |> Option.map(~f=e =>
         {
           ...e,
           ty: TupLabel(Label(l) |> Typ.temp, e.ty) |> Typ.temp,
         }
       )
  | Tuple(ps) =>
    let es = List.map(~f=go, ps);
    List.exists(~f=Option.is_some, es)
      ? Some({
          ty:
            Prod(
              List.map(
                ~f=
                  Option.value_map(
                    ~default=Unknown(SynSwitch) |> Typ.temp,
                    ~f=(e: pat_expectation) =>
                    e.ty
                  ),
                es,
              ),
            )
            |> Typ.temp,
          names:
            List.concat_map(
              ~f=
                Option.value_map(~default=[], ~f=(e: pat_expectation) =>
                  e.names
                ),
              es,
            ),
        })
      : None;
  | Cons(p1, p2) =>
    meet_expectations(~ctx, [Option.map(~f=list_of, go(p1)), go(p2)])
  | ListLit(ps) =>
    meet_expectations(
      ~ctx,
      List.map(~f=p => Option.map(~f=list_of, go(p)), ps),
    )
  | TupLabel(_, _)
  | Ap(_, _)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | ExplicitNonlabel
  | Atom(_)
  | Constructor(_)
  | Label(_) => None
  };
};

/* The items a body exports: of several bindings of a name and kind, the
   last; an item that binds no member is kept. */
let exports = (bound: list(Sig.t)): list(Sig.t) =>
  List.rev(
    Util.ListUtil.dedup_f(
      (a, b) =>
        switch (Sig.member_of_item(a), Sig.member_of_item(b)) {
        | (Some(a), Some(b)) => Sig.same_kind(a, b)
        | (None, _)
        | (_, None) => false
        },
      List.rev(bound),
    ),
  );

/* The analyzed signature's items the module does not define. */
let missing_items =
    (~ana_items: list(Sig.t), have: list(Sig.t)): list(Sig.t) => {
  let have = Sig.members(have);
  ana_items
  |> List.filter(~f=item =>
       switch (Sig.member_of_item(item)) {
       | Some(Val(x, _)) => Option.is_none(Sig.find_value(have, x))
       | Some(TypeManifest(t, _) | TypeAbstract(t)) =>
         Option.is_none(Sig.find_type(have, t))
       | None => false
       }
     );
};

/* Whether an item has a hole where a member could be bound: a hole item, a
   hole in a binding position of a `let` pattern, or a hole module or type
   name. Holes in definitions and annotations do not count. */
let has_hole_binder = (items: list(Mod.t)): bool =>
  List.exists(
    ~f=
      (item: Mod.t) =>
        switch (item.term) {
        | EmptyHole
        | MultiHole(_) => true
        | ModLet(pat, _) => Pat.has_hole_binder(Pat.binder(pat))
        | ModuleMod(mp, _) => MPat.has_hole(mp)
        | ModType({term: EmptyHole | MultiHole(_), _}, _) => true
        | ModType(_)
        | ModExp(_)
        | ModVal(_)
        | Invalid(_) => false
        },
    items,
  );

/* The module's type under the signature it is checked against: each
   member [checked] against the signature on its item at the type
   [expected] gives it where the two disagree, that disagreement having
   been reported there; any other member at its own type, so the module as
   a whole reports the disagreement. */
let sealed =
    (
      ~ctx: Ctx.t,
      ~expected: list(Sig.member),
      ~abstract: list(Var.t),
      ~checked: list(Var.t),
      ~mismatched_types: list(Var.t),
      have: list(Sig.t),
    )
    : list(Sig.t) => {
  /* An expectation names the body's definition of an [abstract] member;
     the exported signature names the member by its leaf. */
  let close_abstract = ty =>
    List.fold_left(
      ~f=
        (ty, name) =>
          Typ.subst(
            (TypeMember(name): Typ.term) |> Typ.temp,
            (Var(TyVar.of_written(name)): TPat.term) |> TPat.fresh,
            ty,
          ),
      ~init=ty,
      abstract,
    );
  have
  |> List.map(~f=item =>
       switch (Sig.member_of_item(item)) {
       | Some(Val(x, ty)) when List.exists(~f=String.equal(x), checked) =>
         switch (Sig.find_value(expected, x)) {
         | Some(expected) =>
           Sig.map_typ(
             _ => close_abstract(StaticsBase.fixed_typ(ctx, expected, ty)),
             item,
           )
         | None => item
         }
       | Some(TypeManifest(name, _))
           when List.exists(~f=String.equal(name), mismatched_types) =>
         switch (Sig.find_type_def(expected, name)) {
         | Some(expected) => Sig.map_typ(_ => expected, item)
         | None => item
         }
       | Some(Val(_) | TypeManifest(_) | TypeAbstract(_))
       | None => item
       }
     );
};
