/* Helpers for checking a module body (Statics' `Module` arm): what a
   signature expects of its items, what the body exports, and how the two
   compare. Signature types are closed (TypeDecl.close). */

/* What an expression analyzed into [m] uses, as the co-context of a term it
   stands in where ctx is in scope. */
let analyzed_co_ctx = (ctx: Ctx.t, m: StaticsBase.Map.t, e: Exp.t): CoCtx.t =>
  switch (StaticsBase.Map.lookup(Exp.rep_id(e), m)) {
  | Some(InfoExp(info)) => CoCtx.mk(ctx, info.ctx, info.co_ctx)
  | Some(
      InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoDrv(_) | InfoMod(_) |
      InfoSig(_) |
      InfoMPat(_) |
      Secondary(_),
    )
  | None => CoCtx.empty
  };

/* What a type analyzed into [m] uses itself, its parts aside: the module it
   names, if it is the root of a path (`M` in `M.T`). Only a path's root can
   name a value. */
let root_co_ctx = (ctx: Ctx.t, m: StaticsBase.Map.t, ty: Typ.t): CoCtx.t =>
  switch (StaticsBase.Map.lookup(Typ.rep_id(ty), m)) {
  | Some(
      InfoTyp({
        user_term: { term: Var(x), _ },
        expects: ProductExpected,
        ctx: ctx_root,
        _,
      }),
    ) =>
    switch (Ctx.newest_tvar_or_var(ctx_root, x)) {
    | Some(`Var(_)) =>
      CoCtx.singleton(
        TyVar.written(x),
        Typ.rep_id(ty),
        Unknown(Internal) |> Typ.temp,
      )
      |> CoCtx.mk(ctx, ctx_root)
    | Some(`TVar(_))
    | None => CoCtx.empty
    }
  | Some(
      InfoTyp(_) | InfoExp(_) | InfoPat(_) | InfoTPat(_) | InfoDrv(_) |
      InfoMod(_) |
      InfoSig(_) |
      InfoMPat(_) |
      Secondary(_),
    )
  | None => CoCtx.empty
  };

/* What the types and expressions in a type or pattern use. [walk] is its
   map_term. Each is read at its own info in [m], so what it names, and
   whether a binder between it and ctx binds that, is as statics found. */
let refs_within =
    (
      ctx: Ctx.t,
      m: StaticsBase.Map.t,
      walk:
        (
          ~f_exp: (Exp.t => Exp.t, Exp.t) => Exp.t,
          ~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t
        ) =>
        unit,
    )
    : CoCtx.t => {
  let refs = ref([]);
  let add = co_ctx => refs := [co_ctx, ...refs^];
  walk(
    /* its co-context covers all that is in it */
    ~f_exp=
      (_, e) => {
        add(analyzed_co_ctx(ctx, m, e));
        e;
      },
    ~f_typ=
      (continue, ty) => {
        add(root_co_ctx(ctx, m, ty));
        continue(ty);
      },
  );
  CoCtx.union(List.rev(refs^));
};

let typ_refs = (ctx: Ctx.t, m: StaticsBase.Map.t, ty: Typ.t): CoCtx.t =>
  refs_within(ctx, m, (~f_exp, ~f_typ) =>
    ignore(Typ.map_term(~f_exp, ~f_typ, ty))
  );

let pat_refs = (ctx: Ctx.t, m: StaticsBase.Map.t, p: Pat.t): CoCtx.t =>
  refs_within(ctx, m, (~f_exp, ~f_typ) =>
    ignore(Pat.map_term(~f_exp, ~f_typ, p))
  );

let tpat_refs = (ctx: Ctx.t, m: StaticsBase.Map.t, tp: TPat.t): CoCtx.t =>
  refs_within(ctx, m, (~f_exp, ~f_typ) =>
    ignore(TPat.map_term(~f_exp, ~f_typ, tp))
  );

/* What the types and patterns written directly in an expression use: its
   co-context has this beside those of the expressions in it. */
let exp_refs = (ctx: Ctx.t, m: StaticsBase.Map.t, e: Exp.t): CoCtx.t => {
  let typ = typ_refs(ctx, m);
  let pat = pat_refs(ctx, m);
  let tpat = tpat_refs(ctx, m);
  switch (e.term) {
  | Asc(_, ty)
  | TypAp(_, ty)
  | Use(ty, _) => typ(ty)
  | TyAlias(tp, ty, _) => CoCtx.union([tpat(tp), typ(ty)])
  | TypFun(tp, _, _) => tpat(tp)
  /* The type a function holds is its elaboration's, not written in it. */
  | Fun(p, _, _, _)
  | FixF(p, _, _)
  | Forall(p, _)
  | Theorem(p, _, _) => pat(p)
  | Match(_, rules) => CoCtx.union(List.map(rules, ~f=((p, _)) => pat(p)))
  /* What stands where a label should is analyzed as an expression. */
  | TupLabel(label, _) => analyzed_co_ctx(ctx, m, label)
  /* A binding's pattern is read with the binding (Statics' let_finish), and
     a module's items one after another (Statics' go_items). */
  | Let(_)
  | Module(_)
  | ModuleExp(_)
  /* Its parts are analyzed one by one (Statics' any_to_info_map). */
  | MultiHole(_)
  /* Its type is put there by elaboration, not written. */
  | Constructor(_)
  /* Only expressions stand directly in the rest. */
  | Invalid(_)
  | EmptyHole
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | LivelitName(_)
  | ListLit(_)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | Dot(_)
  | Var(_)
  | ProofObject(_)
  | Ap(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Parens(_)
  | Projector(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | TupleExtension(_) => CoCtx.empty
  };
};

/* What an item exports, by its labels. */
type exported = {
  values: list(Var.t),
  type_: option(Var.t),
};

let exports_nothing = {
  values: [],
  type_: None,
};

let exported_names = (items: list(Mod.t)): Id.Map.t(exported) =>
  List.fold_right(
    items,
    ~init=(Id.Map.empty, String.Set.empty, String.Set.empty),
    ~f=(item: Mod.t, (by_item, values_after, types_after)) => {
      let values = Mod.labels(item);
      let type_ =
        switch (item.term) {
        | ModType(tpat, _) =>
          TPat.head_name_of(tpat) |> Option.map(~f=TyVar.written)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModLet(_)
        | ModRenamed(_)
        | ModExp(_)
        | ModuleMod(_)
        | ModVal(_) => None
        };
      (
        Id.Map.set(
          by_item,
          ~key=Mod.rep_id(item),
          ~data={
            values: List.filter(~f=x => !Set.mem(values_after, x), values),
            type_: Option.filter(~f=x => !Set.mem(types_after, x), type_),
          },
        ),
        Set.union(values_after, String.Set.of_list(values)),
        Option.fold(type_, ~init=types_after, ~f=Set.add),
      );
    },
  )
  |> (((by_item, _, _)) => by_item);

type standing =
  | Outside
  | Exported(string)
  | Local;

let bound_by =
    (~label: Var.t => Var.t, exported: exported, entries: list(Ctx.entry))
    : list((TyVar.t, standing)) =>
  List.folding_map(entries, ~init=[], ~f=(newer, entry) =>
    switch (entry) {
    | VarEntry({ name, _ }) =>
      let x = TyVar.written(name);
      let l = label(x);
      let is_member =
        List.mem(exported.values, l, ~equal=String.equal)
        && !List.mem(newer, x, ~equal=String.equal);
      ([x, ...newer], Some((name, is_member ? Exported(l) : Local)));
    | TVarEntry({ name, _ }) =>
      let x = TyVar.written(name);
      let is_member = Option.exists(exported.type_, ~f=String.equal(x));
      (newer, Some((name, is_member ? Exported(x) : Local)));
    | ConstructorEntry(_)
    | LivelitEntry(_) => (newer, None)
    }
  )
  |> List.filter_opt;

let exported_type =
    (~inner: Ctx.t, ~ctx: Ctx.t, ~standing: TyVar.t => standing, ty: Typ.t)
    : Typ.t => {
  let own =
    List.map(
      bound_by(~label=Fn.id, exports_nothing, Ctx.added(inner, ctx)),
      ~f=fst,
    );
  let is_local = x =>
    List.mem(own, x, ~equal=TyVar.equal)
    || (
      switch (standing(x)) {
      | Local => true
      | Outside
      | Exported(_) => false
      }
    );
  let is_local_value = x =>
    is_local(x) && Option.is_some(Ctx.lookup_var_named(inner, x));
  let rec spell_out = (ty: Typ.t): Typ.t => {
    let ty = Typ.without_paths_from(is_local_value, ~inner, ty);
    let local =
      List.find_map(Typ.free_vars(ty), ~f=x =>
        is_local(x)
          /* Not Ctx.lookup_alias, for which a module that roots a path is
             an unbound type. */
          ? switch (Ctx.lookup_tvar(inner, x)) {
            | Some(Singleton(def)) => Some((x, def))
            | Some(Abstract)
            | None => None
            }
          : None
      );
    switch (local) {
    /* An alias is defined by older ones, so this ends. */
    | Some((x, def)) => spell_out(Typ.subst(def, Var(x) |> TPat.fresh, ty))
    | None => ty
    };
  };
  let ty = spell_out(ty);
  let siblings =
    List.filter_map(Typ.free_vars(ty), ~f=x =>
      switch (standing(x)) {
      | Exported(label) => Some((x, label))
      | Outside
      | Local => None
      }
    );
  Typ.to_member_refs(~siblings, ty);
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
  | Asc(p, _)
  | Parens(p)
  | Projector(_, p) => go(p)
  | TupLabel({ term: Label(l), _ }, p) =>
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
       | Some(TypeManifest(t, _)) =>
         Option.is_none(Sig.find_type_def(have, t))
       | None => false
       }
     );
};

/* The items of [have] the analyzed signature declares. */
let declared_items =
    (~ana_items: list(Sig.t), have: list(Sig.t)): list(Sig.t) => {
  let want = Sig.members(ana_items);
  have
  |> List.filter(~f=item =>
       switch (Sig.member_of_item(item)) {
       | Some(Val(x, _)) => Option.is_some(Sig.find_value(want, x))
       | Some(TypeManifest(t, _)) =>
         Option.is_some(Sig.find_type_def(want, t))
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
        | ModRenamed(_, pat, _) => Pat.has_hole_binder(pat)
        | ModuleMod(mp, _) => MPat.has_hole(mp)
        | ModType({ term: EmptyHole | MultiHole(_), _ }, _) => true
        | ModType(_)
        | ModExp(_)
        | ModVal(_)
        | Invalid(_) => false
        },
    items,
  );

/* Members the module exports that the analyzed signature does not declare;
   none when a hole item in the signature could declare them. */
let extra_members =
    (~ana_items: list(Sig.t), have: list(Sig.t)): list(Var.t) =>
  if (Sig.has_hole_item(ana_items)) {
    [];
  } else {
    let have = Sig.members(have);
    let want = Sig.members(ana_items);
    let extra_values =
      Sig.value_names(have)
      |> List.filter(~f=x => Option.is_none(Sig.find_value(want, x)));
    let extra_types =
      Sig.type_names(have)
      |> List.filter(~f=t => Option.is_none(Sig.find_type_def(want, t)));
    extra_values @ extra_types;
  };

/* The module's type under the signature it is checked against: each
   member [checked] against the signature on its item at the type
   [expected] gives it where the two disagree, that disagreement having
   been reported there; any other member at its own type, so the module as
   a whole reports the disagreement. The types are compared as read on their
   own. */
let sealed =
    (
      ~ctx: Ctx.t,
      ~expected: list(Sig.member),
      ~checked: list(Var.t),
      ~mismatched_types: list(Var.t),
      have: list(Sig.t),
    )
    : list(Sig.t) => {
  List.map2_exn(
    have,
    Typ.resolved_items(Closed(ClosedSig.of_items(have))),
    ~f=(item, read) =>
    switch (Sig.member_of_item(read)) {
    | Some(Val(x, ty)) when List.exists(~f=String.equal(x), checked) =>
      switch (Sig.find_value(expected, x)) {
      | Some(expected) =>
        let fixed = StaticsBase.fixed_typ(ctx, expected, ty);
        Typ.fast_equal(fixed, ty) ? item : Sig.map_typ(_ => fixed, item);
      | None => item
      }
    | Some(TypeManifest(name, _))
        when List.exists(~f=String.equal(name), mismatched_types) =>
      switch (Sig.find_type_def(expected, name)) {
      | Some(expected) => Sig.map_typ(_ => expected, item)
      | None => item
      }
    | Some(Val(_) | TypeManifest(_))
    | None => item
    }
  );
};
