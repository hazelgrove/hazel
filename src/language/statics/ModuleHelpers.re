/* Helpers for checking a module body (Statics' `Module` arm): what a
   signature expects of its items, what the body exports, and how the two
   compare. Signature types are closed (TypeDecl.close). */

/* Inside a signature do not unfold recursive types. A recursive
   reference cannot introduce another declaration on the next visit. */
let sig_inside = (ctx, ty) =>
  switch (Typ.weak_head_normalize(ctx, ty).term) {
  | Sig(s) => Some(s)
  /* Only a signature has module members. */
  | _ => None
  };

/* A seal has a fresh identity even when only an inner module hides a type. */
let rec hides_member = (ctx, members) =>
  List.exists(members, ~f=(member: Sig.member) =>
    switch (member) {
    | Type(_, _, None) => true
    | Val(_, ty) =>
      Option.exists(sig_inside(ctx, ty), ~f=signature_hides(ctx))
    | Type(_, _, Some(_)) => false
    }
  )
and signature_hides = (ctx, s) => hides_member(ctx, Typ.sig_members(s));

let hides = (ctx, t) =>
  Option.exists(Typ.head_sig(ctx, t), ~f=signature_hides(ctx));

/* Only a call whose parts all have names can itself be named. */

let rec path_of =
        (ctx: Ctx.t, infos: StaticsBase.Map.t, e: Exp.t): option(Typ.t) => {
  let path_of = path_of(ctx, infos);
  /* Elaboration erases hidden types in casts and type arguments. Read
     the checked argument from its written occurrence, before erasure. */
  let checked = t =>
    switch (StaticsBase.Map.lookup_typ(Typ.rep_id(t), infos)) {
    | Some(info) => info.ty
    | None => TypeDecl.close(ctx, Typ.resolve_vars(ctx, t))
    };
  switch (Exp.term_of(e)) {
  | Parens(e)
  | Projector(_, e) => path_of(e)
  | Asc(e, t) when !hides(ctx, checked(t)) => path_of(e)
  | Atom(a) => Some(Typ.temp(Path(Literal(a))))
  | Ap(_, f, a) =>
    Option.map2(path_of(f), path_of(a), ~f=(f, a) =>
      Typ.temp(TypParamAp(f, a))
    )
  | TypAp(f, t) =>
    Option.map(path_of(f), ~f=f =>
      Typ.temp(Path(Instantiate(f, checked(t))))
    )
  | Var(name)
  | Constructor(name, _) =>
    switch (Ctx.lookup_value(ctx, name)) {
    | Some(Variable({ name, _ })) =>
      Some((Var(name): Typ.term) |> Typ.temp)
    | Some(Constructor(_))
    | None => None
    }
  | Dot(e, { term: Label(_) as label, _ }) =>
    path_of(e)
    |> Option.map(~f=path =>
         ProdProjection(path, Label.temp(label)) |> Typ.temp
       )
  | Dot(
      _,
      { term: Invalid(_) | EmptyHole | MultiHole(_) | ExplicitNonlabel, _ },
    )
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | DrvQuote(_)
  | ListLit(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | LabelLit(_)
  | LivelitName(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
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
};

/* Check written calls by the same rules as expression calls. Preserve ids
   so errors, inspector and completion all refer to the written parts. */
let rec as_expression = (ctx, p: Typ.t): result(Exp.t, Mark.path_error) => {
  let wrap = (term): Exp.t => {
    annotation: p.annotation,
    term,
  };
  let go = as_expression(ctx);
  switch (p.term) {
  | Var(x) => Ok(wrap(Var(TyVar.written(x))))
  | Path(Literal(a)) => Ok(wrap(Atom(a)))
  | Path(Narrow(m, t)) when !hides(ctx, TypeDecl.close(ctx, t)) =>
    Result.map(go(m), ~f=e => wrap(Asc(e, t)))
  | Parens(p) => Result.map(go(p), ~f=e => wrap(Parens(e)))
  | Projector(d, p) => Result.map(go(p), ~f=e => wrap(Projector(d, e)))
  | ProdProjection(m, l) => Result.map(go(m), ~f=e => wrap(Dot(e, l)))
  | TypParamAp(f, x) =>
    Result.bind(go(f), ~f=f =>
      Result.map(go(x), ~f=x => wrap(Ap(Forward, f, x)))
    )
  | Path(Instantiate(f, t)) =>
    Result.map(go(f), ~f=f => wrap(TypAp(f, t)))
  | Path(Narrow(_)) => Error(SealedArgument)
  /* Every other form requires evaluating an unnamed computation, or
     is still incomplete. Neither can identify a module in a type. */
  | _ => Error(ComputedArgument)
  };
};

let root_co_ctx = (ctx: Ctx.t, ~id: Id.t, x: TyVar.t): CoCtx.t =>
  switch (Ctx.newest_tvar_or_var(ctx, x)) {
  /* A member that has run is no variable. */
  | Some(`Var({ name, _ }))
      when Option.is_none(Ctx.lookup_var(ctx, TyVar.written(name))) => CoCtx.empty
  | Some(`Var(_)) =>
    CoCtx.singleton(TyVar.written(x), id, Unknown(Internal) |> Typ.temp)
  | Some(`TVar(_))
  | None => CoCtx.empty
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

let exported_type =
    (
      ~on_hidden,
      ~inner: Ctx.t,
      ~outer: Ctx.t,
      ~siblings: list((TyVar.t, Grammar.member_root)),
      ty: Typ.t,
    )
    : Typ.t =>
  /* A closed type cannot refer to any sibling, even by another name.
     Avoid walking the whole prefix for each such member. */
  if (List.is_empty(Typ.mentioned_vars(ty))) {
    ty;
  } else {
    let keep = List.map(siblings, ~f=fst);
    let rec spell_out = (ty: Typ.t): Typ.t => {
      let ty = Typ.leave_scope(~on_hidden, ~keep, ~inner, ~outer, ty);
      let local =
        List.find_map(Typ.free_vars(ty), ~f=x =>
          List.mem(keep, x, ~equal=TyVar.equal)
          || Option.is_some(Ctx.lookup_tvar(outer, x))
            ? None
            /* Not Ctx.lookup_alias, for which a module that roots a path is
               an unbound type. */
            : (
              switch (Ctx.lookup_tvar(inner, x)) {
              | Some(Singleton(def)) => Some((x, def))
              | Some(Abstract | Called(_))
              | None => None
              }
            )
        );
      switch (local) {
      /* An alias is defined by older ones, so this ends. */
      | Some((x, def)) =>
        spell_out(Typ.subst(def, Var(x) |> TPat.fresh, ty))
      | None => ty
      };
    };
    Typ.to_member_refs(~siblings, spell_out(ty));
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
  | Tuple(ps) =>
    let es = List.map(~f=p => go(TupleEntry.value(p)), ps);
    List.exists(~f=Option.is_some, es)
      ? Some({
          ty:
            Prod(
              List.map2_exn(
                ps,
                es,
                ~f=(p, e): TupleEntry.t(Typ.t) => {
                  let ty =
                    Option.value_map(
                      e,
                      ~default=Unknown(SynSwitch) |> Typ.temp,
                      ~f=(e: pat_expectation) =>
                      e.ty
                    );
                  switch (p) {
                  | Labeled(_, l, _) =>
                    Labeled(IdTagged.IdTag.temp(), Label.for_type(l), ty)
                  | Unlabeled(_) => Unlabeled(ty)
                  };
                },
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
  | Ap(_, _)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | Constructor(_)
  | LabelLit(_) => None
  };
};

/* Missing and retained members are opposite queries on the same
   two namespaces. Index once, preserving the order of the items. */
let select = (~present, among, items) => {
  let members = Sig.members(among);
  let values = String.Set.of_list(Sig.value_names(members));
  let types = String.Set.of_list(Sig.type_names(members));
  List.filter(items, ~f=item =>
    switch (Sig.member_of_item(item)) {
    | Some(Val(x, _)) => Bool.equal(present, Set.mem(values, x))
    | Some(Type(t, _, _)) => Bool.equal(present, Set.mem(types, t))
    | None => false
    }
  );
};

let missing_items = (~ana_items, have) =>
  select(~present=false, have, ana_items);
let declared_items = (~ana_items, have) =>
  select(~present=true, ana_items, have);

/* The items of [have] that the signature leaves a module: those it declares, or
   all if a hole item in it may declare any. One that mentions a member that is
   left out, or is one of [narrowed], is read on its own. */
let left_in =
    (~ana_items: list(Sig.t), ~narrowed: list(Var.t)=[], have: list(Sig.t))
    : list(Sig.t) => {
  let want = Sig.members(ana_items);
  let keeps_all = Sig.has_hole_item(ana_items);
  let stays = ({ root, _ }: Grammar.member_ref) =>
    switch (root) {
    | TypeRoot(t) => keeps_all || Sig.has_type(want, t)
    | ValueRoot(x) =>
      (keeps_all || Option.is_some(Sig.find_value(want, x)))
      && !List.mem(narrowed, x, ~equal=String.equal)
    };
  let mentions_only_what_stays = item => {
    let only = ref(true);
    ignore(
      Sig.map_typ(
        Typ.map_member_refs(~f=(member, ty) => {
          only := only^ && stays(member);
          ty;
        }),
        item,
      ),
    );
    only^;
  };
  List.map2_exn(
    have,
    Typ.resolved_items(Closed(ClosedSig.of_items(have))),
    ~f=(item, read) =>
    mentions_only_what_stays(item) ? item : read
  )
  |> (items => keeps_all ? items : declared_items(~ana_items, items));
};

let without_extra_members =
    (~ana_items: list(Sig.t), have: list(Sig.t)): list(Sig.t) =>
  Sig.has_hole_item(ana_items)
  || List.length(declared_items(~ana_items, have)) == List.length(have)
    ? have : left_in(~ana_items, have);

/* A named argument supplies the hidden members of its own signature.
   Opening A at CounterOf(A.T) exposes only the name A.T. */
let named_items = (path, items) =>
  Typ.define_hidden(
    ~by=(name, _) => Some(Typ.project(path, [name])),
    items,
  );

let argument_type = (ctx, infos, e, ty) =>
  switch (Typ.head_sig(ctx, ty)) {
  | Some(s) when signature_hides(ctx, s) =>
    Option.map(path_of(ctx, infos, e), ~f=path =>
      Typ.temp(
        Sig(Closed(ClosedSig.of_items(named_items(path, Sig.items(s))))),
      )
    )
  | Some(_)
  | None => None
  };

let at_written_signature =
    (~self=?, ~is_inside=false, ctx: Ctx.t, ~ana: Typ.t, ty: Typ.t)
    : option(Typ.t) => {
  /* Inside, a recursive type is not unfolded, so this ends. */
  let rec go = (~self=?, ~sig_of, ana, ty) =>
    switch (sig_of(ana), sig_of(ty)) {
    | (Some(ana_sig), Some(ty_sig)) =>
      let written = ClosedSig.items(Sig.closed(ana_sig));
      let source = ClosedSig.items(Sig.closed(ty_sig));
      let ty_items =
        switch (self) {
        | Some(path) => named_items(path, source)
        | None => source
        };
      let own = Typ.sig_members(Closed(ClosedSig.of_items(ty_items)));
      /* Opening a declaration with a definition of another kind would
         lose the arity the signature promised, even for an unused type. */
      let filled =
        Typ.define_hidden(
          ~by=
            (name, params) =>
              Sig.find_type_def(own, name)
              |> Option.filter(~f=def =>
                   TypKind.consistent(
                     Sig.hidden_kind(params),
                     Kinding.kind_of_typ(ctx, def),
                   )
                 ),
          written,
        );
      let ana_items =
        Typ.resolved_items(Closed(ClosedSig.of_items(filled)));
      let expected = Sig.members(ana_items);
      let narrowed =
        List.filter_map(own, ~f=(m: Sig.member) =>
          switch (m) {
          | Val(x, ty) =>
            Sig.find_value(expected, x)
            |> Option.filter(~f=ana => !Typ.is_consistent(ctx, ana, ty))
            |> Option.map(~f=ana =>
                 (x, go(~sig_of=sig_inside(ctx), ana, ty))
               )
          | Type(_) => None
          }
        );
      let listed =
        left_in(~ana_items, ~narrowed=List.map(narrowed, ~f=fst), ty_items);
      /* A hole item in [ty_sig] may be the members [ana] declares that
         [ty_sig] lacks; without a hole in [ana], the cast drops both the
         extra members and the hole, so it assumes the missing ones too. */
      let assumed =
        !Sig.has_hole_item(ana_items) && Sig.has_hole_item(ty_items)
          ? listed @ missing_items(~ana_items, listed) : listed;
      let items =
        assumed
        |> List.map(~f=item =>
             switch (Sig.member_of_item(item)) {
             | Some(Val(x, _)) =>
               List.Assoc.find(narrowed, x, ~equal=String.equal)
               |> Option.value_map(~default=item, ~f=ty =>
                    Sig.map_typ(_ => ty, item)
                  )
             | Some(Type(_))
             | None => item
             }
           );
      let signature = items =>
        Typ.temp(Sig(Closed(ClosedSig.of_items(items))));
      let kept = signature(items);
      signature_hides(ctx, ana_sig)
      && Typ.is_consistent(ctx, signature(filled), kept)
        ? ana : kept;
    | (None, _)
    | (_, None) => ty
    };

  let kept =
    go(
      ~self?,
      ~sig_of=is_inside ? sig_inside(ctx) : Typ.head_sig(ctx),
      ana,
      ty,
    );
  Typ.is_consistent(ctx, ana, kept) ? Some(kept) : None;
};

let leave_out = (ctx: Ctx.t, ~kept: Typ.t, d: Exp.t, ty: Typ.t): Exp.t => {
  let rec cast = (~kept, ty) =>
    switch (Typ.head_sig(ctx, kept), Typ.head_sig(ctx, ty)) {
    | (Some(kept), Some(s)) =>
      let own = Typ.sig_members(s);
      let items =
        Typ.resolved_items(kept)
        |> List.map(~f=item =>
             switch (Sig.member_of_item(item)) {
             | Some(Val(x, kept)) =>
               switch (Sig.find_value(own, x)) {
               | Some(ty) when !Typ.fast_equal(kept, ty) =>
                 let ty = cast(~kept, ty);
                 Sig.map_typ(_ => ty, item);
               | Some(ty)
                   when
                     StaticsBase.holds_of_definitions(
                       ctx,
                       ~holds=Typ.knows_a_module,
                       ty,
                     ) =>
                 Sig.map_typ(_ => Unknown(SynSwitch) |> Typ.temp, item)
               | Some(_)
               /* assumed for a hole */
               | None => item
               }
             | Some(Type(_))
             | None => item
             }
           );
      Sig(Closed(ClosedSig.of_items(items))) |> Typ.temp;
    | (None, _)
    | (_, None) => kept
    };
  StaticsBase.ascribe(ctx, Some(cast(~kept, ty)), d, ty);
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
    | Some(Type(name, _, _))
        when List.exists(~f=String.equal(name), mismatched_types) =>
      switch (Sig.find_type_def(expected, name)) {
      | Some(expected) => Sig.map_typ(_ => expected, item)
      | None => item
      }
    | Some(Val(_) | Type(_))
    | None => item
    }
  );
};
