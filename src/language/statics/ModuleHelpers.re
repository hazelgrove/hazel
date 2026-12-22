/* Module-related helper functions used during statics/elaboration.

type value_export = {
  name: Var.t,
  pat: Pat.t,
};

type lowered = {
  expanded: Exp.t,
  value_exports: list(value_export),
};

/* Collect module variable references from type annotations.
   For M.T (= ProdProjection(Var("M"), Label("T"))), free_vars returns ["M"].
   We filter to names that are expression variables (not type aliases). */
let collect_module_refs_in_typ = (ctx: Ctx.t, id: Id.t, typ: Typ.t): CoCtx.t => {
  Typ.free_vars(typ)
  |> List.filter_map(~f=TyVar.as_written)
  |> List.filter_map(~f=name =>
       Ctx.lookup_var(ctx, name)
       |> Option.map(~f=_ =>
            CoCtx.singleton(name, id, Unknown(Internal) |> Typ.temp)
          )
     )
  |> CoCtx.union;
};

/* Walk a Pat.t AST and collect module refs from any Asc(_, ann) sub-patterns. */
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

let rec mpat_to_pat = (mp: MPat.t): Pat.t =>
  switch (mp.term) {
  | Var(name) => IdTagged.fast_copy(MPat.rep_id(mp), Pat.fresh(Var(name)))
  | Asc(inner, typ) =>
    IdTagged.fast_copy(
      MPat.rep_id(mp),
      Pat.fresh(Asc(mpat_to_pat(inner), typ)),
    )
  | _ => IdTagged.fast_copy(MPat.rep_id(mp), Pat.fresh(Wild))
  };

let single_bound_var = (p: Pat.t): option(Var.t) =>
  switch (Pat.bound_vars(p)) {
  | [name] => Some(name)
  | _ => None
  };

let rec pat_for_bound_name = (name: Var.t, pat: Pat.t): Pat.t =>
  switch (pat.term) {
  | Var(n) when String.equal(n, name) => pat
  | Asc(inner, _) => pat_for_bound_name(name, inner)
  | Tuple(ps)
  | ListLit(ps) =>
    ps
    |> List.find(~f=p =>
         List.mem(Pat.bound_vars(p), name, ~equal=String.equal)
       )
    |> Option.value_map(~default=pat, ~f=pat_for_bound_name(name))
  | Cons(p1, p2)
  | TupLabel(p1, p2)
  | Ap(p1, p2) =>
    if (List.mem(Pat.bound_vars(p1), name, ~equal=String.equal)) {
      pat_for_bound_name(name, p1);
    } else if (List.mem(Pat.bound_vars(p2), name, ~equal=String.equal)) {
      pat_for_bound_name(name, p2);
    } else {
      pat;
    }
  | Parens(inner)
  | Projector(_, inner) => pat_for_bound_name(name, inner)
  | _ => pat
  };

/* A `let f(x) = ...` item binds `f`; its binder is read through
   `FunctionSugar.binder`, as the shorthand's parameters are not members. */
let item_bound_names = (item: Mod.t): list(Var.t) =>
  switch (item.term) {
  | ModLet(pat, _) => modlet_bound_vars(pat)
  | ModuleMod(mp, _) => MPat.names(mp)
  | ModType(_, _)
  | ModExp(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => []
  };

let collect_later_names = (items: list(Mod.t)): list(Var.t) =>
  List.concat_map(items, ~f=item_bound_names);

let value_exports = (items: list(Mod.t)): list(value_export) => {
  let rec go = (items: list(Mod.t)): list(value_export) =>
    switch (items) {
    | [] => []
    | [item, ...rest] =>
      let later_names = collect_later_names(rest);
      let keep = name => !List.mem(later_names, name, ~equal=String.equal);
      let exports =
        switch (item.term) {
        | ModLet(pat, _) =>
          /* Funlet: the whole binder carries the function's type (see
             FunctionSugar.add_binder_infos). Searching it by name could
             land on a parameter that shadows the function, e.g.
             `let g(x)(g) = …`. */
          let is_funlet = Option.is_some(FunctionSugar.detect(pat));
          modlet_bound_vars(pat)
          |> List.filter(~f=keep)
          |> List.map(~f=name =>
               {
                 name,
                 pat: is_funlet ? pat : pat_for_bound_name(name, pat),
               }
             );
        | ModuleMod(mp, _) =>
          let pat = mpat_to_pat(mp);
          MPat.names(mp)
          |> List.filter(~f=keep)
          |> List.map(~f=name =>
               {
                 name,
                 pat: pat_for_bound_name(name, pat),
               }
             );
        | ModType(_, _)
        | ModExp(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => []
        };
      exports @ go(rest);
    };
  go(items);
};

let labeled_tuple_exp = (exports: list(value_export)): Exp.t => {
  let fields =
    exports
    |> List.map(~f=({ name, _ }) =>
         Exp.fresh(
           TupLabel(Exp.fresh(Label(name)), Exp.fresh(Var(name))),
         )
       );
  Exp.fresh(Tuple(fields));
};

let extract_ana_labels = (ana: Typ.t): list((Var.t, Typ.t)) =>
  switch (Typ.strip_wrappers(ana).term) {
  | Prod(fields) => fields |> List.filter_map(~f=Typ.match_tup_label)
  | _ => []
  };

let type_exports_type = (exports: list((Var.t, Typ.t))): Typ.t => {
  let deduped =
    List.fold_right(
      ~f=
        ((name, ty), (seen, acc)) =>
          if (List.mem(seen, name, ~equal=String.equal)) {
            (seen, acc);
          } else {
            ([name, ...seen], [(name, ty), ...acc]);
          },
      ~init=([], []),
      exports,
    )
    |> snd;
  Prod(
    deduped
    |> List.map(~f=((name, ty)) =>
         TupLabel(Label(name) |> Typ.temp, ty) |> Typ.temp
       ),
  )
  |> Typ.temp;
};

let type_exports_alias_type =
    (exports: list((Var.t, Typ.t))): option(Typ.t) =>
  switch (exports) {
  | [] => None
  | _ => Some(type_exports_type(exports))
  };

/* Each type item is resolved where it is written, as statics binds it in
   the lowered body: a name shadowing one in scope is renamed, its
   definition's names refer to the latest bindings, and an unbound name is
   unknown, so no later binding outside the module can capture it. Items
   are exported under their written names, with the module's own earlier
   items expanded. */
let rec collect_type_exports =
        (ctx: Ctx.t, items: list(Mod.t)): list((Var.t, Typ.t)) =>
  items
  |> List.fold(
       ~f=
         ((ctx, locals, acc), item: Mod.t) =>
           switch (item.term) {
           | ModType(tpat, typ) =>
             switch (tpat.term) {
             | Var(written) =>
               let (ctx_self, name, bound) =
                 Typ.bind_tvar(ctx, ~name=written, tpat, Abstract);
               let def = Typ.resolve_vars(ctx_self, typ);
               let (resolved, alias_ty) =
                 switch (Typ.recursive_def(bound, def)) {
                 | Typ.Recursive(ty_rec) =>
                   let ty_rec = Typ.unbound_to_unknown(ctx, ty_rec);
                   (ty_rec, ty_rec);
                 | Typ.Plain =>
                   let def = Typ.unbound_to_unknown(ctx, def);
                   (
                     Typ.normalize(
                       ~expand=n => List.mem(locals, n, ~equal=TyVar.equal),
                       ctx,
                       def,
                     ),
                     def,
                   );
                 };
               let ctx =
                 Typ.bind_named(ctx, ~name, bound, Singleton(alias_ty));
               (
                 ctx,
                 [name, ...locals],
                 [(TyVar.written(written), resolved), ...acc],
               );
             | _ => (ctx, locals, acc)
             }
           | ModuleMod(mp, def) =>
             let rhs_exports_ty =
               switch (Exp.strip_wrappers(def).term) {
               | Module(inner_items) =>
                 collect_type_exports(ctx, inner_items)
                 |> type_exports_alias_type
               | Var(rhs)
               | Constructor(rhs, _) =>
                 switch (Ctx.lookup_tvar(ctx, TyVar.of_written(rhs))) {
                 | Some(Singleton(exports_ty)) => Some(exports_ty)
                 | _ => None
                 }
               | _ => None
               };
             switch (MPat.names(mp), rhs_exports_ty) {
             | ([name], Some(exports_ty)) =>
               let local = TyVar.of_written(name);
               let ctx =
                 Typ.extend_alias(ctx, local, MPat.rep_id(mp), exports_ty);
               (ctx, [local, ...locals], [(name, exports_ty), ...acc]);
             | _ => (ctx, locals, acc)
             };
           | _ => (ctx, locals, acc)
           },
       ~init=(ctx, [], []),
     )
  |> (((_, _, acc)) => List.rev(acc));

/* Ascribe a module `let` pattern with its expected type from the signature
   (`ana_labels`). For function shorthands (`f(x)`), annotate the function
   name (`(f : T)(x)`) rather than the whole pattern, because `Asc(f(x), T)`
   would be read by `FunctionSugar.detect` as a return-type annotation. */
let modlet_pat = (ana_labels: list((Var.t, Typ.t)), pat: Pat.t): Pat.t =>
  switch (Pat.strip_wrappers(pat).term) {
  | Var(name) =>
    switch (List.Assoc.find(ana_labels, name, ~equal=String.equal)) {
    | Some(expected_type) => Pat.fresh(Asc(pat, expected_type))
    | None => pat
    }
  | Ap(_) =>
    let rec annotate_name = (p: Pat.t): option(Pat.t) => {
      let (term, rewrap) = Pat.unwrap(p);
      switch (term) {
      | Ap(fn, arg) =>
        annotate_name(fn) |> Option.map(~f=fn => Ap(fn, arg) |> rewrap)
      | Var(name) =>
        List.Assoc.find(ana_labels, name, ~equal=String.equal)
        |> Option.map(~f=expected_type => Pat.fresh(Asc(p, expected_type)))
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | Wild
      | ExplicitNonlabel
      | Atom(_)
      | ListLit(_)
      | Constructor(_)
      | Cons(_)
      | Tuple(_)
      | Label(_)
      | TupLabel(_)
      | Parens(_)
      | Projector(_)
      | Asc(_) => None
      };
    };
    annotate_name(pat) |> Option.value(~default=pat);
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | ExplicitNonlabel
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Tuple(_)
  | Label(_)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | Asc(_) => pat
  };
};

let wrap_item =
    (~ana_labels: list((Var.t, Typ.t)), item: Mod.t, body: Exp.t): Exp.t =>
  switch (item.term) {
  | ModLet(pat, def) =>
    IdTagged.fast_copy(
      Mod.rep_id(item),
      Exp.fresh(Let(modlet_pat(ana_labels, pat), def, body)),
    )
  | ModType(tpat, typ) =>
    IdTagged.fast_copy(
      Mod.rep_id(item),
      Exp.fresh(TyAlias(tpat, typ, body)),
    )
  | ModExp(e) => Exp.fresh(Let(Pat.fresh(Wild), e, body))
  | ModuleMod(mp, def) =>
    /* A sub-module gets its declared signature as expectation too, so a
       member it lacks or defines wrongly is reported inside it. */
    IdTagged.fast_copy(
      Mod.rep_id(item),
      Exp.fresh(Let(modlet_pat(ana_labels, mpat_to_pat(mp)), def, body)),
    )
  | ModVal(x, def) =>
    IdTagged.fast_copy(
      Mod.rep_id(item),
      Exp.fresh(Let(Pat.fresh(Var(x)), def, body)),
    )
  | EmptyHole =>
    let e: Exp.t =
      IdTagged.fast_copy(Mod.rep_id(item), Exp.fresh(EmptyHole));
    Exp.fresh(Let(Pat.fresh(Wild), e, body));
  | Invalid(s) =>
    let e: Exp.t =
      IdTagged.fast_copy(Mod.rep_id(item), Exp.fresh(Invalid(s)));
    Exp.fresh(Let(Pat.fresh(Wild), e, body));
  | MultiHole(es) =>
    let e: Exp.t =
      IdTagged.fast_copy(Mod.rep_id(item), Exp.fresh(MultiHole(es)));
    Exp.fresh(Let(Pat.fresh(Wild), e, body));
  };

let lower = (~ana: option(Typ.t)=?, items: list(Mod.t)): lowered => {
  let ana_labels = Option.value_map(ana, ~default=[], ~f=extract_ana_labels);
  let value_exports = value_exports(items);
  {
    expanded:
      List.fold_right(
        ~f=wrap_item(~ana_labels),
        ~init=labeled_tuple_exp(value_exports),
        items,
      ),
    value_exports,
  };
};

/* Recursively strip ascription annotations from module patterns
   in let/tyalias expressions. */
let rec strip_module_sig_pats = (exp: Exp.t): Exp.t => {
  let (term, rewrap) = Exp.unwrap(exp);
  switch (term) {
  | Let({ term: Asc(p, _), _ }, def, body) =>
    Let(
      strip_module_sig_pats_in_pat(p),
      strip_module_sig_pats(def),
      strip_module_sig_pats(body),
    )
    |> rewrap
  | Let(p, def, body) =>
    Let(
      strip_module_sig_pats_in_pat(p),
      strip_module_sig_pats(def),
      strip_module_sig_pats(body),
    )
    |> rewrap
  | TyAlias(tpat, typ, body) =>
    TyAlias(tpat, typ, strip_module_sig_pats(body)) |> rewrap
  | Parens(inner) => Parens(strip_module_sig_pats(inner)) |> rewrap
  | _ => exp
  };
}
and strip_module_sig_pats_in_pat = (pat: Pat.t): Pat.t => {
  let (term, rewrap) = Pat.unwrap(pat);
  switch (term) {
  | Asc(inner, _) => strip_module_sig_pats_in_pat(inner)
  | Parens(inner) => Parens(strip_module_sig_pats_in_pat(inner)) |> rewrap
  | _ => pat
  };
};

/* Restores a module body's ID when it's been lost during tuple elaboration.
   Walks nested Let/TyAlias/Parens until a Tuple is found, then copies the ID. */
let rec restore_module_body_id = (~id, exp: Exp.t): Exp.t => {
  let (term, rewrap) = Exp.unwrap(exp);
  switch (term) {
  | Let(p, def, body) =>
    Let(p, def, restore_module_body_id(~id, body)) |> rewrap
  | TyAlias(tpat, typ, body) =>
    TyAlias(tpat, typ, restore_module_body_id(~id, body)) |> rewrap
  | Parens(inner) => Parens(restore_module_body_id(~id, inner)) |> rewrap
  | Tuple(_) => IdTagged.fast_copy(id, exp)
  | _ => exp
  };
};

/* Rewrite InfoExp cls for expanded module items to keep cursor inspector labels. */
let reclassify_expanded_module_items =
    (items: list(Mod.t), m: StaticsBase.Map.t) =>
  List.fold_left(
    ~f=
      (m, item: Mod.t) => {
        let ids = IdTagged.ids(item);
        let mod_cls = Cls.Mod(Mod.cls_of_term(item.term));
        switch (StaticsBase.Map.lookup_exp(IdTagged.rep_id(item), m)) {
        | Some(info) =>
          StaticsBase.Map.add_info(
            ids,
            Info.InfoExp({
              ...info,
              cls: mod_cls,
            }),
            m,
          )
        | None => m
        };
      },
    ~init=m,
    items,
  );

/* Construct module export product type from lowered value exports. `ctx`
   is the module's enclosing context: the aliases a member's context adds
   to it are the module's own. */
let module_actual_type =
    (~ctx: Ctx.t, value_exports: list(value_export), m: StaticsBase.Map.t)
    : Typ.t => {
  let fields =
    value_exports
    |> List.map(~f=({ name, pat }) => {
         let ty =
           switch (StaticsBase.Map.lookup_pat(Pat.rep_id(pat), m)) {
           | Some({ ty, ctx: pat_ctx, _ }) =>
             /* Scope escape: only module-LOCAL aliases must be inlined
                (they are unbound outside the braces); globals/builtins
                stay compact per the type-normalization invariant. */
             let local_names =
               List.filter_map(
                 ~f=
                   fun
                   | Ctx.TVarEntry({ name, _ }) => Some(name)
                   | _ => None,
                 Ctx.added_bindings(pat_ctx, ctx).entries,
               );
             Typ.normalize(
               ~expand=n => List.mem(local_names, n, ~equal=TyVar.equal),
               pat_ctx,
               ty,
             );
           | None => Typ.temp(Unknown(Internal))
           };
         TupLabel(Label(name) |> Typ.temp, ty) |> Typ.temp;
       });
  Prod(fields) |> Typ.temp;
};

/* The signature synthesized for a module body: its exported type and value
   members in source order. Value member types come from the pattern infos
   recorded while checking the lowered body. */
let module_sig_type =
    (~ctx: Ctx.t, items: list(Mod.t), m: StaticsBase.Map.t): Typ.t => {
  let shadowed = shadowed_type_names(items);
  let expand = n => List.mem(n, shadowed);
  let rec go = (ctx: Ctx.t, items: list(Mod.t), acc: list(Sig.t)) =>
    switch (items) {
    | [] => List.rev(acc)
    | [item, ...rest] =>
      switch (item.term) {
      | ModType({term: Var(name), _} as tpat, def) =>
        let def_ty =
          List.mem(name, Typ.free_vars(def))
            ? Rec(Var(name) |> TPat.fresh, def) |> Typ.temp : def;
        let ctx' = Ctx.extend_alias(ctx, name, TPat.rep_id(tpat), def_ty);
        let acc =
          type_declared_later(name, rest)
            ? acc
            : [
              Sig.item_of_member(
                TypeManifest(name, Typ.normalize(~expand, ctx, def_ty)),
              ),
              ...acc,
            ];
        go(ctx', rest, acc);
      | ModLet(_, _)
      | ModuleMod(_, _)
      | ModVal(_, _) =>
        let members =
          item_exports(item, ~later=rest)
          |> List.map(((name, pat)) => {
               let ty =
                 switch (StaticsBase.Map.lookup_pat(Pat.rep_id(pat), m)) {
                 | Some({ty, ctx: pat_ctx, _}) =>
                   Typ.normalize(~expand, pat_ctx, ty)
                 | None => Typ.temp(Unknown(Internal))
                 };
               /* A `module M = ...` item exports a `module M : S` member. */
               switch (item.term) {
               | ModuleMod(_, _) => Sig.module_item(name, ty)
               | _ => Sig.item_of_member(Val(name, ty))
               };
             });
        go(ctx, rest, List.rev_append(members, acc));
      | ModType(_, _)
      | ModExp(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => go(ctx, rest, acc)
      }
    };
  Sig(go(ctx, items, [])) |> Typ.temp;
};

/* Members the analyzed signature requires that the module does not export. */
/* The analyzed signature's items the module does not define. */
let missing_items =
    (~ana_items: option(list(Sig.t)), sig_ty: Typ.t): list(Sig.t) =>
  switch (ana_items, sig_ty.term) {
  | (Some(ana_items), Sig(items)) =>
    let have = Sig.members(items);
    ana_items
    |> List.filter(item =>
         switch (Sig.member_of_item(item)) {
         | Some(Val(x, _)) => Option.is_none(Sig.find_value(have, x))
         | Some(TypeManifest(t, _) | TypeAbstract(t)) =>
           Option.is_none(Sig.find_type(have, t))
         | None => false
         }
       );
  | _ => []
  };

let member_names = (items: list(Sig.t)): list(Var.t) => {
  let ms = Sig.members(items);
  Sig.value_names(ms) @ Sig.type_names(ms);
};

let rec mpat_has_hole = (mp: MPat.t): bool =>
  switch (mp.term) {
  | EmptyHole
  | MultiHole(_) => true
  | Asc(inner, _) => mpat_has_hole(inner)
  | Var(_)
  | Invalid(_) => false
  };

/* Whether an item has a hole where a member could be bound: a hole item, a
   hole in a binding position of a `let` pattern, or a hole module or type
   name. Holes in definitions and annotations do not count. */
let has_hole_binder = (items: list(Mod.t)): bool =>
  List.exists(
    (item: Mod.t) =>
      switch (item.term) {
      | EmptyHole
      | MultiHole(_) => true
      | ModLet(pat, _) => Pat.has_hole_binder(pat)
      | ModuleMod(mp, _) => mpat_has_hole(mp)
      | ModType({term: EmptyHole | MultiHole(_), _}, _) => true
      | ModType(_)
      | ModExp(_)
      | ModVal(_)
      | Invalid(_) => false
      },
    items,
  );

/* The module's signature with [items] appended: what the module provides
   once a hole among its items binds them. */
let assume_members = (sig_ty: Typ.t, items: list(Sig.t)): Typ.t =>
  switch (sig_ty.term) {
  | Sig(have) => {
      ...sig_ty,
      term: Sig(have @ items),
    }
  | _ => sig_ty
  };

/* Mark each exported `type T = ...` whose definition differs from the
   manifest type the analyzed signature declares for T. Definitions with
   holes are not compared, to stay gradual. The mark lands on the item's
   info: the TyAlias wrapper carries the Mod item id. Also returns the names
   marked, so the module itself is not reported a second time. */
let check_ana_type_members =
    (
      ~ana_items: option(list(Sig.t)),
      items: list(Mod.t),
      m: StaticsBase.Map.t,
    )
    : (StaticsBase.Map.t, list(Var.t)) =>
  switch (ana_items) {
  | None => (m, [])
  | Some(ana_items) =>
    let rec go = (items: list(Mod.t), m, marked) =>
      switch (items) {
      | [] => (m, List.rev(marked))
      | [item, ...rest] =>
        let (m, marked) =
          switch (item.term) {
          | ModType({term: Var(name), _}, def)
              when !type_declared_later(name, rest) =>
            switch (
              Typ.sig_project_type(ana_items, name),
              StaticsBase.Map.lookup_exp(IdTagged.rep_id(item), m),
            ) {
            | (Some(expected), Some(info))
                when
                  Typ.count_unknowns(expected) == 0
                  && Typ.count_unknowns(def) == 0
                  && !Typ.equal_up_to_aliases(info.ctx, def, expected) =>
              let mark =
                Mark.ModuleTypeMemberMismatch({
                  name,
                  expected,
                  actual: def,
                });
              /* The definition type carries the mark; the item only if the
                 type has no info of its own. */
              let m =
                switch (StaticsBase.Map.lookup_typ(IdTagged.rep_id(def), m)) {
                | Some(ti) =>
                  StaticsBase.Map.add_info(
                    IdTagged.ids(def),
                    Info.InfoTyp({
                      ...ti,
                      marks: [mark, ...ti.marks],
                      message: None,
                    }),
                    m,
                  )
                | None =>
                  StaticsBase.Map.add_info(
                    IdTagged.ids(item),
                    Info.InfoExp({
                      ...info,
                      marks: [mark, ...info.marks],
                    }),
                    m,
                  )
                };
              (m, [name, ...marked]);
            | _ => (m, marked)
            }
          | _ => (m, marked)
          };
        go(rest, m, marked);
      };
    go(items, m, []);
  };

/* Inverse of `wrap_item` over the checked chain: rebuild the module items
   with their elaborated definitions, in order. Type items have no runtime
   content (TyAlias elaborates to its body) and are dropped. The synthetic
   ascription `modlet_pat` adds to a bare variable binder is stripped; a
   `module M : S = ...` item keeps its elaborated (ascribed) binder. A
   shorthand item `let f(x) = ...` elaborates to a binding of `f`. */
let rec refold_module_elab = (items: list(Mod.t), elab: Exp.t): list(Mod.t) => {
  /* Walk the user's pattern and its elaboration together: an ascription the
     elaboration has where the user wrote a bare variable is synthetic. */
  let rec strip_synthetic_asc = (user_pat: Pat.t, p_elab: Pat.t): Pat.t => {
    let rewrap = (term: Pat.term): Pat.t => {
      ...p_elab,
      term,
    };
    let map2 = (us, es) =>
      List.length(us) == List.length(es)
        ? List.map2(strip_synthetic_asc, us, es) : es;
    switch (user_pat.term, p_elab.term) {
    | (Var(_), Asc(inner, _)) => inner
    | (Tuple(us), Tuple(es)) => rewrap(Tuple(map2(us, es)))
    | (ListLit(us), ListLit(es)) => rewrap(ListLit(map2(us, es)))
    | (Cons(u1, u2), Cons(e1, e2)) =>
      rewrap(
        Cons(strip_synthetic_asc(u1, e1), strip_synthetic_asc(u2, e2)),
      )
    | (TupLabel(_, u), TupLabel(l, e)) =>
      rewrap(TupLabel(l, strip_synthetic_asc(u, e)))
    | (Parens(u), Parens(e)) => rewrap(Parens(strip_synthetic_asc(u, e)))
    | (Projector(_, u), Projector(d, e)) =>
      rewrap(Projector(d, strip_synthetic_asc(u, e)))
    | (Ap(_, u), Ap(ctr, e)) =>
      rewrap(Ap(ctr, strip_synthetic_asc(u, e)))
    | (Asc(u, _), Asc(e, ty)) =>
      rewrap(Asc(strip_synthetic_asc(u, e), ty))
    | _ => p_elab
    };
  };
  switch (items) {
  | [] => []
  | [{term: ModType(_, _), _}, ...rest] => refold_module_elab(rest, elab)
  | [item, ...rest] =>
    switch (elab.term) {
    | Let(p, def, body) =>
      let term: Mod.term =
        switch (item.term) {
        | ModLet(user_pat, _) =>
          ModLet(
            strip_synthetic_asc(FunctionSugar.binder(user_pat), p),
            def,
          )
        | ModuleMod(mp, _) =>
          ModLet(strip_synthetic_asc(mpat_to_pat(mp), p), def)
        | ModExp(_) => ModExp(def)
        | ModVal(x, _) => ModVal(x, def)
        | ModType(_, _)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => item.term
        };
      [
        {
          ...item,
          term,
        },
        ...refold_module_elab(rest, body),
      ];
    | _ => items
    }
  };
};

/* Rebuild ModuleExp elaboration with direct def elaboration preserved. The
   binder keeps its (normalized) signature ascription: that is what seals the
   module at runtime. */
let moduleexp_elab = (~def_elab_direct: Exp.t, expanded_elab: Exp.t): Exp.t => {
  let (expanded_term, expanded_rewrap) = Exp.unwrap(expanded_elab);
  switch (expanded_term) {
  | Let(p_elab, _, body_elab) =>
    Let(p_elab, def_elab_direct, body_elab) |> expanded_rewrap
  | _ => expanded_elab
  };
};
