/* Module-related helper functions used during statics/elaboration. */

/* A type a module exports: its name, its type, and the id of the
   declaration that binds it (where jump-to-definition and var-highlight
   on `M.T` land). */
type type_export = {
  name: Var.t,
  typ: Typ.t,
  binding_id: Id.t,
};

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
      Pat.fresh(Asc(mpat_to_pat(inner), Typ.desugar_sig(Ctx.empty, typ))),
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

/* Funlet members (`let f(x) = e`) bind only the head var; Pat.bound_vars
   descends an Ap pattern's ARGUMENT (right for constructor patterns,
   wrong here — it would export the parameters instead of the function). */
let modlet_bound_vars = (pat: Pat.t): list(Var.t) =>
  switch (FunctionSugar.detect(pat)) {
  | Some((f_name, _, _)) => Pat.bound_vars(f_name)
  | None => Pat.bound_vars(pat)
  };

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

/* The labeled tuple of a module's type exports, the last of each name
   winning. Each label carries its declaration's id, so var-highlight on
   the label of `M.T` can find where `T` is bound. */
let type_exports_type = (exports: list(type_export)): Typ.t => {
  let deduped =
    List.fold_right(
      ~f=
        (export: type_export, (seen, acc)) =>
          List.mem(seen, export.name, ~equal=String.equal)
            ? (seen, acc) : ([export.name, ...seen], [export, ...acc]),
      ~init=([], []),
      exports,
    )
    |> snd;
  Prod(
    deduped
    |> List.map(~f=({ name, typ, binding_id }) =>
         TupLabel(
           IdTagged.mk_internal([binding_id], Label(name): Typ.term),
           typ,
         )
         |> Typ.temp
       ),
  )
  |> Typ.temp;
};

let type_exports_alias_type = (exports: list(type_export)): option(Typ.t) =>
  switch (exports) {
  | [] => None
  | _ => Some(type_exports_type(exports))
  };

/* Whether the module literal [def] of the item `module mp = def` is
   quantified, by [mp]'s signature. */
let quantifies_module = (ctx: Ctx.t, mp: MPat.t, def: Exp.t): bool =>
  switch (
    ImplicitQuantification.quantify_let_pat(~ctx, mpat_to_pat(mp)).term
  ) {
  | Asc(_, signature) =>
    ImplicitQuantification.quantifies_module(
      ~ctx,
      ~ana=Typ.resolve_vars(ctx, signature),
      def,
    )
  | Var(_)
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
  | Ap(_)
  | Parens(_)
  | Projector(_) => false
  };

/* Each type item is resolved where it is written, as statics binds it in
   the lowered body: a name shadowing one in scope is renamed, its
   definition's names refer to the latest bindings, and an unbound name is
   unknown, so no later binding outside the module can capture it. Items
   are exported under their written names, with the module's own earlier
   items expanded. */
let rec collect_type_exports =
        (ctx: Ctx.t, items: list(Mod.t)): list(type_export) =>
  items
  |> List.fold(
       ~f=
         ((ctx, locals, acc), item: Mod.t) =>
           switch (item.term) {
           | ModType(tpat, typ) =>
             /* As for `type` in an expression (Statics' TyAlias), a
                parameterized alias `type T(a, b) = body` stands for the
                type function `abs a, b -> body`. */
             let tpat' = TPat.unwrap_parens(tpat);
             let alias =
               switch (tpat'.term) {
               | Var(written) => Some((written, tpat', []))
               | Param(head, params) =>
                 let head = TPat.unwrap_parens(head);
                 switch (TPat.head_name_of(head)) {
                 | Some(written) => Some((written, head, params))
                 | None => None
                 };
               | Tuple(_)
               | Parens(_)
               | Invalid(_)
               | EmptyHole
               | MultiHole(_) => None
               };
             switch (alias) {
             | Some((written, head_tpat, params)) =>
               let binding_id = TPat.rep_id(head_tpat);
               let (ctx_self, name, bound) =
                 Typ.bind_tvar(
                   ctx,
                   ~name=written,
                   ~typ_kind=TypKind.of_param_count(List.length(params)),
                   head_tpat,
                   Abstract,
                 );
               let (ctx_for_typ, rev_bound_params) =
                 List.fold_left(
                   params,
                   ~init=(ctx_self, []),
                   ~f=((ctx, acc), p) => {
                     let (ctx, p) =
                       Typ.bind_tpat_abstract(~skip_base=true, ctx, p);
                     (ctx, [p, ...acc]);
                   },
                 );
               let bound_params = List.rev(rev_bound_params);
               let def = Typ.resolve_vars(ctx_for_typ, typ);
               let ty_fun =
                 switch (bound_params) {
                 | [] => def
                 | [param] => TypAbs(param, def) |> Typ.temp
                 /* Two or more parameters bind as one tuple binder, matching
                    how `T(a, b)` applies them. */
                 | _ =>
                   TypAbs(TPat.fresh(Tuple(bound_params)), def) |> Typ.temp
                 };
               let kind = Kinding.kind_of_typ(ctx_self, ty_fun);
               let expand_locals =
                 Typ.normalize(
                   ~expand=n => List.mem(locals, n, ~equal=TyVar.equal),
                   ctx,
                 );
               let (resolved, alias_ty) =
                 switch (Typ.recursive_def(bound, ty_fun)) {
                 | Typ.Recursive(ty_rec) =>
                   let ty_rec = Typ.unbound_to_unknown(ctx, ty_rec);
                   (expand_locals(ty_rec), ty_rec);
                 | Typ.Plain =>
                   let ty_fun = Typ.unbound_to_unknown(ctx, ty_fun);
                   (expand_locals(ty_fun), ty_fun);
                 };
               let ctx =
                 Typ.bind_named(
                   ctx,
                   ~name,
                   ~typ_kind=kind,
                   bound,
                   Singleton(alias_ty),
                 );
               (
                 ctx,
                 [name, ...locals],
                 [
                   {
                     name: TyVar.written(written),
                     typ: resolved,
                     binding_id,
                   },
                   ...acc,
                 ],
               );
             | None => (ctx, locals, acc)
             };
           | ModuleMod(mp, def) =>
             let rhs_exports_ty =
               switch (Exp.strip_wrappers(def).term) {
               /* as for a module bound by a let (Statics' Let) */
               | Module(_) when quantifies_module(ctx, mp, def) => None
               | Module(inner_items) =>
                 collect_type_exports(ctx, inner_items)
                 |> type_exports_alias_type
               | Var(rhs)
               | Constructor(rhs, _) =>
                 switch (Ctx.lookup_tvar(ctx, TyVar.of_written(rhs))) {
                 | Some(Singleton(exports_ty)) => Some(exports_ty)
                 | Some(Abstract)
                 | None => None
                 }
               /* Only a module literal or a module's name exports type
                  aliases. Any other definition, including a form added
                  later, exports nothing unless it is handled here. */
               | _ => None
               };
             switch (MPat.names(mp), rhs_exports_ty) {
             | ([name], Some(exports_ty)) =>
               let local = TyVar.of_written(name);
               let binding_id = MPat.rep_id(mp);
               let ctx = Typ.extend_alias(ctx, local, binding_id, exports_ty);
               (
                 ctx,
                 [local, ...locals],
                 [
                   {
                     name,
                     typ: exports_ty,
                     binding_id,
                   },
                   ...acc,
                 ],
               );
             | ([_], None)
             | ([] | [_, _, ..._], _) => (ctx, locals, acc)
             };
           | ModLet(_)
           | ModExp(_)
           | Invalid(_)
           | EmptyHole
           | MultiHole(_) => (ctx, locals, acc)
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
    IdTagged.fast_copy(
      Mod.rep_id(item),
      Exp.fresh(Let(mpat_to_pat(mp), def, body)),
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

/* Post-process expanded module elaboration to hide expansion-only wrappers. */
let module_elab = (~module_exp_id: Id.t, expanded_elab: Exp.t): Exp.t =>
  expanded_elab
  |> strip_module_sig_pats
  |> restore_module_body_id(~id=module_exp_id);

/* Strip the module pattern's signature, keeping the definition checked
   by Let. Its expected type may include an implicit quantifier. */
let moduleexp_elab = (expanded_elab: Exp.t): Exp.t => {
  let (expanded_term, expanded_rewrap) = Exp.unwrap(expanded_elab);
  switch (expanded_term) {
  | Let(p_elab, def_elab, body_elab) =>
    Let(strip_module_sig_pats_in_pat(p_elab), def_elab, body_elab)
    |> expanded_rewrap
  | _ => strip_module_sig_pats(expanded_elab)
  };
};
