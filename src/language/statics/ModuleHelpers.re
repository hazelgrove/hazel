/* Module-related helper functions used during statics/elaboration. */

open StaticsTerms;
type value_export = {
  name: Var.t,
  /* Where it is bound, whose info has its type */
  binder: Id.t,
};

type lowered = {
  expanded: Exp.t,
  value_exports: list(value_export),
  type_exports: list((TypVar.t, Ty.t)),
};

/* Collect module variable references from type annotations.
   For M.T (= ProdProjection(Var("M"), Label("T"))), free_vars returns ["M"].
   We filter to names that are expression variables (not type aliases). */
let collect_module_refs_in_typ = (ctx: Ctx.t, id: Id.t, typ: Typ.t): CoCtx.t => {
  Typ.free_vars(typ)
  |> List.filter_map(~f=name =>
       switch (Var.of_string(TypVar.to_string(name))) {
       | Some(x) when Option.is_some(Ctx.lookup_var(ctx, x)) =>
         Some(CoCtx.singleton(x, id, Ty.unknown(Internal)))
       | Some(_)
       | None => None
       }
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
  | Tuple(ps) =>
    CoCtx.union(
      List.map(~f=p => collect_pat_type_refs(ctx, TupleEntry.value(p)), ps),
    )
  | ListLit(ps) => CoCtx.union(List.map(~f=collect_pat_type_refs(ctx), ps))
  | Cons(p1, p2)
  | Ap(p1, p2) =>
    CoCtx.union([
      collect_pat_type_refs(ctx, p1),
      collect_pat_type_refs(ctx, p2),
    ])
  | Parens(p)
  | Projector(_, p) => collect_pat_type_refs(ctx, p)
  | _ => CoCtx.empty
  };

/* A module pattern's binder, the name it binds with the node that binds
   it, and the signature it is ascribed, desugared, if any */
let rec mpat_binder =
        (mp: MPat.t): (option((Var.t, MPat.t)), option(Typ.t)) =>
  switch (mp.term) {
  | Var(name) => (Some((name, mp)), None)
  | Asc(inner, typ) => (
      fst(mpat_binder(inner)),
      Some(Typ.desugar_sig(Ctx.empty, typ)),
    )
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => (None, None)
  };

let rec mpat_names = (mp: MPat.t): list(Var.t) =>
  switch (mp.term) {
  | Var(name) => [name]
  | Asc(inner, _) => mpat_names(inner)
  | _ => []
  };

let single_bound_var = (p: Pat.t): option(Var.t) =>
  switch (Pat.bound_vars(p)) {
  | [name] => Some(name)
  | _ => None
  };

let rec pat_for_bound_name = (name: Var.t, pat: Pat.t): Pat.t =>
  switch (pat.term) {
  | Var(n) when Var.equal(WrittenVar.to_var(n), name) => pat
  | Asc(inner, _) => pat_for_bound_name(name, inner)
  | Tuple(entries) =>
    entries
    |> List.map(~f=TupleEntry.value)
    |> List.find(~f=p =>
         List.mem(Pat.bound_vars(p), name, ~equal=Var.equal)
       )
    |> Option.map(~f=pat_for_bound_name(name))
    |> Option.value(~default=pat)
  | ListLit(ps) =>
    ps
    |> List.find(~f=p =>
         List.mem(Pat.bound_vars(p), name, ~equal=Var.equal)
       )
    |> Option.map(~f=pat_for_bound_name(name))
    |> Option.value(~default=pat)
  | Cons(p1, p2)
  | Ap(p1, p2) =>
    if (List.mem(Pat.bound_vars(p1), name, ~equal=Var.equal)) {
      pat_for_bound_name(name, p1);
    } else if (List.mem(Pat.bound_vars(p2), name, ~equal=Var.equal)) {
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
  | ModuleMod(mp, _) => mpat_names(mp)
  | ModType(_, _)
  | ModExp(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => []
  };

let collect_later_names = (items: list(Mod.t)): list(Var.t) =>
  items |> List.map(~f=item_bound_names) |> List.concat;

let value_exports = (items: list(Mod.t)): list(value_export) => {
  let rec go = (items: list(Mod.t)): list(value_export) =>
    switch (items) {
    | [] => []
    | [item, ...rest] =>
      let later_names = collect_later_names(rest);
      let keep = name => !List.mem(later_names, name, ~equal=Var.equal);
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
                 binder:
                   Pat.rep_id(
                     is_funlet ? pat : pat_for_bound_name(name, pat),
                   ),
               }
             );
        | ModuleMod(mp, _) =>
          switch (mpat_binder(mp)) {
          | (Some((name, binder)), _) when keep(name) => [
              {
                name,
                binder: MPat.rep_id(binder),
              },
            ]
          | (Some(_) | None, _) => []
          }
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
    |> List.map(~f=({name, _}) =>
         TupleEntry.labeled(LabelName.of_var(name), Exp.reference(name))
       );
  Exp.fresh(Tuple(fields));
};

let extract_ana_labels = (ana: Ty.t): list((LabelName.t, Ty.t)) =>
  switch (ana.term) {
  | Prod(fields) => fields |> List.filter_map(~f=Ty.match_tup_label)
  | _ => []
  };

let type_exports_type = (exports: list((TypVar.t, Ty.t))): Ty.t => {
  let deduped =
    List.fold_right(
      ~f=
        ((name, ty), (seen, acc)) =>
          if (List.mem(seen, name, ~equal=TypVar.equal)) {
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
         Ty.labeled_entry(LabelName.of_typ_var(name), ty)
       ),
  )
  |> Ty.temp;
};

let type_exports_alias_type =
    (exports: list((TypVar.t, Ty.t))): option(Ty.t) =>
  switch (exports) {
  | [] => None
  | _ => Some(type_exports_type(exports))
  };

/* [elaborate] is statics' elaboration of a written type in a context */
let rec collect_type_exports =
        (
          ~elaborate: (Ctx.t, Typ.t) => Elab.Typ.t,
          ctx: Ctx.t,
          items: list(Mod.t),
        )
        : list((TypVar.t, Ty.t)) =>
  items
  |> List.fold(
       ~f=
         ((ctx, acc), item: Mod.t) =>
           switch (item.term) {
           | ModType(tpat, typ) =>
             switch (tpat.term) {
             | Var(name) =>
               let typ = elaborate(ctx, typ);
               let (resolved, alias_ty) =
                 switch (Elab.Typ.recursive_def(ctx, name, typ)) {
                 | Ty.Recursive(ty_rec) => (ty_rec, ty_rec)
                 | Ty.Plain =>
                   let typ = Elab.Typ.compute(ctx, typ);
                   let locals = List.map(~f=fst, acc);
                   (
                     Ty.normalize(
                       ~expand=n => List.mem(locals, n, ~equal=TypVar.equal),
                       ctx,
                       typ,
                     ),
                     typ,
                   );
                 };
               let ctx =
                 Ctx.extend_alias(ctx, name, TPat.rep_id(tpat), alias_ty);
               (ctx, [(name, resolved), ...acc]);
             | _ => (ctx, acc)
             }
           | ModuleMod(mp, def) =>
             let exports_of_name = name =>
               switch (Ctx.lookup_tvar(ctx, name)) {
               | Some(Singleton(exports_ty)) => Some(exports_ty)
               | _ => None
               };
             let rhs_exports_ty =
               switch (Exp.strip_wrappers(def).term) {
               | Module(inner_items) =>
                 collect_type_exports(~elaborate, ctx, inner_items)
                 |> type_exports_alias_type
               | Var(rhs) =>
                 TypVar.of_string(WrittenVar.to_string(rhs))
                 |> Option.bind(~f=exports_of_name)
               | Constructor(rhs, _) =>
                 exports_of_name(TypVar.of_constructor(rhs))
               | _ => None
               };
             switch (
               List.map(mpat_names(mp), ~f=x =>
                 TypVar.of_string(Var.to_string(x))
               ),
               rhs_exports_ty,
             ) {
             | ([Some(name)], Some(exports_ty)) =>
               let ctx =
                 Ctx.extend_alias(ctx, name, MPat.rep_id(mp), exports_ty);
               (ctx, [(name, exports_ty), ...acc]);
             | _ => (ctx, acc)
             };
           | _ => (ctx, acc)
           },
       ~init=(ctx, []),
     )
  |> snd
  |> List.rev;

/* Funlet patterns are deliberately left unascribed: Asc(f(args), member_ty)
   would be read by FunctionSugar.detect as a RETURN-type annotation. */
let modlet_pat = (ana_labels: list((LabelName.t, Ty.t)), pat: Pat.t): Pat.t =>
  switch (Pat.strip_wrappers(pat).term) {
  | Var(name) =>
    switch (
      List.find_map(ana_labels, ~f=((label, ty)) =>
        String.equal(LabelName.to_string(label), WrittenVar.to_string(name))
          ? Some(ty) : None
      )
    ) {
    | Some(expected_type) => Pat.fresh(Asc(pat, Typ.of_ty(expected_type)))
    | None => pat
    }
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Tuple(_)
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Ap(_)
  | Asc(_) => pat
  };

let wrap_item =
    (~ana_labels: list((LabelName.t, Ty.t)), item: Mod.t, body: Exp.t)
    : Exp.t =>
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
      Exp.fresh(ModuleExp(mp, def, body)),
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

/* [into] with the type exports of [def] (checked in [ctx]) bound as [name]'s,
   at [id]: [def]'s own, when it is a module, or those of the module [def]
   names */
let extend_type_exports =
    (
      ~elaborate: (Ctx.t, Typ.t) => Elab.Typ.t,
      ~ctx: Ctx.t,
      name: Var.t,
      id: Id.t,
      def: Exp.t,
      into: Ctx.t,
    )
    : Ctx.t => {
  let named_module_exports = (x: Var.t) =>
    switch (
      Option.bind(
        TypVar.of_string(Var.to_string(x)),
        ~f=Ctx.lookup_tvar(ctx),
      )
    ) {
    | Some(Singleton(exports_ty)) => Some(exports_ty)
    | _ => None
    };
  let exports_ty =
    switch (Exp.strip_wrappers(def).term) {
    | Module(items) =>
      collect_type_exports(~elaborate, ctx, items) |> type_exports_alias_type
    | Var(x) => named_module_exports(WrittenVar.to_var(x))
    | Constructor(c, _)
        when Option.is_some(Ctx.lookup_var(ctx, Var.of_constructor(c))) =>
      named_module_exports(Var.of_constructor(c))
    | _ => None
    };
  switch (TypVar.of_string(Var.to_string(name)), exports_ty) {
  | (Some(type_name), Some(exports_ty)) =>
    Ctx.extend_alias(into, type_name, id, exports_ty)
  | _ => into
  };
};

/* [ctx] with the module [name] bound at [id] to [ty], and its type
   exports */
let extend_module =
    (
      ~elaborate: (Ctx.t, Typ.t) => Elab.Typ.t,
      ctx: Ctx.t,
      name: Var.t,
      id: Id.t,
      ty: Ty.t,
      def: Exp.t,
    )
    : Ctx.t =>
  Ctx.extend(
    ctx,
    VarEntry({
      name,
      id,
      typ: ty,
      custom_statics: None,
    }),
  )
  |> extend_type_exports(~elaborate, ~ctx, name, id, def);

let lower =
    (
      ~elaborate: (Ctx.t, Typ.t) => Elab.Typ.t,
      ~ctx: Ctx.t,
      ~ana: option(Ty.t)=?,
      items: list(Mod.t),
    )
    : lowered => {
  let ana_labels =
    switch (ana) {
    | Some(ana) => extract_ana_labels(ana)
    | None => []
    };
  let value_exports = value_exports(items);
  {
    expanded:
      List.fold_right(
        ~f=wrap_item(~ana_labels),
        ~init=labeled_tuple_exp(value_exports),
        items,
      ),
    value_exports,
    type_exports: collect_type_exports(~elaborate, ctx, items),
  };
};

/* Recursively strip ascription annotations from module patterns
   in let/tyalias expressions. */
let rec strip_module_sig_pats = (exp: Elab.Exp.t): Elab.Exp.t => {
  let (term, rewrap) = Elab.Exp.unwrap(exp);
  switch (term) {
  | Let({term: Asc(p, _), _}, def, body) =>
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
and strip_module_sig_pats_in_pat = (pat: Elab.Pat.t): Elab.Pat.t => {
  let (term, rewrap) = Elab.Pat.unwrap(pat);
  switch (term) {
  | Asc(inner, _) => strip_module_sig_pats_in_pat(inner)
  | Parens(inner) => Parens(strip_module_sig_pats_in_pat(inner)) |> rewrap
  | _ => pat
  };
};

/* Restores a module body's ID when it's been lost during tuple elaboration.
   Walks nested Let/TyAlias/Parens until a Tuple is found, then copies the ID. */
let rec restore_module_body_id = (~id, exp: Elab.Exp.t): Elab.Exp.t => {
  let (term, rewrap) = Elab.Exp.unwrap(exp);
  switch (term) {
  | Let(p, def, body) =>
    Let(p, def, restore_module_body_id(~id, body)) |> rewrap
  | TyAlias(tpat, typ, body) =>
    TyAlias(tpat, typ, restore_module_body_id(~id, body)) |> rewrap
  | Parens(inner) => Parens(restore_module_body_id(~id, inner)) |> rewrap
  | Tuple(_) => IdTagged.Internal.fast_copy(id, exp)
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

/* Construct module export product type from lowered value exports. */
let module_actual_type =
    (
      ~local_names: list(TypVar.t),
      value_exports: list(value_export),
      m: StaticsBase.Map.t,
    )
    : Ty.t => {
  let fields =
    value_exports
    |> List.map(~f=({name, binder}) => {
         let label = LabelName.of_var(name);
         let binder_ty =
           switch (StaticsBase.Map.lookup(binder, m)) {
           | Some(InfoPat({ty, ctx, _}))
           | Some(InfoMPat({ty, ctx, _})) => Some((ty, ctx))
           | Some(
               InfoExp(_) | InfoTyp(_) | InfoTPat(_) | InfoMod(_) | InfoSig(_) |
               InfoDrv(_) |
               InfoLabel(_) |
               Secondary(_),
             )
           | None => None
           };
         let ty =
           switch (binder_ty) {
           | Some((ty, pat_ctx)) =>
             /* Scope escape: only module-LOCAL aliases must be inlined
                (they are unbound outside the braces); globals/builtins
                stay compact per the type-normalization invariant. */
             Ty.normalize(
               ~expand=n => List.mem(local_names, n, ~equal=TypVar.equal),
               pat_ctx,
               ty,
             )
           | None => Ty.unknown(Internal)
           };
         Ty.labeled_entry(label, ty);
       });
  Ty.temp(Prod(fields));
};

/* Post-process expanded module elaboration to hide expansion-only wrappers. */
let module_elab =
    (~module_exp_id: Id.t, expanded_elab: Elab.Exp.t): Elab.Exp.t =>
  expanded_elab
  |> strip_module_sig_pats
  |> restore_module_body_id(~id=module_exp_id);
