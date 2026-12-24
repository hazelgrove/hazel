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
  /* What has the member's type: its name, or `f(x)` for a function's. */
  pat: Pat.t,
  /* Its name, where an error about it is shown. */
  name_pat: Pat.t,
};

type lowered = {
  expanded: Exp.t,
  /* In the order of the signature's members, where there is one. */
  value_exports: list(value_export),
  /* Those that the signature does not have, each with its error. */
  too_many: list((value_export, list(Mark.t))),
  /* Whether each member of the signature is there. */
  none_missing: bool,
};

/* Collect module variable references from type annotations.
   For M.T (= ProdProjection(Var("M"), Label("T"))), free_vars returns ["M"].
   It does not look inside a signature, so that is desugared first.
   We filter to names that are expression variables (not type aliases). */
let collect_module_refs_in_typ = (ctx: Ctx.t, id: Id.t, typ: Typ.t): CoCtx.t => {
  Typ.free_vars(Typ.desugar_sig(ctx, typ))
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
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Invalid(_)
  | Atom(_)
  | LabelLit(_)
  | Constructor(_)
  | Var(_) => CoCtx.empty
  };

let rec mpat_to_pat = (mp: MPat.t): Pat.t =>
  switch (mp.term) {
  | Var(name) => IdTagged.fast_copy(MPat.rep_id(mp), Pat.fresh(Var(name)))
  | Asc(inner, typ) =>
    IdTagged.fast_copy(
      MPat.rep_id(mp),
      Pat.fresh(Asc(mpat_to_pat(inner), typ)),
    )
  | EmptyHole => IdTagged.fast_copy(MPat.rep_id(mp), Pat.fresh(EmptyHole))
  | Invalid(s) =>
    IdTagged.fast_copy(MPat.rep_id(mp), Pat.fresh(Invalid(s)))
  | MultiHole(tms) =>
    IdTagged.fast_copy(MPat.rep_id(mp), Pat.fresh(MultiHole(tms)))
  };

let single_bound_var = (p: Pat.t): option(Var.t) =>
  Pat.only_binding(p) |> Option.map(~f=(b: Binding.t) => b.name);

let rec pat_for_bound_name = (name: Var.t, pat: Pat.t): Pat.t =>
  switch (pat.term) {
  | Var(n) when String.equal(n, name) => pat
  | Asc(inner, _) => pat_for_bound_name(name, inner)
  | Tuple(entries) =>
    entries
    |> List.map(~f=TupleEntry.value)
    |> List.find(~f=p =>
         List.mem(Pat.bound_vars(p), name, ~equal=String.equal)
       )
    |> Option.map(~f=pat_for_bound_name(name))
    |> Option.value(~default=pat)
  | ListLit(ps) =>
    ps
    |> List.find(~f=p =>
         List.mem(Pat.bound_vars(p), name, ~equal=String.equal)
       )
    |> Option.value_map(~default=pat, ~f=pat_for_bound_name(name))
  | Cons(p1, p2)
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
  | Var(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Invalid(_)
  | Atom(_)
  | LabelLit(_)
  | Constructor(_) => pat
  };

let modlet_bound_vars = (pat: Pat.t): list(Var.t) =>
  Pat.bound_vars(FunctionSugar.binder(pat));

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
          let funlet = FunctionSugar.detect(pat);
          modlet_bound_vars(pat)
          /* A pattern that binds a name twice has its error there. */
          |> List.stable_dedup(~compare=String.compare)
          |> List.filter(~f=keep)
          |> List.map(~f=name =>
               switch (funlet) {
               | Some((f_name, _, _)) => {
                   name,
                   pat,
                   name_pat: pat_for_bound_name(name, f_name),
                 }
               | None =>
                 let pat = pat_for_bound_name(name, pat);
                 {
                   name,
                   pat,
                   name_pat: pat,
                 };
               }
             );
        | ModuleMod(mp, _) =>
          let pat = mpat_to_pat(mp);
          MPat.names(mp)
          |> List.filter(~f=keep)
          |> List.map(~f=name => {
               let pat = pat_for_bound_name(name, pat);
               {
                 name,
                 pat,
                 name_pat: pat,
               };
             });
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
         TupleEntry.labeled(name, Exp.fresh(Var(name)))
       );
  Exp.fresh(Tuple(fields));
};

let extract_ana_labels = (ctx: Ctx.t, ana: Typ.t): list((Var.t, Typ.t)) =>
  switch (Typ.strip_wrappers(MatchedTyp.head(ctx, ana)).term) {
  | Prod(fields) => fields |> List.filter_map(~f=Typ.match_tup_label)
  /* The head of a signature is a labeled tuple; no other type has lines. */
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | TypAbs(_)
  | TypParamAp(_)
  | TypTuple(_)
  | Deferral
  | Sum(_)
  | Label(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => []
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
         Grammar.Labeled(
           IdTagged.IdTag.temp(),
           IdTagged.mk_internal([binding_id], Label(name): Label.term),
           typ,
         )
       ),
  )
  |> Typ.temp;
};

let type_exports_alias_type = (exports: list(type_export)): option(Typ.t) =>
  switch (exports) {
  | [] => None
  | _ => Some(type_exports_type(exports))
  };

/* The type the definition of the item `module mp = def` is checked against:
   [mp]'s signature, quantified as at a let, else its line in the enclosing
   module's signature, or unknown without either. */
let module_ana =
    (ctx: Ctx.t, ~ana_labels: list((Var.t, Typ.t)), mp: MPat.t): Typ.t =>
  switch (
    fst(ImplicitQuantification.quantify_pat(~ctx, mpat_to_pat(mp))).term
  ) {
  | Asc(_, signature) =>
    ImplicitQuantification.resolve_written(ctx, signature)
  | Var(name) =>
    List.Assoc.find(ana_labels, name, ~equal=String.equal)
    |> Option.value(~default=Typ.temp(Unknown(Internal)))
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Tuple(_)
  | LabelLit(_)
  | Ap(_)
  | Parens(_)
  | Projector(_) => Typ.temp(Unknown(Internal))
  };

/* [ty] with [locals], a module's own types, expanded, as their names are
   unbound outside it. Applications stay: an alias of an exported type
   brings no constructors into scope through one
   (TypeDecl.bind_constructors). */
let expand_locals = (ctx: Ctx.t, locals: list(TyVar.t), ty: Typ.t): Typ.t =>
  Typ.normalize(
    ~expand=n => List.mem(locals, n, ~equal=TyVar.equal),
    ~apply=false,
    ctx,
    ty,
  );

/* Each type item is resolved where it is written, as statics binds it in
   the lowered body: a name shadowing one in scope is renamed, its
   definition's names refer to the latest bindings, and an unbound name is
   unknown, so no later binding outside the module can capture it. Items
   are exported under their written names, with the module's own earlier
   items expanded. */
let rec collect_type_exports =
        (ctx: Ctx.t, ~ana: Typ.t, items: list(Mod.t)): list(type_export) => {
  let ana_labels = extract_ana_labels(ctx, ana);
  items
  |> List.fold(
       ~f=
         ((ctx, locals, acc), item: Mod.t) =>
           switch (item.term) {
           | ModType(tpat, typ) =>
             switch (TypeDecl.resolve(ctx, tpat, typ)) {
             | Some(decl) =>
               let typ = expand_locals(ctx, locals, decl.typ);
               (
                 TypeDecl.bind(ctx, decl),
                 [decl.name, ...locals],
                 [
                   {
                     name: TyVar.written(decl.written),
                     typ,
                     binding_id: TPat.rep_id(decl.binder),
                   },
                   ...acc,
                 ],
               );
             | None => (ctx, locals, acc)
             }
           | ModuleMod(mp, def) =>
             let rhs_exports_ty =
               definition_type_exports(
                 ctx,
                 ~ana=module_ana(ctx, ~ana_labels, mp),
                 def,
               );
             /* A later item may name the module, as a value too. */
             let ctx =
               List.fold(MPat.names(mp), ~init=ctx, ~f=(ctx, name) =>
                 Ctx.extend(
                   ctx,
                   VarEntry({
                     name,
                     id: MPat.rep_id(mp),
                     typ: Typ.temp(Unknown(Internal)),
                     custom_statics: None,
                   }),
                 )
               );
             switch (MPat.names(mp), rhs_exports_ty) {
             | ([name], Some(exports_ty)) =>
               let exports_ty = expand_locals(ctx, locals, exports_ty);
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
}
/* The type aliases that a definition [def] checked against [ana] exports to
   the name it is bound to, as one labeled tuple type: a module literal's
   own, or those of the module that [def] names. The one rule for a let and
   for a module's item. */
and definition_type_exports =
    (ctx: Ctx.t, ~ana: Typ.t, def: Exp.t): option(Typ.t) => {
  let exports_of = name =>
    switch (Ctx.lookup_tvar(ctx, TyVar.of_written(name))) {
    | Some(Singleton(exports_ty)) => Some(exports_ty)
    | Some(Abstract | Called(_))
    | None => None
    };
  switch (Exp.strip_wrappers(def).term) {
  /* Under an implicit `typfun`, a module literal exports no type aliases,
     just as under an explicit one. */
  | Module(_) when ImplicitQuantification.quantifies_module(~ctx, ~ana, def) =>
    None
  | Module(items) =>
    collect_type_exports(ctx, ~ana, items) |> type_exports_alias_type
  | Var(name) => exports_of(name)
  /* A capitalized name is a module only where a variable has it; a
     constructor may share its name with a type. */
  | Constructor(name, _) when Option.is_some(Ctx.lookup_var(ctx, name)) =>
    exports_of(name)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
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
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Parens(_)
  | Projector(_)
  | ModuleExp(_) => None
  };
};

/* Ascribe the pattern of a module item with its expected type from the signature
   (`ana_labels`). For function shorthands (`f(x)`), annotate the function
   name (`(f : T)(x)`) rather than the whole pattern, because `Asc(f(x), T)`
   would be read by `FunctionSugar.detect` as a return-type annotation. The
   ascription has an implicit id: it is nowhere in the program, and is no
   annotation of the item, which quantifies its own names
   (ImplicitQuantification.bound_here). */
let modlet_pat = (ana_labels: list((Var.t, Typ.t)), pat: Pat.t): Pat.t => {
  let ascribe = (p, expected_type): Pat.t =>
    IdTagged.mk_internal(
      [Id.derive_implicit(~salt="signature-line", Pat.rep_id(p))],
      Asc(p, expected_type): Pat.term,
    );
  switch (Pat.strip_wrappers(pat).term) {
  | Var(name) =>
    switch (List.Assoc.find(ana_labels, name, ~equal=String.equal)) {
    | Some(expected_type) => ascribe(pat, expected_type)
    | None => pat
    }
  | Ap(_)
  | Asc(_) when Option.is_some(FunctionSugar.detect(pat)) =>
    let rec annotate_name = (p: Pat.t): option(Pat.t) => {
      let (term, rewrap) = Pat.unwrap(p);
      switch (term) {
      | Ap(fn, arg) =>
        annotate_name(fn) |> Option.map(~f=fn => Ap(fn, arg) |> rewrap)
      /* the return type */
      | Asc(fn, ty) =>
        annotate_name(fn) |> Option.map(~f=fn => Asc(fn, ty) |> rewrap)
      | Var(name) =>
        List.Assoc.find(ana_labels, name, ~equal=String.equal)
        |> Option.map(~f=ascribe(p))
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | Wild
      | Atom(_)
      | ListLit(_)
      | Constructor(_)
      | Cons(_)
      | Tuple(_)
      | LabelLit(_)
      | Parens(_)
      | Projector(_) => None
      };
    };
    annotate_name(pat) |> Option.value(~default=pat);
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Tuple(_)
  | LabelLit(_)
  | Parens(_)
  | Projector(_)
  | Ap(_)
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
    IdTagged.fast_copy(
      Mod.rep_id(item),
      Exp.fresh(Let(modlet_pat(ana_labels, mpat_to_pat(mp)), def, body)),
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

/* A module's members beside those of its signature `ana`, by the rules for the
   entries of a tuple that is written out: in the signature's order, and those
   that it does not have, each with its error. */
let match_signature =
    (ctx: Ctx.t, ana: Typ.t, exports: list(value_export))
    : (list(value_export), list((value_export, list(Mark.t))), bool) =>
  switch (LabeledTupleStaticsHelpers.labels_of_ana(ctx, ana)) {
  | None => (exports, [], false)
  | Some(names) =>
    let entries =
      List.map(exports, ~f=export => TupleEntry.labeled(export.name, export));
    let expected_labels =
      LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, entries);
    let (matched, _, _) =
      LabeledTupleStaticsHelpers.match_entries(
        ctx,
        ~expected_labels,
        ana,
        entries,
      );
    let too_many =
      List.filter_map(entries, ~f=entry =>
        switch (entry) {
        | Grammar.Labeled(_, l, export) =>
          switch (
            LabeledTupleStaticsHelpers.(
              check_label(~expected_labels, ~first_labels=no_labels, l)
            )
          ) {
          | [] => None
          | marks => Some((export, marks))
          }
        | Unlabeled(_) => None
        }
      );
    let given = String.Set.of_list(List.map(exports, ~f=e => e.name));
    (
      List.map(matched, ~f=((_, entry)) => TupleEntry.value(entry)),
      too_many,
      List.for_all(names, ~f=Set.mem(given)),
    );
  };

let lower = (~ctx: Ctx.t, ~ana: Typ.t, items: list(Mod.t)): lowered => {
  let ana_labels = extract_ana_labels(ctx, ana);
  let (value_exports, too_many, none_missing) =
    match_signature(ctx, ana, value_exports(items));
  /* The signature is of the last item of each name, the one that is exported. */
  let (expanded, _) =
    List.fold_right(
      items,
      ~init=(labeled_tuple_exp(value_exports), ana_labels),
      ~f=(item, (body, ana_labels)) =>
      (
        wrap_item(~ana_labels, item, body),
        List.filter(ana_labels, ~f=((name, _)) =>
          !List.mem(item_bound_names(item), name, ~equal=String.equal)
        ),
      )
    );
  {
    expanded,
    value_exports,
    too_many,
    none_missing,
  };
};

/* The members of other types than the signature `ana` has for them, each with
   its error. `actual` is the module's type. What a pattern was ascribed with
   (modlet_pat) is of the signature's type, its definition having the error. */
let of_other_types =
    (ctx: Ctx.t, ~ana: Typ.t, ~actual: Typ.t, exports: list(value_export))
    : list((value_export, list(Mark.t))) => {
  let expected = extract_ana_labels(ctx, ana);
  let actual = extract_ana_labels(ctx, actual);
  let type_of = (labels, { name, _ }) =>
    List.Assoc.find(labels, name, ~equal=String.equal);
  List.filter_map(exports, ~f=export =>
    switch (type_of(expected, export), type_of(actual, export)) {
    | (Some(ana), Some(syn)) =>
      StaticsBase.expectation_mismatch_mark(
        ~met=Typ.meet(ctx, ana, syn),
        ana,
        syn,
      )
      |> Option.map(~f=mark => (export, [mark]))
    | (Some(_), None)
    | (None, _) => None
    }
  );
};

let mark_members =
    (members: list((value_export, list(Mark.t))), m: StaticsBase.Map.t)
    : StaticsBase.Map.t =>
  List.fold(members, ~init=m, ~f=(m, ({ name_pat, _ }, marks)) =>
    StaticsBase.append_mark_any(m, Pat(name_pat), marks)
  );

/* The name an item of a signature declares a value or a module by, and where. */
let signature_name = (item: Sig.t): option((Var.t, Any.t)) =>
  switch (item.term) {
  | SigLet(pat) =>
    Typ.sig_let_field(pat)
    |> Option.map(~f=((name, _)) =>
         (name, Grammar.Pat(pat_for_bound_name(name, pat)))
       )
  | SigModule(mp) =>
    let rec at = (mp: MPat.t): MPat.t =>
      switch (mp.term) {
      | Asc(mp, _) => at(mp)
      | Var(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => mp
      };
    Typ.sig_module_field(mp)
    |> Option.map(~f=((name, _)) => (name, Grammar.MPat(at(mp))));
  | SigType(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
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
    |> List.map(~f=({ name, pat, _ }) => {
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
         Typ.labeled_entry(name, ty);
       });
  Prod(fields) |> Typ.temp;
};

/* Post-process expanded module elaboration to hide expansion-only wrappers. */
let module_elab = (~module_exp_id: Id.t, expanded_elab: Exp.t): Exp.t =>
  expanded_elab
  |> strip_module_sig_pats
  |> restore_module_body_id(~id=module_exp_id);

/* Strip the module pattern's signature, keeping the definition checked
   by Let. Its expected type may include an implicit quantifier.
   Statics expands a module binding to a `Let` whose pattern is a name, `_`
   or either annotated (mpat_to_pat), so it elaborates to a `Let`, or to one
   that Statics' `add` ascribed because its body's type is not the expected
   one: in `module B = … in true` against an outer `B.T`, the body was
   checked where `B` is the inner module. */
let rec moduleexp_elab = (expanded_elab: Exp.t): Exp.t => {
  let (expanded_term, expanded_rewrap) = Exp.unwrap(expanded_elab);
  switch (expanded_term) {
  | Let(p_elab, def_elab, body_elab) =>
    Let(strip_module_sig_pats_in_pat(p_elab), def_elab, body_elab)
    |> expanded_rewrap
  | Asc(elab, typ) => Asc(moduleexp_elab(elab), typ) |> expanded_rewrap
  /* No module binding elaborates to these. */
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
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
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Parens(_)
  | Projector(_)
  | Module(_)
  | ModuleExp(_) => expanded_elab
  };
};

/* Whether e, an expression of a tuple type, is a module: one written out, or
   its name, which is capitalized (N or M.N) and parsed as a constructor. */
let rec names_module = (e: Exp.t): bool =>
  switch (e.term) {
  | Parens(e) => names_module(e)
  | Module(_)
  | Constructor(_) => true
  | Dot(_, { term: Label(name), _ }) =>
    String.length(name) > 0 && Char.is_uppercase(name.[0])
  /* Of any other form, its type alone does not say that it is a module. */
  | _ => false
  };
