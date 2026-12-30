/* Like Grammar.map_any_annotation, but map_term also reaches the names in
   sums and lets us keep shared types shared. The caller chooses how long
   to remember a type. Apply [change] before descending, so builtins keep
   their numbering. */
module Exp = TermBase.Exp;
module Typ = TermBase.Typ;
module Pat = TermBase.Pat;

type type_callback =
  (TermBase.Typ.t => TermBase.Typ.t, TermBase.Typ.t) => TermBase.Typ.t;

type traversal = {
  exp: Exp.t => Exp.t,
  typ: Typ.t => Typ.t,
  any: TermBase.Any.t => TermBase.Any.t,
};

let traversal =
    (~types, ~keep_singletons=false, ~after_pat=?, ~on_any=?, change) => {
  /* A singleton tuple may be drawn by its only `=`. In that case the
     tuple and the `=` have the same ids. Keep that association only
     within this occurrence, even if another tuple is nested inside. */
  let owner = ref(None);
  let visit = (continue, node, owns_eq) => {
    let annotation = change(node.Annotated.annotation);
    let mapped = {
      ...node,
      annotation,
    };
    if (keep_singletons) {
      let outer = owner^;
      owner := owns_eq ? Some(annotation.IdTagged.IdTag.ids) : None;
      let result = continue(mapped);
      owner := outer;
      result;
    } else {
      continue(mapped);
    };
  };
  let f = (continue, node) => visit(continue, node, false);
  let f_eq = (tag: IdTagged.IdTag.t) =>
    switch (owner^) {
    | Some(ids) => IdTagged.IdTag.with_ids(tag, ids)
    | None => change(tag)
    };
  let owns = (node, eq: IdTagged.IdTag.t) =>
    keep_singletons && List.equal(Id.equal, IdTagged.ids(node), eq.ids);
  let f_typ =
    types((continue, ty: Typ.t) =>
      switch (ty.term) {
      | Prod([Labeled(eq, _, _)]) => visit(continue, ty, owns(ty, eq))
      /* Only a singleton product can own its `=`. */
      | _ => f(continue, ty)
      }
    );
  let drv = DrvGrammar.map_any_annotation(change);
  let f_any = (continue, any: TermBase.Any.t) => {
    Option.iter(on_any, ~f=f => f(any));
    switch (any) {
    | Drv(d) => Grammar.Drv(drv(d))
    /* The core sorts have their own callbacks. */
    | Exp(_)
    | Pat(_)
    | Typ(_)
    | TPat(_)
    | Rul(_)
    | Mod(_)
    | Sig(_)
    | MPat(_)
    | Label(_)
    | Any () => continue(any)
    };
  };
  let apply = (map_term, f_exp, f_pat, node) =>
    map_term(
      ~f_exp=?Some(f_exp),
      ~f_pat=?Some(f_pat),
      ~f_typ=?Some(f_typ),
      ~f_tpat=?Some(f),
      ~f_rul=?Some(f),
      ~f_mod=?Some(f),
      ~f_sig=?Some(f),
      ~f_mpat=?Some(f),
      ~f_label=?Some(f),
      ~f_eq=?Some(f_eq),
      ~f_any=?Some(f_any),
      node,
    );
  /* map_term leaves derivations, cached constructor types and captured
     environments to the caller. Keep the shared tails of all the
     environments in this walk, including those of captured functions. */
  let envs = ObjectTable.create();
  let rec exp = e => apply(Exp.map_term, f_exp, f_pat, e)
  and typ = t => apply(Typ.map_term, f_exp, f_pat, t)
  and environment = env => Environment.map(~memo=envs, exp, env)
  and f_exp = (continue, e: Exp.t): Exp.t => {
    let e =
      switch (e.term) {
      | Tuple([Labeled(eq, _, _)]) => visit(continue, e, owns(e, eq))
      /* Only a singleton tuple can own its `=`. All forms are checked below. */
      | _ => f(continue, e)
      };
    switch (e.term) {
    | Constructor(c, Some(Some(t))) => {
        ...e,
        term: Constructor(c, Some(Some(typ(t)))),
      }
    | DrvQuote(d, sort) => {
        ...e,
        term: DrvQuote(drv(d), sort),
      }
    | Closure(env, body) => {
        ...e,
        term: Closure(environment(env), body),
      }
    | FixF(p, body, Some(env)) => {
        ...e,
        term: FixF(p, body, Some(environment(env))),
      }
    /* All fields of these were handled by continue. They are listed so that
       a new form is asked whether map_term leaves something of it out. */
    | FixF(_, _, None)
    | Constructor(_, None | Some(None))
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | LivelitName(_)
    | ListLit(_)
    | Fun(_)
    | TypFun(_)
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
    | Var(_)
    | Let(_)
    | Theorem(_)
    | ProofObject(_)
    | Forall(_)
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
    | Parens(_)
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
    | ModuleExp(_) => e
    };
  }
  and f_pat = (continue, original: Pat.t): Pat.t => {
    let p =
      switch (original.term) {
      | Tuple([Labeled(eq, _, _)]) =>
        visit(continue, original, owns(original, eq))
      /* Only a singleton tuple can own its `=`. All forms are checked below. */
      | _ => f(continue, original)
      };
    let p: Pat.t =
      switch (p.term) {
      | Constructor(c, Some(Some(t))) => {
          ...p,
          term: Constructor(c, Some(Some(typ(t)))),
        }
      /* As in f_exp. */
      | Constructor(_, None | Some(None))
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | Wild
      | Atom(_)
      | ListLit(_)
      | Cons(_)
      | Var(_)
      | Tuple(_)
      | LabelLit(_)
      | Parens(_)
      | Projector(_)
      | Ap(_)
      | Asc(_) => p
      };
    switch (after_pat) {
    | Some(after) => after(~original, p)
    | None => p
    };
  };
  {
    exp,
    typ,
    any: apply(TermBase.Any.map_term, f_exp, f_pat),
  };
};

let exp = (~types, ~after_pat=?, change, e) =>
  traversal(~types, ~after_pat?, change).exp(e);

let typ = (~types, ~keep_singletons=false, ~after_pat=?, change, ty) =>
  traversal(~types, ~keep_singletons, ~after_pat?, change).typ(ty);

let iter = (~types, ~on_any=?, note, any) => {
  let keep = tag => {
    note(tag);
    tag;
  };
  ignore(traversal(~types, ~on_any?, keep).any(any): TermBase.Any.t);
};
