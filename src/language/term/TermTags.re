/* Like Grammar.map_any_annotation, but map_term also reaches the names in
   sums and lets us keep shared types shared. The caller chooses how long
   to remember a type. Apply [change] before descending, so builtins keep
   their numbering. */
module Exp = TermBase.Exp;
module Typ = TermBase.Typ;

type type_callback =
  (TermBase.Typ.t => TermBase.Typ.t, TermBase.Typ.t) => TermBase.Typ.t;

type traversal = {
  exp: Exp.t => Exp.t,
  typ: Typ.t => Typ.t,
  any: TermBase.Any.t => TermBase.Any.t,
};

type action =
  | Change(IdTagged.IdTag.t => IdTagged.IdTag.t)
  | Observe(IdTagged.IdTag.t => unit);

let new_id = (tag: IdTagged.IdTag.t) =>
  switch (tag.ids) {
  | [id, ..._] when Id.is_implicit(id) => Id.mk_implicit()
  | [_, ..._]
  | [] => Id.mk()
  };
let fresh = tag => IdTagged.IdTag.copy_value(tag, [new_id(tag)]);

let traversal =
    (
      ~types,
      ~keep_singletons=false,
      ~value=false,
      ~syntax_only=false,
      ~types_memoized=false,
      ~env_memo=?,
      ~on_any=?,
      action,
    ) => {
  let read_only =
    switch (action) {
    | Observe(_) => true
    | Change(_) => false
    };
  let change =
    switch (action) {
    | Change(change) => change
    | Observe(note) => (
        tag => {
          note(tag);
          tag;
        }
      )
    };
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
  let f:
    'a.
    (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) => IdTagged.t('a)
   =
    switch (action) {
    | Observe(note) => (
        (continue, node) => {
          note(node.Annotated.annotation);
          continue(node);
        }
      )
    | Change(change) =>
      if (keep_singletons) {
        ((continue, node) => visit(continue, node, false));
      } else {
        (
          (continue, node) =>
            continue({
              ...node,
              Annotated.annotation: change(node.Annotated.annotation),
            })
        );
      }
    };
  /* A selection in a copied function still names the original
     parameter. A cast can likewise rely on two holes being copies
     of one written item. As for an inserted binder, keep that
     place beside the new occurrence id. */
  let at_place = (continue, original) => {
    let ids =
      switch (IdTagged.place(original)) {
      | None => [new_id(original.annotation)]
      | Some(place) => [Id.mk_implicit(), place]
      };
    continue({
      ...original,
      annotation: IdTagged.IdTag.copy_value(original.annotation, ids),
    });
  };
  let fresh_mpat = (continue, original: MPat.t) =>
    switch (original.term) {
    | Var(_) => at_place(continue, original)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Arguments(_, _)
    | TypeParams(_, _)
    | Asc(_, _) => f(continue, original)
    };
  let fresh_mod = (continue, item: Mod.t) =>
    switch (item.term) {
    | ModVal(_) => at_place(continue, item)
    | ModType({ term: Var(_), _ } as binder, _) =>
      /* A type member's label stays literal. Its uses in annotations
         still refer to the place where that label was declared. */
      let copied: Mod.t = f(continue, item);
      switch (copied.term) {
      | ModType(_, def) => {
          ...copied,
          term: ModType(at_place(Fn.id, binder), def),
        }
      /* Refreshing annotations preserves the outer constructor, so a
         copy of a ModType cannot be any other kind of item. */
      | _ => assert(false)
      };
    | ModType(
        {
          term:
            Invalid(_) | EmptyHole | MultiHole(_) | Param(_) | Tuple(_) |
            Parens(_),
          _,
        },
        _,
      )
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | ModLet(_, _)
    | ModExp(_)
    | ModuleMod(_, _)
    | ModRenamed(_, _, _) => f(continue, item)
    };
  let f_sig = (continue, item: Sig.t) =>
    if (!Sig.is_hole(item)) {
      f(continue, item);
    } else if (value) {
      at_place(continue, item);
    } else {
      let copy: Sig.t = f(continue, item);
      /* A cast can use a temporary type before its ids are replaced. */
      switch (IdTagged.place(item)) {
      | Some(site) when IdTagged.is_temp(copy) => {
          ...copy,
          annotation: {
            ...copy.annotation,
            ids: [Id.invalid, site],
          },
        }
      | _ => copy
      };
    };
  /* A misplaced pattern and its theorem name share the same tiles. Keep
     that link when freshening each occurrence of the result. */
  let fresh_hyp = (continue, h: Hyp.t) => {
    let copy: Hyp.t = continue(h);
    switch (h.term, copy.term) {
    | (MultiHole([Pat(p)]), MultiHole([Pat(q)]))
        when Id.equal(Hyp.rep_id(h), Pat.rep_id(p)) =>
      IdTagged.fast_copy(Pat.rep_id(q), copy)
    | _ => {
        ...copy,
        annotation: fresh(h.annotation),
      }
    };
  };

  let f_eq =
    if (keep_singletons) {
      (tag: IdTagged.IdTag.t) =>
        switch (owner^) {
        | Some(ids) => IdTagged.IdTag.with_ids(tag, ids)
        | None => change(tag)
        };
    } else {
      change;
    };
  let owns = (node, eq: IdTagged.IdTag.t) =>
    keep_singletons && List.equal(Id.equal, IdTagged.ids(node), eq.ids);
  let visit_type =
    types(
      if (read_only) {
        f;
      } else {
        (continue, ty: Typ.t) =>
          switch (ty.term) {
          | Prod([Labeled(eq, _, _)]) => visit(continue, ty, owns(ty, eq))
          | Sum(entries) when !List.is_empty(ty.annotation.incomplete) =>
            let copy: Typ.t = f(continue, ty);
            switch (copy.term) {
            | Sum(changed) when !List.is_empty(copy.annotation.incomplete) =>
              let incomplete =
                IdTagged.IdTag.rename_masks(
                  ConstructorMap.ids(entries),
                  ConstructorMap.ids(changed),
                  copy.annotation.incomplete,
                );
              {
                ...copy,
                annotation: {
                  ...copy.annotation,
                  incomplete,
                },
              };
            /* A value copy drops all masks. */
            | _ => copy
            };
          /* Listed so a new type form checks singleton `=` ownership and
             child masks stored on the enclosing node. */
          | Prod(_)
          | Sum(_)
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
          | Label(_)
          | Parens(_)
          | Projector(_)
          | Rec(_)
          | Poly(_)
          | ProdProjection(_)
          | ProdExtension(_)
          | Sig(_)
          | TypeMember(_)
          | Path(_) => f(continue, ty)
          };
      },
    );
  /* Printed syntax may require a new id for each occurrence. Types in
     cached constructors and captures are never printed and can stand
     for exponentially many occurrences. Share those by object even
     during a per-occurrence walk. */
  let hidden = ref(false);
  let cached = lazy(TypWalk.once_in_term(visit_type));
  let f_typ =
    if (syntax_only || types_memoized) {
      visit_type;
    } else {
      (go, t) => hidden^ ? Lazy.force(cached, go, t) : visit_type(go, t);
    };
  let runtime = (map, item) =>
    if (syntax_only) {
      item;
    } else if (types_memoized || hidden^) {
      map(item);
    } else {
      hidden := true;
      Fun.protect(~finally=() => hidden := false, () => map(item));
    };
  let drv = DrvGrammar.map_any_annotation(change);
  let f_any = (continue, any: TermBase.Any.t) => {
    switch (on_any) {
    | Some(note_any) => note_any(any)
    | None => ()
    };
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
    | Hyp(_)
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
      ~f_mod=?Some(value ? fresh_mod : f),
      ~f_sig=?Some(read_only ? f : f_sig),
      ~f_mpat=?Some(value ? fresh_mpat : f),
      ~f_hyp=?Some(value ? fresh_hyp : f),
      ~f_label=?Some(f),
      ~f_eq=?Some(f_eq),
      ~f_any=?Some(f_any),
      node,
    );
  /* map_term leaves derivations, cached constructor types and captured
     environments to the caller. Keep the shared tails of all the
     environments in this walk, including those of captured functions. */
  /* A serialized copy can carry the same environment id. Only a
     physically shared prefix has a single set of occurrences to copy. */
  let memo =
    switch (env_memo) {
    | Some(r) => r
    | None => ref(None)
    };
  let rec exp = e => apply(Exp.map_term, f_exp, f_pat, e)
  and typ = t => apply(Typ.map_term, f_exp, f_pat, t)
  and environment = env => {
    let m =
      switch (memo^) {
      | Some(m) => m
      | None =>
        let m = Environment.memo(~same=phys_equal);
        memo := Some(m);
        m;
      };
    Environment.map(~memo=m, exp, env);
  }
  and f_exp = (continue, e: Exp.t): Exp.t => {
    let e =
      if (keep_singletons) {
        switch (e.term) {
        | Tuple([Labeled(eq, _, _)]) => visit(continue, e, owns(e, eq))
        /* Only a singleton tuple can own its `=`. All forms are checked below. */
        | _ => f(continue, e)
        };
      } else {
        f(continue, e);
      };
    switch (e.term) {
    | Constructor(c, Some(Some(t))) => {
        ...e,
        term: Constructor(c, Some(Some(runtime(typ, t)))),
      }
    | DrvQuote(d, sort) => {
        ...e,
        term: DrvQuote(drv(d), sort),
      }
    | Closure(env, body) => {
        ...e,
        term: Closure(runtime(environment, env), body),
      }
    | FixF(p, body, Some(env)) => {
        ...e,
        term: FixF(p, body, Some(runtime(environment, env))),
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
  and f_pat = (continue, p: Pat.t): Pat.t => {
    let p =
      if (read_only) {
        f(continue, p);
      } else {
        switch (p.term) {
        | Tuple([Labeled(eq, _, _)]) => visit(continue, p, owns(p, eq))
        /* Only a singleton tuple can own its `=`. All forms are checked below. */
        | Var(_) =>
          MPat.map_name(value ? at_place(continue) : f(continue), p)
        | _ =>
          let copy = f(continue, p);
          value ? Pat.keep_inserted_cast(~original=p, copy) : copy;
        };
      };
    switch (p.term) {
    | Constructor(c, Some(Some(t))) => {
        ...p,
        term: Constructor(c, Some(Some(runtime(typ, t)))),
      }
    /* As in f_exp. */
    | Constructor(_, None | Some(None))
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Qualified(_)
    | TypeParams(_)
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
  };
  {
    exp,
    typ,
    any: apply(TermBase.Any.map_term, f_exp, f_pat),
  };
};

let exp = (~types, change, e) => traversal(~types, Change(change)).exp(e);

let typ = (~types, ~keep_singletons=false, change, ty) =>
  traversal(~types, ~keep_singletons, Change(change)).typ(ty);

let typ_by_object = change => {
  /* VALID for good: [change] depends on the tag alone, and the table
     holds no type that nothing else does. Environment copies stay
     scoped to a single call so captured environments are never pinned. */
  let table = ObjectTable.create();
  let types = (f, continue, ty) =>
    ObjectTable.find_or_add(table, ty, () => f(continue, ty));
  let env_memo = ref(None);
  let run =
    traversal(~types, ~types_memoized=true, ~env_memo, Change(change)).typ;
  ty =>
    switch (ObjectTable.find(table, ty)) {
    | Some(found) => found
    | None =>
      let result =
        try(run(ty)) {
        | exn =>
          env_memo := None;
          raise(exn);
        };
      if (Option.is_some(env_memo^)) {
        env_memo := None;
      };
      result;
    };
};

let iter = (~types, ~syntax_only=?, ~on_any=?, note, any) =>
  ignore(
    traversal(~types, ~syntax_only?, ~on_any?, Observe(note)).any(any): TermBase.Any.t,
  );

let copy_exp = e =>
  traversal(~types=TypWalk.once_in_term, ~value=true, Change(fresh)).exp(e);
let copy_typ = ty =>
  traversal(~types=TypWalk.once, ~value=true, Change(fresh)).typ(ty);
