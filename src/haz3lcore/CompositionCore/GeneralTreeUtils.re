open Util;
open Language;
open Language.Statics;
open HighLevelNodeMap.Utils;

/* The infos of the wanted parts of a binding, out of those of the program. A
   part is not checked again by itself: what it means can depend on where it
   stands. A function's name in `let f(x) = …` is no constructor pattern, and
   the definition in `let id : a -> a = fun (x : a) -> x` is checked in the
   `typfun` that its annotation puts around it. */
let subtree_of =
    (
      ~info: Info.t,
      ~orig_info_map: Id.Map.t(Info.t),
      ~of_pat: bool,
      ~of_def: bool,
      ~of_body: bool,
    )
    : Statics.Map.t => {
  let no_binding = () =>
    raise(
      Failure(
        "UNIMPLEMENTED_NODE_TYPE: Only let, type alias, and module expressions are currently supported as nodes",
      ),
    );
  let (pat, def, body) =
    switch (info) {
    | InfoExp({ user_term, _ }) =>
      switch (Exp.term_of(user_term)) {
      | Let(pat, def, body) => (
          Pat.rep_id(pat),
          Exp.rep_id(def),
          Exp.rep_id(body),
        )
      | TyAlias(tpat, def, body) => (
          TPat.rep_id(tpat),
          Typ.rep_id(def),
          Exp.rep_id(body),
        )
      | ModuleExp(mpat, def, body) => (
          MPat.rep_id(mpat),
          Exp.rep_id(def),
          Exp.rep_id(body),
        )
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
      | Module(_) => no_binding()
      }
    | InfoMod({ user_term: item, _ }) =>
      /* A module item has no body. An item is checked as part of its module. */
      let id = part =>
        Option.value_map(part, ~default=Id.invalid, ~f=Any.rep_id);
      (id(Mod.pat(item)), id(Mod.def(item)), Id.invalid);
    | InfoPat(_)
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoLabel(_)
    | InfoSig(_)
    | InfoMPat(_)
    | InfoDrv(_)
    | Secondary(_) => raise(Failure("Current node is not an expression"))
    };
  let roots =
    (of_pat ? [pat] : []) @ (of_def ? [def] : []) @ (of_body ? [body] : []);
  let is_root = List.mem(roots, ~equal=Id.equal);
  Id.Map.filteri(orig_info_map, ~f=(~key as id, ~data as part) =>
    is_root(id) || List.exists(Info.ancestors_of(part), ~f=is_root)
  );
};

let get_refs_to = (curr: Info.t, info_map: Id.Map.t(Info.t)): CoCtx.t => {
  /*
   Returns the CoCtx containing exclusively references to the given let/tyalis expression
   */

  let exp_to_info = (term: Exp.t): Info.t => exp_to_info(term, info_map);

  switch (curr) {
  | InfoExp(info) =>
    let entire_coctx = info.co_ctx;
    let body_coctx =
      switch (Exp.term_of(info.user_term)) {
      | Let(_, _, body)
      | TyAlias(_, _, body)
      | ModuleExp(_, _, body) =>
        switch (exp_to_info(body)) {
        | InfoExp({ co_ctx, _ }) => co_ctx
        | _ =>
          raise(
            Failure("Body of let/type alias/module is not an expression"),
          )
        }
      | _ =>
        raise(
          Failure(
            "Current node is not a let, type alias, or module expression",
          ),
        )
      };
    // Find variables that appear in body_coctx but not in entire_coctx
    // Effectively takes the set difference of body_coctx and entire_coctx
    VarMap.filter(
      ((var_name, _)) => !VarMap.contains(entire_coctx, var_name),
      body_coctx,
    );
  | InfoMod({ co_ctx, scope_co_ctx, _ }) =>
    VarMap.filter(
      ((var_name, _)) => !VarMap.contains(co_ctx, var_name),
      scope_co_ctx,
    )
  | _ =>
    raise(
      Failure("Current node is not a let, type alias, or module expression"),
    )
  };
};

let rec var_names_of_pat = (pat: Pat.t): list(string) => {
  switch (pat.term) {
  | Var(name) => [name]
  | Ap(pat1, pat2)
  | Cons(pat1, pat2) => var_names_of_pat(pat1) @ var_names_of_pat(pat2)
  | TypeParams(pat, _)
  | Parens(pat)
  | Asc(pat, _) => var_names_of_pat(pat)
  | ListLit(pats) => List.concat_map(~f=var_names_of_pat, pats)
  | Tuple(entries) =>
    List.concat_map(
      ~f=entry => var_names_of_pat(TupleEntry.value(entry)),
      entries,
    )
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | Constructor(_, _)
  | LabelLit(_)
  | Projector(_, _) => []
  };
};

/** After a pattern edit, the post-edit [[Let]]'s [[co_ctx]] can already treat
    stale body spellings (old pattern name) as outer/free, so they wrongly
    survive the [[entire_coctx]] filter in [[get_refs_to]]. Use the pre-edit
    [[Let]]'s [[co_ctx]] for that filter, while still taking the body from the
    post-edit term and resolving it in the current [[info_map]]. */
let get_refs_to_after_pattern_edit =
    (
      ~pre_edit_let_info: Info.t,
      ~post_edit_let_info: Info.t,
      info_map: Id.Map.t(Info.t),
    )
    : CoCtx.t => {
  let exp_to_info = (term: Exp.t): Info.t => exp_to_info(term, info_map);
  /* Fn-sugar (`let f(x) = def`) scopes f AND the params over the def (it
     desugars to a recursive `let f = fun x -> def`), so recursive calls
     and param uses live in the def's co_ctx; over the body only f is
     bound. Applied only when old and new patterns are both sugar — for
     plain lets the pattern does not scope over the def. Note the
     whole-let co_ctx unions in the def's co_ctx unfiltered, so for
     recursive bindings the pre-edit co_ctx filter below would wrongly
     drop the body's refs to f. */
  let is_sugar = (p: Pat.t) => Option.is_some(SugaredLet.detect(p));
  let refs_after_sugar_edit = (~p_old: Pat.t, ~def: Exp.t, ~body_coctx) => {
    let old_names = var_names_of_pat(p_old);
    let head_names = var_names_of_pat(SugaredLet.binder(p_old));
    let def_refs =
      switch (exp_to_info(def)) {
      | InfoExp({ co_ctx, _ }) =>
        VarMap.filter(
          ((n, _)) => List.mem(old_names, n, ~equal=String.equal),
          co_ctx,
        )
      | InfoDrv(_)
      | InfoPat(_)
      | InfoTyp(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoMPat(_)
      | InfoLabel(_)
      | Secondary(_) => []
      };
    let body_refs =
      VarMap.filter(
        ((n, _)) => List.mem(head_names, n, ~equal=String.equal),
        body_coctx,
      );
    def_refs @ body_refs;
  };
  switch (pre_edit_let_info, post_edit_let_info) {
  | (InfoExp(pre_let), InfoExp(term_after)) =>
    let entire_coctx = pre_let.co_ctx;
    let body_coctx =
      switch (Exp.term_of(term_after.user_term)) {
      | Let(_, _, body)
      | TyAlias(_, _, body)
      | ModuleExp(_, _, body) =>
        switch (exp_to_info(body)) {
        | InfoExp({ co_ctx, _ }) => co_ctx
        | _ =>
          raise(
            Failure("Body of let/type alias/module is not an expression"),
          )
        }
      | _ =>
        raise(
          Failure(
            "Current node is not a let, type alias, or module expression",
          ),
        )
      };
    switch (
      Exp.term_of(pre_let.user_term),
      Exp.term_of(term_after.user_term),
    ) {
    | (Let(p_old, _, _), Let(p_new, def, _))
        when is_sugar(p_old) && is_sugar(p_new) =>
      refs_after_sugar_edit(~p_old, ~def, ~body_coctx)
    | _ =>
      VarMap.filter(
        ((var_name, _)) => !VarMap.contains(entire_coctx, var_name),
        body_coctx,
      )
    };
  | (InfoMod(pre_item), InfoMod(item_after)) =>
    let body_coctx = item_after.scope_co_ctx;
    let unaffected = () =>
      VarMap.filter(
        ((var_name, _)) => !VarMap.contains(pre_item.co_ctx, var_name),
        body_coctx,
      );
    switch (pre_item.user_term.term) {
    | ModLet(_, p_old, _) when is_sugar(p_old) =>
      switch (item_after.user_term.term) {
      | ModLet(_, p_new, def) when is_sugar(p_new) =>
        refs_after_sugar_edit(~p_old, ~def, ~body_coctx)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | ModLet(_)
      | ModRenamed(_)
      | ModType(_)
      | ModTheorem(_)
      | ModUse(_)
      | ModFilter(_)
      | ModExp(_)
      | ModuleMod(_)
      | ModVal(_) => unaffected()
      }
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | ModLet(_)
    | ModRenamed(_)
    | ModType(_)
    | ModTheorem(_)
    | ModUse(_)
    | ModFilter(_)
    | ModExp(_)
    | ModuleMod(_)
    | ModVal(_) => unaffected()
    };
  | _ =>
    raise(
      Failure(
        "get_refs_to_after_pattern_edit: expected expression infos for both arguments",
      ),
    )
  };
};

let get_var_names_from_pat = (curr: Info.t): list(string) => {
  switch (curr) {
  | InfoPat({ user_term: term, _ }) => var_names_of_pat(term)
  | _ => raise(Failure("Pat is not a pattern"))
  };
};

/** True iff [name] occurs as an expression variable or a pattern binder
    within the subtree rooted at the term with [root_id] (per statics ancestor
    lists). Conservative capture check for renames: any occurrence in scope —
    even one already shadowed locally — counts. */
let name_occurs_within =
    (~root_id: Id.t, ~info_map: Id.Map.t(Info.t), name: string): bool => {
  Id.Map.exists(info_map, ~f=(info: Info.t) =>
    List.mem(Info.ancestors_of(info), root_id, ~equal=Poly.equal)
    && (
      switch (info) {
      | InfoExp({ user_term, _ }) =>
        switch (Exp.term_of(user_term)) {
        | Var(n) => String.equal(n, name)
        | _ => false
        }
      | InfoPat({ user_term, _ }) =>
        switch (Pat.term_of(user_term)) {
        | Var(n) => String.equal(n, name)
        | _ => false
        }
      | InfoDrv(_)
      | InfoTyp(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoMPat(_)
      | InfoLabel(_)
      | Secondary(_) => false
      }
    )
  );
};

let update_use_sites_of_var =
    (~root, z: Zipper.t, co_ctx: CoCtx.t, old_name: string, new_name: string)
    : Zipper.t => {
  /*
   Updates the use sites of the given variables in the co-context.
   */
  // Iterate through all variables in the co-context
  List.fold_left(
    ~f=
      (acc_z, (var_name, entries)) =>
        // Only update variables that match the old_name
        if (String.equal(var_name, old_name)) {
          // Iterate through all entries (IDs) for this variable
          List.fold_left(
            ~f=
              (acc_z', entry) => {
                let id = entry.CoCtx.id;
                switch (Select.tile(id, acc_z')) {
                | Some(z') =>
                  Parser.to_zipper(~root, ~zipper_init=z', new_name)
                  |> Option.value(~default=z')
                | None => acc_z'
                };
              },
            ~init=acc_z,
            entries,
          );
        } else {
          acc_z;
        },
    ~init=z,
    co_ctx,
  );
};

let update_use_sites_of_pat =
    (
      ~root,
      ~z: Zipper.t,
      ~co_ctx: CoCtx.t,
      ~old_names: list(string),
      ~new_names: list(string),
    )
    : Zipper.t =>
  /*
   Updates the use sites of the given variables in the co-context.

   When old/new bind different numbers of names (e.g. (x, y, z) -> (a, b)) we
   cannot determine which new var maps to which old var; callers must reject
   that case up front (see the Update(Pattern) arm in [[CompositionGo]]), so
   hitting it here is a hard error rather than a silent no-op.
   */
  switch (ListUtil.combine_opt(old_names, new_names)) {
  | None =>
    raise(
      Failure(
        "Cannot rewrite use sites: the old pattern binds "
        ++ string_of_int(List.length(old_names))
        ++ " name(s), the new pattern binds "
        ++ string_of_int(List.length(new_names))
        ++ ".",
      ),
    )
  | Some(pairs) =>
    List.fold_left(
      ~f=
        (acc_z, (old_name, new_name)) =>
          update_use_sites_of_var(~root, acc_z, co_ctx, old_name, new_name),
      ~init=z,
      pairs,
    )
  };
