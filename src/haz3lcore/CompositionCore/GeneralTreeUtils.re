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
    | InfoPat(_)
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoLabel(_)
    | InfoMod(_)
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

let rec var_names_of_pat = (pat: Pat.t): list(string) => {
  switch (pat.term) {
  | Var(name) => [name]
  | Ap(pat1, pat2)
  | Cons(pat1, pat2) => var_names_of_pat(pat1) @ var_names_of_pat(pat2)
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

/* The body of a let, type alias or module expression, after the pattern and
   definition if it is a let; None for any other expression. */
let binding_parts = (e: Exp.t): option((option((Pat.t, Exp.t)), Exp.t)) =>
  switch (Exp.term_of(e)) {
  | Let(p, def, body) => Some((Some((p, def)), body))
  | TyAlias(_, _, body)
  | ModuleExp(_, _, body) => Some((None, body))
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
  | Module(_) => None
  };

/** Returns the uses, within a let/type alias/module expression, of the names
    it binds: the variables free in its body but not free in the whole
    expression (a set difference of the two co-contexts' uses).

    After a pattern edit, the post-edit [[Let]]'s [[co_ctx]] can already treat
    stale body spellings (old pattern name) as outer/free, so they would wrongly
    be dropped by that set difference. So the whole-expression [[co_ctx]] is
    taken from the pre-edit [[Let]], while the body is taken from the post-edit
    term and resolved in the current [[info_map]]. When nothing was edited, pass
    the same info for both. */
let get_refs_to_after_pattern_edit =
    (
      ~pre_edit_let_info: Info.t,
      ~post_edit_let_info: Info.t,
      info_map: Id.Map.t(Info.t),
    )
    : VarMap.t_(list(CoCtx.entry)) => {
  let exp_to_info = (term: Exp.t): Info.t => exp_to_info(term, info_map);
  switch (pre_edit_let_info, post_edit_let_info) {
  | (InfoExp(pre_let), InfoExp(term_after)) =>
    let entire_coctx = pre_let.co_ctx;
    let (post_let_parts, body) =
      switch (binding_parts(term_after.user_term)) {
      | Some(parts) => parts
      | None =>
        raise(
          Failure(
            "Current node is not a let, type alias, or module expression",
          ),
        )
      };
    let body_coctx =
      switch (exp_to_info(body)) {
      | InfoExp({ co_ctx, _ }) => co_ctx
      | InfoDrv(_)
      | InfoPat(_)
      | InfoTyp(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoMPat(_)
      | InfoLabel(_)
      | Secondary(_) =>
        raise(Failure("Body of let/type alias/module is not an expression"))
      };
    /* Fn-sugar (`let f(x) = def`) scopes f AND the params over the def (it
       desugars to a recursive `let f = fun x -> def`), so recursive calls
       and param uses live in the def's co_ctx; over the body only f is
       bound. Applied only when old and new patterns are both sugar — for
       plain lets the pattern does not scope over the def. Note the
       whole-let co_ctx unions in the def's co_ctx unfiltered, so for
       recursive bindings the entire_coctx filter below would wrongly drop
       the body's refs to f. */
    let sugar_head_name = (p: Pat.t): option(string) =>
      switch (FunctionSugar.detect(p)) {
      | Some((f_name, _, _)) =>
        switch (Pat.term_of(f_name)) {
        | Var(n) => Some(n)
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
        | Asc(_) => None
        }
      | None => None
      };
    let sugar_edit = {
      open OptUtil.Syntax;
      let* (pre_let_parts, _) = binding_parts(pre_let.user_term);
      let* (p_old, _) = pre_let_parts;
      let* (p_new, def) = post_let_parts;
      let* head_name = sugar_head_name(p_old);
      let+ _ = FunctionSugar.detect(p_new);
      (p_old, head_name, def);
    };
    switch (sugar_edit) {
    | Some((p_old, head_name, def)) =>
      let old_names = var_names_of_pat(p_old);
      let def_refs =
        switch (exp_to_info(def)) {
        | InfoExp({ co_ctx, _ }) =>
          VarMap.filter(
            ((n, _)) => List.mem(old_names, n, ~equal=Poly.equal),
            co_ctx.uses,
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
          ((n, _)) => String.equal(n, head_name),
          body_coctx.uses,
        );
      def_refs @ body_refs;
    | None =>
      VarMap.filter(
        ((var_name, _)) => !CoCtx.contains(entire_coctx, var_name),
        body_coctx.uses,
      )
    };
  | (
      InfoDrv(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoMod(_) |
      InfoSig(_) |
      InfoMPat(_) |
      InfoLabel(_) |
      Secondary(_),
      _,
    )
  | (
      InfoExp(_),
      InfoDrv(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoMod(_) |
      InfoSig(_) |
      InfoMPat(_) |
      InfoLabel(_) |
      Secondary(_),
    ) =>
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
    (
      z: Zipper.t,
      uses: VarMap.t_(list(CoCtx.entry)),
      old_name: string,
      new_name: string,
    )
    : Zipper.t => {
  /*
   Rewrites the given use sites of old_name to new_name.
   */
  // Iterate through all variables in the uses map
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
                  Parser.to_zipper(~root=Exp, ~zipper_init=z', new_name)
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
    uses,
  );
};

let update_use_sites_of_pat =
    (
      ~z: Zipper.t,
      ~uses: VarMap.t_(list(CoCtx.entry)),
      ~old_names: list(string),
      ~new_names: list(string),
    )
    : Zipper.t =>
  /*
   Rewrites the given use sites of each old name to the corresponding new name.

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
          update_use_sites_of_var(acc_z, uses, old_name, new_name),
      ~init=z,
      pairs,
    )
  };
