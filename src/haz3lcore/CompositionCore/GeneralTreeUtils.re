open Util;
open Language;
open Language.Statics;
open HighLevelNodeMap.Utils;

let subtree_of =
    (
      ~info: Info.t,
      ~orig_info_map: Id.Map.t(Info.t),
      ~of_pat: bool,
      ~of_def: bool,
      ~of_body: bool,
    )
    : Statics.Map.t => {
  let map =
    switch (info) {
    | InfoExp({ user_term: term, _ }) =>
      switch (Exp.term_of(term)) {
      | Let(pat, def, body) when Option.is_some(FunctionSugar.detect(pat)) =>
        /* The surface f(args) binder is only a function definition in
           its enclosing let. Rechecking it as a standalone pattern
           incorrectly demands that f be a constructor. Reuse the
           authoritative statics for the requested surface subtrees. */
        let roots =
          (of_pat ? [Pat.rep_id(pat)] : [])
          @ (of_def ? [Exp.rep_id(def)] : [])
          @ (of_body ? [Exp.rep_id(body)] : []);
        Id.Map.filteri(orig_info_map, ~f=(~key as id, ~data as child) =>
          List.mem(roots, id, ~equal=Id.equal)
          || List.exists(roots, ~f=root =>
               List.mem(Info.ancestors_of(child), root, ~equal=Id.equal)
             )
        );
      | Let(pat, def, body) =>
        let pat_info = pat_to_pat(pat, orig_info_map);
        let def_info = exp_to_exp(def, orig_info_map);
        let body_info = exp_to_exp(body, orig_info_map);

        let pat_map =
          of_pat
            ? {
              let (_, _, m) =
                Statics.upat_to_info_map(
                  ~is_synswitch=false,
                  ~ctx=pat_info.ctx,
                  ~co_ctx=pat_info.co_ctx,
                  ~ana=pat_info.ana,
                  ~ancestors=pat_info.ancestors,
                  ~duplicate_bindings=[],
                  pat,
                  Statics.Map.empty,
                );
              m;
            }
            : Statics.Map.empty;

        let def_map =
          of_def
            ? {
              let (_, _, m) =
                Statics.uexp_to_info_map(
                  ~ctx=def_info.ctx,
                  ~ana=def_info.ana,
                  ~is_in_filter=false,
                  ~ancestors=def_info.ancestors,
                  def,
                  pat_map,
                );
              m;
            }
            : pat_map;

        let body_map =
          of_body
            ? {
              let (_, _, m) =
                Statics.uexp_to_info_map(
                  ~ctx=body_info.ctx,
                  ~ana=body_info.ana,
                  ~is_in_filter=false,
                  ~ancestors=body_info.ancestors,
                  body,
                  def_map,
                );
              m;
            }
            : def_map;

        body_map;

      | TyAlias(tpat, tdef, body) =>
        let tpat_info = tpat_to_tpat(tpat, orig_info_map);
        let tdef_info = typ_to_typ(tdef, orig_info_map);
        let body_info = exp_to_exp(body, orig_info_map);

        let tpat_map =
          of_pat
            ? Statics.utpat_to_info_map(
                ~ctx=tpat_info.ctx,
                ~ancestors=tpat_info.ancestors,
                tpat,
                Statics.Map.empty,
              )
              |> snd
            : Statics.Map.empty;
        let tpat_map =
          of_def
            ? Statics.utyp_to_info_map(
                ~ctx=tdef_info.ctx,
                ~ancestors=tdef_info.ancestors,
                tdef,
                tpat_map,
              )
              |> snd
            : tpat_map;

        let body_map =
          of_body
            ? {
              let (_, _, m) =
                Statics.uexp_to_info_map(
                  ~ctx=body_info.ctx,
                  ~ana=body_info.ana,
                  ~is_in_filter=false,
                  ~ancestors=body_info.ancestors,
                  body,
                  tpat_map,
                );
              m;
            }
            : tpat_map;

        body_map;

      | ModuleExp(_, def, body) =>
        let def_info = exp_to_exp(def, orig_info_map);
        let body_info = exp_to_exp(body, orig_info_map);

        /* ModuleExp is expanded to Let in Statics; the MPat gets the same id as the
           expanded Pat, so the map has InfoPat not InfoMPat. We don't need to add
           the MPat - def_info.ctx already has the correct context. */
        let mp_map = Statics.Map.empty;

        let def_map =
          of_def
            ? {
              let (_, _, m) =
                Statics.uexp_to_info_map(
                  ~ctx=def_info.ctx,
                  ~ana=def_info.ana,
                  ~is_in_filter=false,
                  ~ancestors=def_info.ancestors,
                  def,
                  mp_map,
                );
              m;
            }
            : mp_map;

        let body_map =
          of_body
            ? {
              let (_, _, m) =
                Statics.uexp_to_info_map(
                  ~ctx=body_info.ctx,
                  ~ana=body_info.ana,
                  ~is_in_filter=false,
                  ~ancestors=body_info.ancestors,
                  body,
                  def_map,
                );
              m;
            }
            : def_map;

        body_map;

      | _ =>
        raise(
          Failure(
            "UNIMPLEMENTED_NODE_TYPE: Only let, type alias, and module expressions are currently supported as nodes",
          ),
        )
      }
    | _ => raise(Failure("Current node is not an expression"))
    };

  map;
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
        | _ => None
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
