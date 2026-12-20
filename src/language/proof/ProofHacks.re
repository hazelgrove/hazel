open Util;
open OptUtil.Syntax;

exception Found(Exp.t);

// Find a subexpression by id (delegates to Exp.find_by_id)
let find_exp_id = Exp.find_by_id;

// Equality used to compare candidate occurrences against the target. We keep
// every tolerance of `Equality.ignoring_ascriptions` (alpha-equivalence,
// parens, ascriptions, function names, hole provenance, …) so the proof/axiom
// call sites keep locating user-selected subexpressions as before, and flip
// only `ignore_filters`. `ignore_filters` is precisely what made the
// `Filter(Residue(...))` bookkeeping wrapper compare equal to the expression
// underneath it: the search matched the wrapper and stopped before reaching the
// real target id. With filters no longer transparent, nested same-kind wrappers
// (`eval ... in pause ... in ...`) likewise stop matching spuriously.
let structurally_equal: (Exp.t, Exp.t) => bool =
  Equality.equality({
    ...Equality.semantic_settings,
    ignore_ascriptions: true,
    ignore_filters: false,
  }).
    exp;

/* `exp_idx` and `nth_exp` must enumerate the occurrences of `e1` in `e2` in
   the same order: the index computed by one is later used by the other on a
   differently-id'd copy of the expression (see `EvaluatorStep.persist` /
   `refresh_step`).

   The equality above treats some wrapper forms (parens, projectors,
   ascriptions, explicit unlabelling) as transparent: such a wrapper compares
   equal to `e1` exactly when the expression underneath it does. If an
   occurrence were anchored at the wrapper, the walk would count the wrapper
   and skip its subtree, never reaching a target that sits underneath it —
   the same disease as hazelgrove/hazel#2331, with `Asc` in place of
   `Residue`. So both walks step through transparent wrappers without
   counting them and anchor each occurrence at the innermost non-wrapper
   node — unless `e1` is itself such a wrapper (`RemoveParens` and
   `Ascription` steps), in which case a wrapper with the same head
   constructor stays matchable so the anchor keeps `e1`'s shape. It is still
   stepped through when it has more wrappers of that head stacked on it than
   `e1` has (counting through the other transparent wrappers): `Asc(Asc(d))`
   compares equal to `Asc(d)`, so anchoring at the outer one would hide an
   `Asc(d)` target directly underneath it.

   Filters need no special case: `ignore_filters: false` above already
   makes a filter differ from the expression it wraps (hazelgrove/hazel#2332). */
[@deriving eq]
type wrapper_head =
  | Parens
  | Projector
  | Asc
  | ExplicitNonlabel;

let wrapped = (exp: Exp.t): option((wrapper_head, Exp.t)) =>
  switch (exp |> Exp.term_of) {
  | Parens(e) => Some((Parens, e))
  | Projector(_, e) => Some((Projector, e))
  | Asc(e, _) => Some((Asc, e))
  | TupLabel({term: ExplicitNonlabel, _}, e) => Some((ExplicitNonlabel, e))
  | TupLabel(_, _)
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
  | Label(_)
  | ExplicitNonlabel
  | Dot(_)
  | LivelitName(_)
  | Var(_)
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
  | FilterAction(_)
  | FilterSelector(_)
  | Module(_)
  | ModuleExp(_) => None
  };

// How many wrappers with `head` are stacked on top of `exp`, looking through
// the other transparent wrappers.
let rec head_depth = (head: wrapper_head, exp: Exp.t): int =>
  switch (wrapped(exp)) {
  | Some((h, inner)) =>
    (equal_wrapper_head(head, h) ? 1 : 0) + head_depth(head, inner)
  | None => 0
  };

let skip_transparent = (target: Exp.t, exp: Exp.t): bool =>
  switch (wrapped(exp), wrapped(target)) {
  | (None, _) => false
  | (Some(_), None) => true
  | (Some((exp_head, _)), Some((target_head, _))) =>
    !equal_wrapper_head(exp_head, target_head)
    || head_depth(target_head, exp) > head_depth(target_head, target)
  };

// Given an expression e1 that appears in e2, count how many
// times e1 appears with a different id before e1 in e2.
let exp_idx = (e1: Exp.t, e2: Exp.t) => {
  let n = ref(0);
  switch (
    Exp.map_term(
      ~f_exp=
        (cont, exp) =>
          if (Id.equal(Exp.rep_id(exp), Exp.rep_id(e1))) {
            raise(Found(exp));
          } else if (skip_transparent(e1, exp)) {
            cont(exp);
          } else if (structurally_equal(exp, e1)) {
            n := n^ + 1;
            exp;
          } else {
            cont(exp);
          },
      e2,
    )
  ) {
  | exception (Found(_)) => n^
  | _ =>
    failwith(
      "exp_idx: e1 not found in e2 (found "
      ++ string_of_int(n^)
      ++ " matches)",
    )
  };
};

// Find the (n+1)th occurence of e1 in e2
let nth_exp = (e1: Exp.t, n: int, e2: Exp.t) => {
  let count = ref(0);
  switch (
    Exp.map_term(
      ~f_exp=
        (cont, exp) =>
          if (skip_transparent(e1, exp)) {
            cont(exp);
          } else if (structurally_equal(exp, e1)) {
            if (count^ == n) {
              raise(Found(exp));
            } else {
              count := count^ + 1;
              exp;
            };
          } else {
            cont(exp);
          },
      e2,
    )
  ) {
  | exception (Found(x)) => Some(x)
  | _ => None
  };
};

let replace_exp_id = (id: Id.t, exp: Exp.t, new_exp: Exp.t) =>
  Exp.map_term(
    ~f_exp=
      (cont, exp) =>
        if (Id.equal(Exp.rep_id(exp), id)) {
          new_exp |> Exp.replace_all_ids;
        } else {
          cont(exp);
        },
    exp,
  );

let rec exp_to_pat = (exp: Exp.t): Pat.t => {
  let term = exp |> Exp.term_of;
  let rewrap: Pat.term => Pat.t =
    term => {
      term,
      annotation: exp.annotation,
    };
  switch (term) {
  | Invalid(x) => rewrap(Invalid(x))
  | EmptyHole => rewrap(EmptyHole)
  | MultiHole(xs) => rewrap(MultiHole(xs))
  /* `_` in expression position parses as a deferral */
  | Deferral(_) => rewrap(Wild)
  | Atom(a) => rewrap(Atom(a))
  | ListLit(xs) => rewrap(ListLit(List.map(~f=exp_to_pat, xs)))
  | Constructor(c, t) => rewrap(Constructor(c, t))
  | Cons(e1, e2) => rewrap(Cons(exp_to_pat(e1), exp_to_pat(e2)))
  | Var(x) => rewrap(Var(x))
  | Tuple(xs) => rewrap(Tuple(List.map(~f=exp_to_pat, xs)))
  | Label(l) => rewrap(Label(l))
  | ExplicitNonlabel => rewrap(ExplicitNonlabel)
  | TupLabel(l, e) => rewrap(TupLabel(exp_to_pat(l), exp_to_pat(e)))
  | Parens(e) => rewrap(Parens(exp_to_pat(e)))
  | Projector(data, e) => rewrap(Projector(data, exp_to_pat(e)))
  | Ap(_, e1, e2) => rewrap(Ap(exp_to_pat(e1), exp_to_pat(e2)))
  | Asc(e, t1) => rewrap(Asc(exp_to_pat(e), t1))
  | DynamicErrorHole(_)
  | Undefined
  | DrvQuote(_)
  | Fun(_)
  | TypFun(_)
  | Dot(_)
  | LivelitName(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | FilterAction(_)
  | FilterSelector(_)
  | Module(_)
  | ModuleExp(_) => MultiHole([Exp(exp)]) |> Pat.fresh
  };
};

let rec pat_to_exp = (pat: Pat.t): Exp.t => {
  let term = pat |> Pat.term_of;
  let rewrap: Exp.term => Exp.t =
    term => {
      term,
      annotation: pat.annotation,
    };
  switch (term) {
  | Invalid(x) => rewrap(Invalid(x))
  | EmptyHole => rewrap(EmptyHole)
  | MultiHole(xs) => rewrap(MultiHole(xs))
  | Wild => rewrap(Atom(Bool(true)))
  | Atom(a) => rewrap(Atom(a))
  | ListLit(xs) => rewrap(ListLit(List.map(~f=pat_to_exp, xs)))
  | Constructor(c, t) => rewrap(Constructor(c, t))
  | Cons(e1, e2) => rewrap(Cons(pat_to_exp(e1), pat_to_exp(e2)))
  | Var(x) => rewrap(Var(x))
  | Tuple(xs) => rewrap(Tuple(List.map(~f=pat_to_exp, xs)))
  | Parens(e) => rewrap(Parens(pat_to_exp(e)))
  | Projector(data, e) => rewrap(Projector(data, pat_to_exp(e)))
  | Ap(e1, e2) => rewrap(Ap(Forward, pat_to_exp(e1), pat_to_exp(e2)))
  | Asc(e, t1) => rewrap(Asc(pat_to_exp(e), t1))
  | Label(l) => rewrap(Label(l))
  | ExplicitNonlabel => rewrap(ExplicitNonlabel)
  | TupLabel(l, e) => rewrap(TupLabel(pat_to_exp(l), pat_to_exp(e)))
  };
};

let add_wrapping_function = (~typ=?, pat: Pat.t): Exp.t => {
  Fun(pat, EmptyHole |> Exp.fresh, typ, None) |> Exp.fresh;
};

let rec remove_wrapping_function = (exp: Exp.t): Pat.t => {
  switch (exp |> Exp.term_of) {
  | Fun(p, _, _, _) => p
  | Asc(e, _) => remove_wrapping_function(e) // see https://github.com/hazelgrove/hazel/issues/1586
  | _ => MultiHole([Exp(exp)]) |> Pat.fresh
  };
};

let dhpat_extend_ctx = (dhpat: DHPat.t, ty: Typ.t, ctx: Ctx.t): option(Ctx.t) => {
  let rec dhpat_var_entry =
          (dhpat: DHPat.t, ty: Typ.t): option(list(Ctx.entry)) => {
    let ty' = ty;
    let ty =
      switch (ty.term) {
      | TupLabel(_, ty) => ty
      | _ => ty
      };
    switch (dhpat |> Pat.term_of) {
    | Var(name) =>
      let entry =
        Ctx.VarEntry({
          name,
          id: Id.invalid,
          typ: ty,
          custom_statics: None,
        });
      Some([entry]);
    | Label(name) =>
      Typ.equal(ty, Label(name) |> Typ.temp) ? Some([]) : None
    | ExplicitNonlabel =>
      raise(
        Failure(
          "dhpat_extend_ctx ExplicitNonlabel shouldn't show up since they should only show up in in tuplabels below",
        ),
      )
    | TupLabel({term: ExplicitNonlabel, _}, dhpat) =>
      dhpat_var_entry(dhpat, ty)
    | TupLabel(_, dp1) =>
      switch (ty'.term) {
      | TupLabel(_, ty2)
          when
            LabeledTuple.has_same_labels(
              DHPat.match_tup_label(dhpat),
              Typ.match_tup_label(ty'),
            ) =>
        dhpat_var_entry(dp1, ty2)
      | TupLabel(_, _) => None
      | _ => dhpat_var_entry(dp1, ty)
      }
    | Tuple(l1) =>
      let (l1, ts) =
        MatchedTyp.prod(ctx, l1, Pat.match_tup_label, ty, (name, b) =>
          TupLabel(Label(name) |> Pat.fresh, b) |> Pat.fresh
        );
      let* l =
        List.map2_exn(l1, ts, ~f=(dhp, typ) => {dhpat_var_entry(dhp, typ)})
        |> OptUtil.sequence;
      Some(List.concat(l));
    | Cons(dhp1, dhp2) =>
      let* t = MatchedTyp.list_strict(ctx, ty);
      let* l1 = dhpat_var_entry(dhp1, t);
      let* l2 = dhpat_var_entry(dhp2, List(t) |> Typ.temp);
      Some(l1 @ l2);
    | ListLit(l) =>
      let* t = MatchedTyp.list_strict(ctx, ty);
      let* l =
        List.map(~f=dhp => {dhpat_var_entry(dhp, t)}, l) |> OptUtil.sequence;
      Some(List.concat(l));
    | Ap(f, dhp) =>
      let* name = Pat.ctr_name(f);
      let* ctrs = Typ.get_sum_constructors(ctx, ty);
      let* typ = ConstructorMap.get_entry(name, ctrs);
      let* typ' = typ;
      dhpat_var_entry(dhp, typ');
    | EmptyHole
    | Wild
    | Invalid(_)
    | MultiHole(_) => Some([])
    | Parens(dhp)
    | Projector(_, dhp) => dhpat_var_entry(dhp, ty)
    | Atom(c) =>
      Typ.equal(ty, Atom(Atom.cls_of_t(c)) |> Typ.temp) ? Some([]) : None
    | Constructor(_) => Some([]) // TODO: make this stricter
    | Asc(dhp, ty1) => dhpat_var_entry(dhp, ty1)
    };
  };
  let+ l = dhpat_var_entry(dhpat, ty);
  List.fold_left(~f=(ctx, entry) => Ctx.extend(ctx, entry), ~init=ctx, l);
};

/* Returns all sub-pattern of the original pattern that
       1. Have the same type as the original pattern
       2. Are not the original pattern itself.
   */

let rec get_inductive_hypotheses = (m, t, pat) => {
  switch (pat |> Pat.term_of) {
  | _ when Typ.fast_equal(t, Typ.temp(Unknown(Internal))) => []
  | Invalid(_) => []
  | EmptyHole => []
  | MultiHole(_) => []
  | Wild => []
  | Atom(_) => []
  | ListLit(xs) =>
    List.concat_map(~f=get_inductive_hypotheses_inner(m, t, _), xs)
  | Constructor(_) => []
  | Cons(e1, e2) =>
    get_inductive_hypotheses_inner(m, t, e1)
    @ get_inductive_hypotheses_inner(m, t, e2)
  | Var(_) => []
  | Tuple(xs) =>
    List.concat_map(~f=get_inductive_hypotheses_inner(m, t, _), xs)
  | Parens(e)
  | Projector(_, e) => get_inductive_hypotheses_inner(m, t, e)
  | Ap(e1, e2) =>
    get_inductive_hypotheses_inner(m, t, e1)
    @ get_inductive_hypotheses_inner(m, t, e2)
  | Asc(e, _) => get_inductive_hypotheses_inner(m, t, e)
  | Label(_) => []
  | TupLabel(l, e) =>
    get_inductive_hypotheses_inner(m, t, l)
    @ get_inductive_hypotheses_inner(m, t, e)
  | ExplicitNonlabel => []
  };
}
and get_inductive_hypotheses_inner' = (m, t, pat) => {
  let is_correct_type =
    Statics.Map.ty_of(Pat.rep_id(pat), m)
    |> Option.map(~f=Typ.fast_equal(t))
    |> Option.value(~default=false);
  (is_correct_type ? [pat] : []) @ get_inductive_hypotheses(m, t, pat);
}
and get_inductive_hypotheses_inner = (m, t, pat) =>
  /* Wrappers share their inner pattern's type, so only the innermost one
     counts as a hypothesis. */
  switch (pat |> Pat.term_of) {
  | Parens(x)
  | Projector(_, x)
  | Asc(x, _) => get_inductive_hypotheses_inner(m, t, x)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | ExplicitNonlabel
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Var(_)
  | Tuple(_)
  | Label(_)
  | TupLabel(_)
  | Ap(_) => get_inductive_hypotheses_inner'(m, t, pat)
  };

exception BlacklistVarFound;

/* Replace all occurrences of `replace` in `in_exp` with `with_exp`.
   The coctx is used to prevent capture inside binders. */
let rec replace_exp =
        (
          info_map: Statics.Map.t,
          replace,
          replace_coctx,
          with_exp,
          with_coctx,
          blacklist_vars,
          in_exp,
        ) => {
  let is_bound = (pat: Pat.t): bool => {
    let bvn = pat |> Pat.bindings |> Binding.variable_names;
    CoCtx.has_any(replace_coctx, bvn)
      ? true : CoCtx.has_any(with_coctx, bvn);
  };
  let replace_exp = (in_exp, blacklist_vars): Exp.t =>
    replace_exp(
      info_map,
      replace,
      replace_coctx,
      with_exp,
      with_coctx,
      blacklist_vars,
      in_exp,
    );
  let uses_blacklist_var = (exp: Exp.t, blacklist_vars) => {
    let coctx =
      switch (Statics.Map.lookup_exp(Exp.rep_id(exp), info_map)) {
      | Some({co_ctx, _}) => co_ctx
      | None => CoCtx.empty
      };
    CoCtx.has_any(coctx, blacklist_vars);
  };
  let restrict_blacklist = (pat: Pat.t, blacklist_vars) => {
    let bvn = pat |> Pat.bindings |> Binding.variable_names;
    List.filter(
      ~f=v => !List.mem(bvn, v, ~equal=String.equal),
      blacklist_vars,
    );
  };

  Exp.map_term(
    ~f_exp=
      (continue, exp) => {
        let (term, rewrap) = Exp.unwrap(exp);
        switch (term) {
        /* Note[Matt]: We are not currently checking alpha-equivalence here because it's unlikely
           to come up, but we could. */
        | _ when Equality.ignoring_ascriptions.exp(exp, replace) =>
          with_exp |> Exp.replace_all_ids
        /* Forms with binders: check if any bound variables are in the coctx,
           if so, stop. */
        | Fun(p, d1, x, y) =>
          if (is_bound(p)) {
            if (uses_blacklist_var(
                  exp,
                  restrict_blacklist(p, blacklist_vars),
                )) {
              raise(BlacklistVarFound);
            };
            exp;
          } else {
            Fun(
              p,
              replace_exp(d1, restrict_blacklist(p, blacklist_vars)),
              x,
              y,
            )
            |> rewrap;
          }
        | Let(p, e1, e2) =>
          if (is_bound(p)) {
            if (uses_blacklist_var(
                  exp,
                  restrict_blacklist(p, blacklist_vars),
                )) {
              raise(BlacklistVarFound);
            };
            Let(
              p,
              replace_exp(e1, restrict_blacklist(p, blacklist_vars)),
              e2,
            )
            |> rewrap;
          } else {
            continue(exp);
          }
        | FixF(p, e, env) =>
          if (is_bound(p)) {
            if (uses_blacklist_var(exp, blacklist_vars)) {
              raise(BlacklistVarFound);
            };
            exp;
          } else {
            FixF(
              p,
              replace_exp(e, restrict_blacklist(p, blacklist_vars)),
              env,
            )
            |> rewrap;
          }
        | Match(e, cases) =>
          Match(
            replace_exp(e, blacklist_vars),
            List.map(
              ~f=
                ((p, e)) =>
                  if (is_bound(p)) {
                    if (uses_blacklist_var(
                          e,
                          restrict_blacklist(p, blacklist_vars),
                        )) {
                      raise(BlacklistVarFound);
                    };
                    (p, e);
                  } else {
                    (
                      p,
                      replace_exp(e, restrict_blacklist(p, blacklist_vars)),
                    );
                  },
              cases,
            ),
          )
          |> rewrap
        | Theorem(p, e1, e2) =>
          if (is_bound(p)) {
            if (uses_blacklist_var(
                  exp,
                  restrict_blacklist(p, blacklist_vars),
                )) {
              raise(BlacklistVarFound);
            };
            Theorem(p, replace_exp(e1, blacklist_vars), e2) |> rewrap;
          } else {
            continue(exp);
          }
        | Forall(p, e) =>
          if (is_bound(p)) {
            if (uses_blacklist_var(
                  exp,
                  restrict_blacklist(p, blacklist_vars),
                )) {
              raise(BlacklistVarFound);
            };
            exp;
          } else {
            Forall(p, replace_exp(e, restrict_blacklist(p, blacklist_vars)))
            |> rewrap;
          }
        /* Variables: check if in blacklist */
        | Var(x) when List.mem(blacklist_vars, x, ~equal=String.equal) =>
          raise(BlacklistVarFound)
        | Var(_) => continue(exp)
        /* Forms without binders: continue */
        | EmptyHole
        | Undefined
        | Invalid(_)
        | MultiHole(_)
        | DynamicErrorHole(_, _)
        | Deferral(_)
        | Atom(_)
        | DrvQuote(_, _)
        | ListLit(_)
        | Constructor(_)
        | TypFun(_)
        | Tuple(_)
        | TupleExtension(_)
        | Label(_)
        | TupLabel(_, _)
        | Dot(_, _)
        | LivelitName(_)
        | TyAlias(_)
        | Use(_, _)
        | Ap(_, _, _)
        | TypAp(_, _)
        | DeferredAp(_, _)
        | If(_, _, _)
        | Seq(_, _)
        | Test(_)
        | HintedTest(_, _)
        | Filter(_)
        | Closure(_)
        | Parens(_)
        | Projector(_)
        | Cons(_, _)
        | ListConcat(_, _)
        | UnOp(_, _)
        | BinOp(_, _, _)
        | BuiltinFun(_)
        | ProofObject(_)
        | Asc(_, _)
        | ExplicitNonlabel
        | FilterAction(_)
        | FilterSelector(_)
        | Module(_)
        | ModuleExp(_) => continue(exp)
        };
      },
    in_exp,
  );
};

let replace_exp =
    (
      info_map,
      replace,
      replace_coctx,
      with_exp,
      with_coctx,
      blacklist_vars,
      in_exp,
    ) =>
  try(
    Some(
      replace_exp(
        info_map,
        replace,
        replace_coctx,
        with_exp,
        with_coctx,
        blacklist_vars,
        in_exp,
      ),
    )
  ) {
  | BlacklistVarFound => None
  };

let find_refls = (~info_map, ~env, e) => {
  let refls = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (cont, exp) => {
          switch (exp |> Exp.term_of) {
          | BinOp(Poly(Equals), e1, e2)
              when
                MatchExp.match_exp(
                  ~info_map,
                  ~exp_env=env,
                  ~exp_r_ctx=[],
                  e1,
                  e2,
                )
                |> Option.is_some =>
            refls := [exp, ...refls^];
            cont(exp);
          | _ => cont(exp)
          }
        },
      e,
    );
  refls^;
};

let strip_theorems = (exp: Exp.t): Exp.t => {
  Exp.map_term(
    ~f_exp=
      (cont, exp) => {
        switch (exp |> Exp.term_of) {
        | Theorem(_, _, e2) => cont(e2)
        | _ => cont(exp)
        }
      },
    exp,
  );
};
