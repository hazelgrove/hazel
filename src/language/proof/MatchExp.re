open Util;
open OptUtil.Syntax;
open Poly;

[@deriving (show({ with_path: false }), sexp, yojson)]
type match_ctx = list((string, (Typ.t, option(Exp.t))));

let match_ctx_has = (ctx: match_ctx, name: string): bool =>
  List.exists(~f=((n, (_, _))) => String.equal(n, name), ctx);

type alphas = list((string, string));

let rec are_alpha_equiv = (alphas: alphas, x: string, y: string): bool =>
  switch (alphas) {
  | [] => String.equal(x, y)
  | [(x1, y1), ..._] when String.equal(x, x1) && String.equal(y, y1) =>
    true
  | [(x1, _), ..._] when String.equal(x, x1) => false
  | [(_, y1), ..._] when String.equal(y, y1) => false
  | [_, ...rest] => are_alpha_equiv(rest, x, y)
  };

let is_in_alphas_l = (alphas: alphas, x: string): bool =>
  List.exists(~f=((x1, _)) => String.equal(x, x1), alphas);

/* A label still unknown on either side does not match */
let known_to_agree: option(bool) => bool =
  fun
  | Some(true) => true
  | Some(false)
  | None => false;

/* Match exp against another pattern exp_r.

     - alphas: list of alpha equivalences, e.g. [("x", "y")] means x in exp_r
       is equivalent to y in exp.
     - ctx: context of matched variables in exp_r. Some if already matched,
       None if not matched but can be matched.
     - exp_r: the pattern expression to match against.
     - exp: the expression to match.
   */

let rec match_exp =
        (
          ~info_map: Statics.Map.t,
          alphas: alphas,
          ctx: match_ctx,
          exp_r: Exp.t,
          exp: Exp.t,
        )
        : option(match_ctx) => {
  let match_exp = match_exp(~info_map);
  /* Entries match when their labels agree and their values match */
  let match_entries = (alphas, ctx, xs, ys) =>
    OptUtil.fold_left_opt(
      (ctx, (x, y)) =>
        known_to_agree(TupleEntry.labels_agree(x, y))
          ? match_exp(
              alphas,
              ctx,
              TupleEntry.value(x),
              TupleEntry.value(y),
            )
          : None,
      List.zip_exn(xs, ys),
      ctx,
    );
  switch (exp_r |> Exp.term_of, exp |> Exp.term_of) {
  /* Parens */
  | (Parens(e1), _)
  | (Projector(_, e1), _) => match_exp(alphas, ctx, e1, exp)
  | (_, Parens(e2))
  | (_, Projector(_, e2)) => match_exp(alphas, ctx, exp_r, e2)
  // TODO: Better cast logic
  | (Asc(e1, _), _) => match_exp(alphas, ctx, e1, exp)
  | (_, Asc(e2, _)) => match_exp(alphas, ctx, exp_r, e2)
  /* Variables */
  | (Var(x), _) when match_ctx_has(ctx, x) && !is_in_alphas_l(alphas, x) =>
    let (typ, assigned_exp) =
      List.Assoc.find_exn(ctx, x, ~equal=String.equal);
    /* The term fits the variable's type if both its type and what it is
       expected to be are consistent with it. */
    switch (Statics.Map.lookup_exp(Exp.rep_id(exp), info_map)) {
    | Some({ elab_syn_ty, ana, _ })
        when
          !Typ.is_consistent(Ctx.empty, elab_syn_ty, typ)
          || !Typ.is_consistent(Ctx.empty, ana, typ) =>
      None
    | _ =>
      switch (assigned_exp) {
      | None =>
        Some(
          List.map(
            ~f=
              ((n, (t, e))) =>
                String.equal(n, x) ? (n, (t, Some(exp))) : (n, (t, e)),
            ctx,
          ),
        )
      | Some(e) =>
        print_endline("ASSIGNED");
        print_endline("assigned exp: " ++ Exp.show(e));
        Equality.ignoring_ascriptions.exp(e, exp) ? Some(ctx) : None;
      }
    };
  | (Var(x), Var(y)) when are_alpha_equiv(alphas, x, y) => Some(ctx)
  | (Var(_), _) => None
  /* Forms with binders */
  /* Forms without binders */
  | (Invalid(x), Invalid(y)) when String.equal(x, y) => Some(ctx)
  | (Invalid(_), _) => None
  | (EmptyHole, EmptyHole) => Some(ctx)
  | (EmptyHole, _) => None
  | (MultiHole(xs), MultiHole(ys)) when List.length(xs) == List.length(ys) =>
    let* () =
      OptUtil.fold_left_opt(
        ((), (x, y)) => match_any(ctx, x, y),
        List.zip_exn(xs, ys),
        (),
      );
    Some(ctx);
  | (MultiHole(_), _) => None
  | (DynamicErrorHole(e1, err1), DynamicErrorHole(e2, err2))
      when InvalidOperationError.equal(err1, err2) =>
    match_exp(alphas, ctx, e1, e2)
  | (DynamicErrorHole(_, _), _) => None
  | (Deferral(_), Deferral(_)) => Some(ctx)
  | (Deferral(_), _) => None
  | (Undefined, Undefined) => Some(ctx)
  | (Undefined, _) => None
  | (Atom(a1), Atom(a2)) when Atom.equal(a1, a2) => Some(ctx)
  | (Atom(_), _) => None
  | (FilterAction(act1), FilterAction(act2))
      when FilterAction.equal(act1, act2) =>
    Some(ctx)
  | (FilterAction(_), _) => None
  | (Wildcard(sel1), Wildcard(sel2)) when Wildcard.equal(sel1, sel2) =>
    Some(ctx)
  | (Wildcard(_), _) => None
  | (ListLit((xs, _)), ListLit((ys, _)))
      when List.length(xs) == List.length(ys) =>
    OptUtil.fold_left_opt(
      (ctx, (x, y)) => match_exp(alphas, ctx, x, y),
      List.zip_exn(xs, ys),
      ctx,
    )
  | (ListLit(_), _) => None
  | (Constructor(c1, _), Constructor(c2, _)) when String.equal(c1, c2) =>
    Some(ctx)
  | (Constructor(_, _), _) => None
  | (Fun(p1, e1, _, _), Fun(p2, e2, _, _)) =>
    let* alphas' = match_pat(p1, p2);
    match_exp(alphas' @ alphas, ctx, e1, e2);
  | (Fun(_, _, _, _), _) => None
  | (Forall(p1, e1), Forall(p2, e2)) =>
    let* alphas' = match_pat(p1, p2);
    match_exp(alphas' @ alphas, ctx, e1, e2);
  | (Forall(_, _), _) => None
  | (TypFun(tp1, e1, _), TypFun(tp2, e2, _)) =>
    // TODO: type alpha equivalence
    let* () = match_tpat(tp1, tp2);
    match_exp(alphas, ctx, e1, e2);
  | (TypFun(_, _, _), _) => None
  | (Tuple(xs), Tuple(ys)) when List.length(xs) == List.length(ys) =>
    match_entries(alphas, ctx, xs, ys)
  | (Tuple(_), _) => None
  | (TupleExtension(xs1, ys1), TupleExtension(xs2, ys2)) =>
    let* ctx = match_exp(alphas, ctx, xs1, xs2);
    match_exp(alphas, ctx, ys1, ys2);
  | (TupleExtension(_, _), _) => None
  | (Let(p1, d1, e1), Let(p2, d2, e2)) =>
    let (p1, d1) = SugaredLet.desugar(p1, d1);
    let (p2, d2) = SugaredLet.desugar(p2, d2);
    let* alphas' = match_pat(p1, p2);
    let* ctx = match_exp(alphas, ctx, d1, d2);
    match_exp(alphas' @ alphas, ctx, e1, e2);
  | (Let(_, _, _), _) => None
  | (Theorem(h1, e3, e1), Theorem(h2, e4, e2))
      when Option.equal(String.equal, Hyp.name(h1), Hyp.name(h2)) =>
    let* ctx = match_exp(alphas, ctx, e3, e4);
    match_exp(alphas, ctx, e1, e2);
  | (Theorem(_), _) => None
  | (FixF(p1, e1, _), FixF(p2, e2, _)) =>
    let* alphas' = match_pat(p1, p2);
    match_exp(alphas' @ alphas, ctx, e1, e2);
  | (FixF(_, _, _), _) => None
  | (TyAlias(tp1, t1, e1), TyAlias(tp2, t2, e2)) =>
    // TODO: type alpha equivalence
    let* () = match_tpat(tp1, tp2);
    let* () = match_typ(t1, t2);
    match_exp(alphas, ctx, e1, e2);
  | (TyAlias(_, _, _), _) => None
  | (Ap(d1, e1, e2), Ap(d2, e3, e4)) when d1 == d2 =>
    let* ctx = match_exp(alphas, ctx, e1, e3);
    match_exp(alphas, ctx, e2, e4);
  | (Ap(_, _, _), _) => None
  | (TypAp(e1, t1), TypAp(e2, t2)) =>
    let* () = match_typ(t1, t2);
    match_exp(alphas, ctx, e1, e2);
  | (TypAp(_, _), _) => None
  | (DeferredAp(e1, es1), DeferredAp(e2, es2))
      when List.length(es1) == List.length(es2) =>
    let* ctx = match_exp(alphas, ctx, e1, e2);
    match_entries(alphas, ctx, es1, es2);
  | (DeferredAp(_, _), _) => None
  | (DrvQuote(e1, _), DrvQuote(e2, _))
      when DrvTermBase.Any.eq(e1, e2, ~skip_hole=false) =>
    Some(ctx)
  | (DrvQuote(_), _) => None
  | (If(e1, e2, e3), If(e4, e5, e6)) =>
    let* ctx = match_exp(alphas, ctx, e1, e4);
    let* ctx = match_exp(alphas, ctx, e2, e5);
    match_exp(alphas, ctx, e3, e6);
  | (If(_, _, _), _) => None
  | (Seq(e1, e2), Seq(e3, e4)) =>
    let* ctx = match_exp(alphas, ctx, e1, e3);
    match_exp(alphas, ctx, e2, e4);
  | (Seq(_, _), _) => None
  | (Test(e1), Test(e2)) => match_exp(alphas, ctx, e1, e2)
  | (Test(_), _) => None
  | (HintedTest(e1, e2), HintedTest(e3, e4)) =>
    let* ctx = match_exp(alphas, ctx, e1, e3);
    match_exp(alphas, ctx, e2, e4);
  | (HintedTest(_), _) => None
  | (Filter(f1, e1), Filter(f2, e2)) =>
    let* ctx =
      switch (f1, f2) {
      | (Unresolved(u1), Unresolved(u2)) => match_exp(alphas, ctx, u1, u2)
      | (
          Filter({ pat: p1, act: a1, ids: _ }),
          Filter({ pat: p2, act: a2, ids: _ }),
        )
          when FilterAction.equal(a1, a2) =>
        match_exp(alphas, ctx, p1, p2)
      | (Residue(a1, l1), Residue(a2, l2))
          when FilterAction.equal_action(a1, a2) && l1 == l2 =>
        Some(ctx)
      | (Unresolved(_), _)
      | (Filter(_), _)
      | (Residue(_), _) => None
      };
    match_exp(alphas, ctx, e1, e2);
  | (Filter(_, _), _) => None
  // Note: This code should never be called with closures
  | (Closure(_, e1), Closure(_, e2)) => match_exp(alphas, ctx, e1, e2)
  | (Closure(_, _), _) => None
  | (Cons(e1, e2, _), Cons(e3, e4, _)) =>
    let* ctx = match_exp(alphas, ctx, e1, e3);
    match_exp(alphas, ctx, e2, e4);
  | (Cons(_), _) => None
  | (ListConcat(e1, e2, _), ListConcat(e3, e4, _)) =>
    let* ctx = match_exp(alphas, ctx, e1, e3);
    match_exp(alphas, ctx, e2, e4);
  | (ListConcat(_), _) => None
  | (UnOp(op1, e1), UnOp(op2, e2)) when op1 == op2 =>
    match_exp(alphas, ctx, e1, e2)
  | (UnOp(_, _), _) => None
  | (BinOp(op1, e1, e2), BinOp(op2, e3, e4)) when op1 == op2 =>
    let* ctx = match_exp(alphas, ctx, e1, e3);
    match_exp(alphas, ctx, e2, e4);
  | (BinOp(_, _, _), _) => None
  | (BuiltinFun(f1), BuiltinFun(f2)) when String.equal(f1, f2) => Some(ctx)
  | (BuiltinFun(_), _) => None
  | (Match(e1, rs1), Match(e2, rs2))
      when List.length(rs1) == List.length(rs2) =>
    let* ctx = match_exp(alphas, ctx, e1, e2);
    OptUtil.fold_left_opt(
      (ctx, ((p1, body1), (p2, body2))) => {
        let* alphas' = match_pat(p1, p2);
        match_exp(alphas' @ alphas, ctx, body1, body2);
      },
      List.zip_exn(rs1, rs2),
      ctx,
    );
  | (Match(_, _), _) => None
  | (LabelLit(l1), LabelLit(l2)) when String.equal(l1, l2) => Some(ctx)
  | (LabelLit(_), _) => None
  /* Only a written name projects: `e._` projects nothing, so it matches
     nothing */
  | (Dot(e1, { term: Label(n1), _ }), Dot(e2, { term: Label(n2), _ }))
      when String.equal(n1, n2) =>
    match_exp(alphas, ctx, e1, e2)
  | (Dot(_, _), _) => None
  | (LivelitName(l1), LivelitName(l2)) when String.equal(l1, l2) =>
    Some(ctx)
  | (LivelitName(_), _) => None
  | (Use(t, e), Use(t2, e2)) =>
    let* () = match_typ(t, t2);
    let* ctx = match_exp(alphas, ctx, e, e2);
    Some(ctx);
  | (Use(_, _), _) => None
  /* A module is matched as a whole, not item by item: its items bind names
     for one another. */
  | (Module(_), Module(_))
  | (ModuleExp(_), ModuleExp(_)) =>
    equal_modules(alphas, ctx, exp_r, exp) ? Some(ctx) : None
  | (Module(_), _)
  | (ModuleExp(_), _) => None
  };
}

/* Whether the two are one program, where [alphas] says which variables bound
   around them are the same. No variable to be matched may occur in [exp_r],
   as [ctx] would not learn what it stands for. */
and equal_modules =
    (alphas: alphas, ctx: match_ctx, exp_r: Exp.t, exp: Exp.t): bool => {
  let to_be_matched = x =>
    match_ctx_has(ctx, x) && !is_in_alphas_l(alphas, x);
  let same_variable = (x, e: Exp.t) =>
    switch (e.term) {
    | Var(y) => are_alpha_equiv(alphas, x, y)
    /* airtight: only a variable is the same as a variable */
    | _ => false
    };
  let equality =
    Equality.equality({
      ...Equality.ignoring_ascriptions_settings,
      free_var_handler: Some((_, x, e) => same_variable(x, e)),
    });
  !List.exists(~f=to_be_matched, Exp.free_vars(exp_r))
  && equality.exp(exp_r, exp);
}

and match_any = (_: match_ctx, _: Any.t, _: Any.t): option(unit) => None

and match_pat = (pat_r: Pat.t, pat: Pat.t): option(alphas) =>
  switch (pat_r |> Pat.term_of, pat |> Pat.term_of) {
  | (Parens(p1), _)
  | (Projector(_, p1), _) => match_pat(p1, pat)
  | (_, Parens(p2))
  | (_, Projector(_, p2)) => match_pat(pat_r, p2)
  | (Asc(p1, _), _) => match_pat(p1, pat)
  | (_, Asc(p2, _)) => match_pat(pat_r, p2)
  | (Invalid(x), Invalid(y)) when String.equal(x, y) => Some([])
  | (Invalid(_), _) => None
  | (EmptyHole, EmptyHole) => Some([])
  | (EmptyHole, _) => None
  // Note: not attempting to match multi-pattern-holes
  | (Qualified(a, l), Qualified(b, k))
      when Exp.fast_equal(a, b) && Label.equal(l, k) =>
    Some([])
  | (Qualified(_), _) => None
  | (TypeParams(_), _)
  | (MultiHole(_), _) => None
  | (Wild, Wild) => Some([])
  | (Wild, Var(x)) => Some([("_", x)])
  | (Var(x), Wild) => Some([(x, "_")])
  | (Wild, Tuple([]))
  | (Tuple([]), Wild) => Some([])
  | (Wild, _) => None
  | (Var(x), Var(y)) => Some([(x, y)])
  | (Var(_), _) => None
  | (Atom(a1), Atom(a2)) when Atom.equal(a1, a2) => Some([])
  | (Atom(_), _) => None
  | (ListLit(xs), ListLit(ys)) when List.length(xs) == List.length(ys) =>
    OptUtil.fold_left_opt(
      (alphas, (x, y)) =>
        match_pat(x, y) |> Option.map(~f=alphas1 => alphas1 @ alphas),
      List.zip_exn(xs, ys),
      [],
    )
  | (ListLit(_), _) => None
  | (Constructor(c1, _), Constructor(c2, _)) when String.equal(c1, c2) =>
    Some([])
  | (Constructor(_, _), _) => None
  | (Cons(x1, x2), Cons(y1, y2)) =>
    let* alphas1 = match_pat(x1, y1);
    let* alphas2 = match_pat(x2, y2);
    Some(alphas1 @ alphas2);
  | (Cons(_), _) => None
  | (Tuple(xs), Tuple(ys)) when List.length(xs) == List.length(ys) =>
    OptUtil.fold_left_opt(
      (alphas, (x, y)) =>
        known_to_agree(TupleEntry.labels_agree(x, y))
          ? match_pat(TupleEntry.value(x), TupleEntry.value(y))
            |> Option.map(~f=alphas1 => alphas1 @ alphas)
          : None,
      List.zip_exn(xs, ys),
      [],
    )
  | (Tuple(_), _) => None
  | (Ap(x1, x2), Ap(y1, y2)) =>
    let* alphas1 = match_pat(x1, y1);
    let* alphas2 = match_pat(x2, y2);
    Some(alphas1 @ alphas2);
  | (Ap(_, _), _) => None
  | (LabelLit(l1), LabelLit(l2)) when String.equal(l1, l2) => Some([])
  | (LabelLit(_), _) => None
  }

// TODO complete
and match_typ = (typ_r: Typ.t, typ: Typ.t): option(unit) =>
  if (Typ.fast_equal(typ_r, typ)) {
    Some();
  } else {
    None;
  }

// TODO complete
and match_tpat = (tpat_r: TPat.t, tpat: TPat.t): option(unit) =>
  if (TPat.fast_equal(tpat_r, tpat)) {
    Some();
  } else {
    None;
  };

let substitute_exp = (sub: match_ctx, exp: Exp.t): Exp.t =>
  Substitution.in_exp(
    Environment.of_bindings(
      List.filter_map(
        ~f=
          ((name, (_, assigned_exp))) =>
            assigned_exp |> Option.map(~f=e => (name, e)),
        sub,
      ),
    ),
    exp,
  );

/* TODO[Matt]: we can probably make this faster by avoiding substituting
   if we know it doesn't match */
let match_exp =
    (
      ~info_map,
      ~alphas=[],
      ~exp_env: Environment.t(Exp.t),
      ~exp_r_ctx: match_ctx,
      exp_r: Exp.t,
      exp: Exp.t,
    ) => {
  let exp = Substitution.in_exp(exp_env, exp);
  match_exp(~info_map, alphas, exp_r_ctx, exp_r, exp);
};

/* A selector in a proof goal has no metavariable assignments. Only
   selectors opt into wildcards, never the two sides of a proof rule. */
let matches_pattern = (~env=Environment.empty, pat, exp) =>
  Equality.equality({
    ...Equality.semantic_settings,
    ignore_ascriptions: true,
    ignore_function_types: true,
    ignore_constructor_types: true,
    use_expr_wildcards:
      Some((_, e) => FilterMatcher.is_filter_value(env, e)),
  }).
    exp(
    pat,
    exp,
  );
