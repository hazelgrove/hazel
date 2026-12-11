open Util;

[@deriving (show({with_path: false}), sexp, yojson)]
type match_ctx = list((string, (Typ.t, option(Exp.t))));

let match_ctx_has = (ctx: match_ctx, name: string): bool =>
  List.exists(~f=((n, (_, _))) => String.equal(n, name), ctx);

/* `Equality` up to ascriptions, where a variable of `ctx` that the rule
 * leaves free matches any expression of a consistent type that mentions no
 * variable the rule binds: its first occurrence binds it, and later ones
 * must agree. `Equality` never backtracks, so a binding made by a
 * comparison that fails is never read. */
let equality =
    (~info_map: Statics.Map.t, ~use_expr_wildcards=None, ctx: ref(match_ctx))
    : Equality.equality => {
  let bind = (alphas, x, (typ, assigned), exp) => {
    /* The term fits the variable's type if both its type and what it is
       expected to be are consistent with it. */
    let consistent =
      switch (Statics.Map.lookup_exp(Exp.rep_id(exp), info_map)) {
      | Some({elab_syn_ty, ana, _}) =>
        Typ.is_consistent(Ctx.empty, elab_syn_ty, typ)
        && Typ.is_consistent(Ctx.empty, ana, typ)
      | None => true
      };
    let assign = ((n, (t, e))) =>
      String.equal(n, x) ? (n, (t, Some(exp))) : (n, (t, e));
    consistent
    && !Exp.occurs_free_any(List.map(~f=snd, alphas), exp)
    && (
      switch (assigned) {
      | Some(e) => Equality.ignoring_ascriptions.exp(e, exp)
      | None =>
        ctx := List.map(~f=assign, ctx^);
        true;
      }
    );
  };
  let free_var = (alphas, x, exp: Exp.t) =>
    switch (List.Assoc.find(ctx^, x, ~equal=String.equal)) {
    | Some(entry)
        when !List.exists(~f=((l, _)) => String.equal(l, x), alphas) =>
      bind(alphas, x, entry, exp)
    | Some(_)
    | None =>
      switch (Exp.term_of(exp)) {
      | Var(y) => String.equal(x, y)
      | _ => false
      }
    };
  Equality.equality({
    ...Equality.semantic_settings,
    ignore_ascriptions: true,
    ignore_function_types: true,
    ignore_constructor_types: true,
    use_expr_wildcards,
    free_var_handler: Some(free_var),
  });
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

/* Does the selector `pat` match `exp`, as a stepper filter would? `env`
 * decides `$v`. */
let matches_pattern = (~env=Environment.empty, pat: Exp.t, exp: Exp.t): bool => {
  let is_value = (_, e) =>
    !Poly.equal(ValueChecker.check_value(env, e), Expr);
  let eq =
    equality(
      ~info_map=Statics.Map.empty,
      ~use_expr_wildcards=Some(is_value),
      ref([]),
    );
  eq.exp(pat, exp);
};

let match_exp =
    (
      ~info_map,
      ~exp_env: Environment.t(Exp.t),
      ~exp_r_ctx: match_ctx,
      exp_r: Exp.t,
      exp: Exp.t,
    )
    : option(match_ctx) => {
  let ctx = ref(exp_r_ctx);
  equality(~info_map, ctx).exp(exp_r, Substitution.in_exp(exp_env, exp))
    ? Some(ctx^) : None;
};
