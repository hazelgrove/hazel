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
    (~statics: ProofStatics.t, ~use_expr_wildcards=None, ctx: ref(match_ctx))
    : Equality.equality => {
  let bind = (alphas, x, (typ, assigned), exp) => {
    /* The binder's type is as the rule writes it, and an alias in it can't
     * be resolved here, so only a type without one is compared. */
    let consistent =
      switch (statics.typ(Exp.rep_id(exp))) {
      | Some(exp_typ) when List.is_empty(Typ.free_vars(typ)) =>
        Typ.is_consistent(Ctx.empty, exp_typ, typ)
      | Some(_)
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
  let free_var = (~compare as _, alphas, e1: Exp.t, e2: Exp.t) =>
    switch (Exp.term_of(e1), Exp.term_of(e2)) {
    | (Var(x), _)
        when
          match_ctx_has(ctx^, x)
          && !List.exists(~f=((l, _)) => String.equal(l, x), alphas) =>
      bind(alphas, x, List.Assoc.find_exn(ctx^, x, ~equal=String.equal), e2)
    | (Var(x), Var(y)) => String.equal(x, y)
    | _ => false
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
let matches_pattern =
    (
      ~statics=ProofStatics.empty,
      ~env=Environment.empty,
      pat: Exp.t,
      exp: Exp.t,
    )
    : bool => {
  let is_value = (_, e) =>
    !Poly.equal(ValueChecker.check_value(env, e), Expr);
  let eq = equality(~statics, ~use_expr_wildcards=Some(is_value), ref([]));
  eq.exp(pat, exp);
};

let match_exp =
    (~statics, ~exp_r_ctx: match_ctx, exp_r: Exp.t, exp: Exp.t)
    : option(match_ctx) => {
  let ctx = ref(exp_r_ctx);
  equality(~statics, ctx).exp(exp_r, exp) ? Some(ctx^) : None;
};

/* The equations `a == b` in `e` whose sides match, which reflexivity
 * closes. */
let find_refls = (~statics, e) => {
  let eq = equality(~statics, ref([]));
  let refls = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (cont, exp) => {
          switch (exp |> Exp.term_of) {
          | BinOp(Poly(Equals), e1, e2) when eq.exp(e1, e2) =>
            refls := [exp, ...refls^];
            cont(exp);
          | _ => cont(exp)
          }
        },
      e,
    );
  refls^;
};
