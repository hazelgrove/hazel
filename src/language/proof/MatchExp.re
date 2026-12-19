open Util;

[@deriving (show({with_path: false}), sexp, yojson)]
type match_ctx = list((string, (Typ.t, option(Exp.t))));

let match_ctx_has = (ctx: match_ctx, name: string): bool =>
  List.exists(~f=((n, (_, _))) => String.equal(n, name), ctx);

/* `Equality` up to ascriptions, where a variable of `ctx` that the rule
 * leaves free matches any expression of a consistent type that mentions no
 * variable the rule binds: its first occurrence binds it, and later ones
 * must agree. `Equality` never backtracks, so a binding made by a
 * comparison that fails is never read.
 *
 * Other free names are compared as written first; where they differ, a
 * name `defs` defines is unfolded. */
let equality =
    (
      ~statics: ProofStatics.t,
      ~type_of=?,
      ~use_expr_wildcards=None,
      ~defs: Environment.t(Exp.t),
      ctx: ref(match_ctx),
    )
    : Equality.equality => {
  let bind = (alphas, x, (typ, assigned), exp) => {
    /* The binder's type is as the rule writes it, and an alias in it can't
     * be resolved here, so only a type without one is compared. The term
     * fits it if both its type and what it is expected to be do. */
    let id = Exp.rep_id(exp);
    let consistent =
      switch (Typ.term_of(typ)) {
      | Unknown(_) => true
      | _ when !List.is_empty(Typ.free_vars(typ)) => true
      | _ =>
        let fits = t => Typ.is_consistent(Ctx.empty, t, typ);
        let actual = statics.typ(id);
        let expected = statics.ana(id);
        /* A rewrite freshens its result, so even a typed variable may
         * have no entry in the original statics. The checker can recover
         * its type from the binders in scope at this occurrence. */
        Option.for_all(expected, ~f=fits)
        && (
          switch (type_of, Option.map(actual, ~f=Typ.term_of)) {
          | (Some(in_scope), None | Some(Unknown(_))) =>
            Option.exists(in_scope(exp), ~f=fits)
          | _ => Option.for_all(actual, ~f=fits)
          }
        );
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
  let free_var = (~compare, alphas, e1: Exp.t, e2: Exp.t) => {
    let bound_l = x =>
      List.exists(~f=((l, _)) => String.equal(l, x), alphas);
    let bound_r = y =>
      List.exists(~f=((_, r)) => String.equal(r, y), alphas);
    switch (Exp.term_of(e1), Exp.term_of(e2)) {
    | (Var(x), _) when !bound_l(x) && match_ctx_has(ctx^, x) =>
      bind(alphas, x, List.Assoc.find_exn(ctx^, x, ~equal=String.equal), e2)
    | (Var(x), Var(y)) when String.equal(x, y) => true
    | (Var(x), _) when !bound_l(x) =>
      Option.exists(Definitions.unfold(defs, x), ~f=v => compare(v, e2))
    | (_, Var(y)) when !bound_r(y) =>
      Option.exists(Definitions.unfold(defs, y), ~f=v => compare(e1, v))
    | _ => false
    };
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
      ~defs=Environment.empty,
      pat: Exp.t,
      exp: Exp.t,
    )
    : bool => {
  let is_value = (_, e) =>
    !Poly.equal(ValueChecker.check_value(env, e), Expr);
  let eq =
    equality(~statics, ~use_expr_wildcards=Some(is_value), ~defs, ref([]));
  eq.exp(pat, exp);
};

let match_exp =
    (
      ~statics,
      ~type_of=?,
      ~defs: Environment.t(Exp.t),
      ~exp_r_ctx: match_ctx,
      exp_r: Exp.t,
      exp: Exp.t,
    )
    : option(match_ctx) => {
  let ctx = ref(exp_r_ctx);
  equality(~statics, ~type_of?, ~defs, ctx).exp(exp_r, exp)
    ? Some(ctx^) : None;
};

/* Whether `a` and `b` are the same term once the definitions in `defs`
 * they name are unfolded. */
let equal_modulo = (~defs: Environment.t(Exp.t), a: Exp.t, b: Exp.t): bool =>
  equality(~statics=ProofStatics.empty, ~defs, ref([])).exp(a, b);

/* The equations `a == b` in `e` whose sides match, which reflexivity
 * closes. */
let find_refls = (~statics, ~defs, e) => {
  let eq = equality(~statics, ~defs, ref([]));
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
