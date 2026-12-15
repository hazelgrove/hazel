/*

    _____       __         __  _ __        __  _
   / ___/__  __/ /_  _____/ /_(_) /___  __/ /_(_)___  ____
   \__ \/ / / / __ \/ ___/ __/ / __/ / / / __/ / __ \/ __ \
  ___/ / /_/ / /_/ (__  ) /_/ / /_/ /_/ / /_/ / /_/ / / / /
 /____/\__,_/_.___/____/\__/_/\__/\__,_/\__/_/\____/_/ /_/


 This file defines capture-avoiding substitution of EXPRESSIONS into every sort.

 A binder is renamed, by in_pat, only when its name is free in something
 substitution puts in the expression: a value from the environment, or a
 closure's body with its own environment substituted. Its new name is one
 the expression neither binds nor has free, so that it captures nothing
 either. Substituting into an expression with no closures, whose names are
 all bound to themselves, therefore renames nothing.

 POSTCONDITIONS:
  - The resulting expression never contains closures (so this can be used to remove closures after evaluation)
 */

type scope = {
  /* The names a binder must be renamed away from. */
  capture: list(Var.t),
  /* The names a renamed binder must not take. */
  avoid: list(Var.t),
  /* Each closure in the expression, with its body substituted. */
  closures: list((Exp.t, Exp.t)),
};

/* With `keep_ids`, a value put in a variable's place has the variable's
 * ids at its root, so whatever is known about the variable by its id
 * (its type) is known about the value. */
let rec in_exp =
        (~keep_ids=false, env: Environment.t(Exp.t), exp: Exp.t): Exp.t => {
  let closures = closures(exp);
  let (env, inserted) = prepare(env, Exp.free_vars(exp));
  let put = inserted @ List.map(~f=snd, closures);
  let capture = List.concat_map(put, ~f=Exp.free_vars);
  let scope = {
    capture,
    avoid:
      capture
      @ Exp.free_vars(exp)
      @ List.concat_map([exp, ...put], ~f=binder_names),
    closures,
  };
  go(~keep_ids, scope, env, exp);
}

/* Each outermost closure in `exp`, or fixpoint carrying an environment,
 * with its body substituted in its environment, once. */
and closures = (exp: Exp.t): list((Exp.t, Exp.t)) => {
  let found = ref([]);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (Exp.term_of(e)) {
          | Closure(env, body) =>
            found := [(e, in_exp(env, body)), ...found^];
            e;
          | FixF(p, body, Some(env)) =>
            found :=
              [
                (
                  e,
                  in_exp(env, FixF(p, body, None) |> snd(Exp.unwrap(e))),
                ),
                ...found^,
              ];
            e;
          | _ => continue(e)
          },
      exp,
    );
  found^;
}

and binder_names = (exp: Exp.t): list(Var.t) => {
  let found = ref([]);
  let _: Exp.t =
    Exp.map_term(
      ~f_pat=
        (continue, p) => {
          found := Pat.bound_vars(p) @ found^;
          continue(p);
        },
      exp,
    );
  found^;
}

/* `env` ready for `go` on an expression whose free names are `free`, and
 * the values it puts in the expression. Each such value is normalised
 * once, here, so `go` inserts it as it is: normalising it again at each
 * insertion would take time exponential in the depth of a chain of
 * closures. Only free names are looked up: `go` never inserts the value of
 * a name a binder in the expression shadows, so normalising it would be
 * wasted, and exponential again when such values shadow names in turn.
 * (`Exp.free_vars` can list a bound name as free, which only costs time.) */
and prepare = (env: Environment.t(Exp.t), free: list(Var.t)) => {
  let inserted =
    List.filter_map(free, ~f=y =>
      switch (Environment.lookup(env, y)) {
      | Some({term: Var(x), _}) when String.equal(x, y) => None
      | Some(v) => Some((y, in_exp(Environment.empty, v)))
      | None => None
      }
    );
  (Environment.add_bindings(env, inserted), List.map(~f=snd, inserted));
}

and go =
    (~keep_ids=false, scope: scope, env: Environment.t(Exp.t), exp: Exp.t) => {
  let go = go(~keep_ids, scope);
  let in_pat = in_pat(scope);
  Exp.map_term(
    ~f_typ=_ => in_typ(scope, env),
    ~f_exp=
      (cont, e) => {
        let (term, rewrap) = Exp.unwrap(e);
        switch (term) {
        // Variables: lookup if bound. `prepare` has already normalised
        // the value.
        | Var(x) =>
          switch (Environment.lookup(env, x)) {
          | Some({term: Var(y), _}) when String.equal(y, x) => e
          | Some(v) =>
            let v = Exp.replace_all_ids(v);
            keep_ids
              ? {
                ...v,
                annotation: {
                  ...v.annotation,
                  ids: e.annotation.ids,
                },
              }
              : v;
          | None => e
          }

        // Forms with environments: substituted in their own, by `closures`
        | Closure(env, body) =>
          List.Assoc.find(scope.closures, e, ~equal=phys_equal)
          |> Option.value_or_thunk(~default=() => in_exp(env, body))
        | FixF(p, body, Some(env)) =>
          List.Assoc.find(scope.closures, e, ~equal=phys_equal)
          |> Option.value_or_thunk(~default=() =>
               in_exp(env, FixF(p, body, None) |> rewrap)
             )
        | Fun(p, e, t, n) =>
          let t' = Option.map(~f=in_typ(scope, env), t);
          let (env', p') = in_pat(env, env, p);
          Fun(p', go(env', e), t', n) |> rewrap;

        // Cases with binders: remove binder from env
        /* The binder scopes over the body only, so the definition is
           substituted in the OUTER env. In env', a binder that in_pat
           renamed away from capture (x to x') maps x to x' there too, so
           `let x = f(x) in ...` became `let x' = f(x') in ...`: the
           definition's x, which means the outer one, went unbound. A
           recursive let is no exception: its definition is elaborated to a
           FixF, which binds the name itself. */
        | Let(p, e1, e2) =>
          let (env', p') = in_pat(env, env, p);
          Let(p', go(env, e1), go(env', e2)) |> rewrap;
        | Match(e, cases) =>
          Match(
            go(env, e),
            cases
            |> List.map(~f=((p, e)) => {
                 let (env', p') = in_pat(env, env, p);
                 (p', go(env', e));
               }),
          )
          |> rewrap
        | FixF(p, e, None) =>
          let (env', p') = in_pat(env, env, p);
          FixF(p', go(env', e), None) |> rewrap;
        // A theorem's name is in the theorem namespace and binds no variable
        | Theorem(p, e1, pf, e2) =>
          Theorem(p, go(env, e1), pf, go(env, e2)) |> rewrap
        | Forall(pat, e) =>
          let (env', pat') = in_pat(env, env, pat);
          Forall(pat', go(env', e)) |> rewrap;

        // Other cases: recurse
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | DynamicErrorHole(_)
        | Deferral(_)
        | Wildcard(_)
        | Atom(_)
        | DrvQuote(_)
        | ListLit(_)
        | Constructor(_)
        | TypFun(_)
        | Tuple(_)
        | TupLabel(_)
        | TupleExtension(_)
        | Label(_)
        | ExplicitNonlabel
        | Dot(_)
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
        | Standard(_)
        | BinOp(_)
        | BuiltinFun(_)
        | Asc(_)
        | LivelitName(_)
        | Undefined
        | Module(_)
        | ModuleExp(_) => cont(e)
        };
      },
    exp,
  );
}

// Updates a pattern to avoid variable capture
and in_pat =
    (
      scope: scope,
      env_outer: Environment.t(Exp.t), // The environment outside the binding form, used in ProofOfs
      env_acc: Environment.t(Exp.t), // The environment being built up to avoid capture
      p: Pat.t,
    )
    : (Environment.t(Exp.t), Pat.t) => {
  switch (p |> Pat.term_of) {
  // Variables: special case
  | Var(x) =>
    if (!List.mem(scope.capture, x, ~equal=String.equal)) {
      (env_acc |> Environment.extend(_, (x, Exp.fresh(Var(x)))), p);
    } else {
      let taken = x =>
        Option.is_some(Environment.lookup(env_acc, x))
        || List.mem(scope.avoid, x, ~equal=String.equal);
      let rec fresh = x => taken(x) ? fresh(Var.next_name(x)) : x;
      let x' = fresh(Var.next_name(x));
      (
        env_acc
        |> Environment.extend(_, (x, Exp.fresh(Var(x'))))
        |> Environment.extend(_, (x', Exp.fresh(Var(x')))),
        Var(x') |> Pat.fresh,
      );
    }

  // Atomic forms
  | Atom(_) => (env_acc, p)
  | Wild => (env_acc, p)
  | Invalid(_) => (env_acc, p)
  | EmptyHole => (env_acc, p)
  | MultiHole(_) => (env_acc, p)
  | Constructor(_, _) => (env_acc, p)
  | ExplicitNonlabel => (env_acc, p)
  | Label(_) => (env_acc, p)

  // Containers: recurse one at a time
  | Parens(p1) =>
    let (env', p1') = in_pat(scope, env_outer, env_acc, p1);
    (env', Parens(p1') |> Pat.fresh);
  | Projector(data, p1) =>
    let (env', p1') = in_pat(scope, env_outer, env_acc, p1);
    (env', Projector(data, p1') |> Pat.fresh);
  | Tuple(l) =>
    let (env', l') =
      List.fold_left(
        ~f=
          ((env_acc, l_acc), p) => {
            let (env_new, p_new) = in_pat(scope, env_outer, env_acc, p);
            (env_new, l_acc @ [p_new]);
          },
        ~init=(env_acc, []),
        l,
      );
    (env', Tuple(l') |> Pat.fresh);
  | ListLit(l) =>
    let (env', l') =
      List.fold_left(
        ~f=
          ((env_acc, l_acc), p) => {
            let (env_new, p_new) = in_pat(scope, env_outer, env_acc, p);
            (env_new, l_acc @ [p_new]);
          },
        ~init=(env_acc, []),
        l,
      );
    (env', ListLit(l') |> Pat.fresh);
  | Cons(p1, p2) =>
    let (env', p1') = in_pat(scope, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(scope, env_outer, env', p2);
    (env'', Cons(p1', p2') |> Pat.fresh);
  | Add(p1, p2) =>
    let (env', p1') = in_pat(scope, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(scope, env_outer, env', p2);
    (env'', Add(p1', p2') |> Pat.fresh);
  | Ap(p1, p2) =>
    let (env', p1') = in_pat(scope, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(scope, env_outer, env', p2);
    (env'', Ap(p1', p2') |> Pat.fresh);
  | TupLabel(p1, p2) =>
    let (env', p1') = in_pat(scope, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(scope, env_outer, env', p2);
    (env'', TupLabel(p1', p2') |> Pat.fresh);
  | Asc(p1, t) =>
    let t' = in_typ(scope, env_outer, t);
    let (env', p1') = in_pat(scope, env_outer, env_acc, p1);
    (env', Asc(p1', t') |> Pat.fresh);
  | Standard(p1, fact) =>
    let (env', p1') = in_pat(scope, env_outer, env_acc, p1);
    (env', Standard(p1', fact) |> Pat.fresh);
  };
}

and in_typ = (scope: scope, env: Environment.t(Exp.t), typ: Typ.t) =>
  Typ.map_term(
    ~f_exp=_ => go(scope, env),
    ~f_pat=
      (_, _) =>
        failwith("patterns should be handled separately in substitution"),
    ~f_typ=
      (cont, t) => {
        let (term, _rewrap) = Typ.unwrap(t);
        switch (term) {
        // Cases without patterns: recurse
        | Unknown(_)
        | Atom(_)
        | Var(_)
        | List(_)
        | Arrow(_, _)
        | Sum(_)
        | Prod(_)
        | ExplicitNonlabel
        | Label(_)
        | TupLabel(_, _)
        | Parens(_)
        | Projector(_)
        | Rec(_, _)
        | Poly(_, _)
        | ProdProjection(_, _)
        | ProdExtension(_, _)
        | Sig(_)
        | DrvQuoteTy(_) => cont(t)
        };
      },
    typ,
  );
