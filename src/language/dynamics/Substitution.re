/*

    _____       __         __  _ __        __  _
   / ___/__  __/ /_  _____/ /_(_) /___  __/ /_(_)___  ____
   \__ \/ / / / __ \/ ___/ __/ / __/ / / / __/ / __ \/ __ \
  ___/ / /_/ / /_/ (__  ) /_/ / /_/ /_/ / /_/ / /_/ / / / /
 /____/\__,_/_.___/____/\__/_/\__/\__,_/\__/_/\____/_/ /_/


 This file defines capture-avoiding substitution of EXPRESSIONS into every sort.

 Binders are renamed by in_pat, which renames every binder whose name the
 environment lists. So that a binder never captures a name free in a value
 put under it, in_exp first lists each such name as v ↦ v. A renamed
 binder's new name avoids every listed name and every name free in the
 expression, so that it captures nothing either.

 POSTCONDITIONS:
  - The resulting expression never contains closures (so this can be used to remove closures after evaluation)

 KNOWN LIMITATIONS:
  - A binder is renamed whenever the environment lists its name, even
    when it would capture nothing.
  - A closure, or a FixF carrying an environment, inside the expression
    itself, rather than in a value put into it, is not looked into when
    listing names, so a binder above it can capture a name free in its
    environment (#3019).
 */

/* The names a renamed binder must not take, besides those the environment
 * lists: the ones free in the expression. */
type avoid = list(Var.t);

let rec in_exp = (env: Environment.t(Exp.t), exp: Exp.t) => {
  let free = Exp.free_vars(exp);
  go(free, prepare(env, free), exp);
}

/* `env` ready for `go` on an expression whose free names are `free`: each
 * value it puts in the expression is normalised once, here, so `go`
 * inserts it as it is, and each name v free in such a value is listed as
 * v ↦ v, unless `env` already lists it. Normalising a value again at each
 * insertion would take time exponential in the depth of a chain of
 * closures. Only free names are looked up: `go` never inserts the value of
 * a name a binder in the expression shadows, so normalising it would be
 * wasted, and exponential again when such values shadow names in turn.
 * (`Exp.free_vars` can list a bound name as free, which only costs time.) */
and prepare = (env: Environment.t(Exp.t), free: list(Var.t)) => {
  let inserted =
    List.filter_map(free, ~f=y =>
      switch (Environment.lookup(env, y)) {
      | Some({ term: Var(x), _ }) when String.equal(x, y) => None
      | Some(v) => Some((y, in_exp(Environment.empty, v)))
      | None => None
      }
    );
  List.concat_map(inserted, ~f=((_, v)) => Exp.free_vars(v))
  |> List.filter(~f=x => Option.is_none(Environment.lookup(env, x)))
  |> List.dedup_and_sort(~compare=String.compare)
  |> List.fold(~init=Environment.add_bindings(env, inserted), ~f=(env, x) =>
       Environment.extend(env, (x, Exp.fresh(Var(x))))
     );
}

and go = (avoid: avoid, env: Environment.t(Exp.t), exp: Exp.t) =>
  Exp.map_term(
    ~f_typ=_ => in_typ(avoid, env),
    ~f_exp=
      (cont, e) => {
        let (term, rewrap) = Exp.unwrap(e);
        switch (term) {
        // Variables: lookup if bound. `prepare` (or `in_pat`, for a
        // binder) has already normalised the value.
        | Var(x) =>
          switch (Environment.lookup(env, x)) {
          | Some({ term: Var(y), _ }) when String.equal(y, x) => e
          | Some(e) => Exp.replace_all_ids(e)
          | None => e
          }

        | DrvQuote(drv, sort) => DrvQuote(in_drv(env, drv), sort) |> rewrap

        // Forms with environments: look up in new environment
        | Closure(env, e) => in_exp(env, e)
        | FixF(p, e, Some(env)) => in_exp(env, FixF(p, e, None) |> rewrap)
        | Fun(p, e, t, n) =>
          let t' = Option.map(~f=in_typ(avoid, env), t);
          let (env', p') = in_pat(avoid, env, env, p);
          Fun(p', go(avoid, env', e), t', n) |> rewrap;

        // Cases with binders: remove binder from env
        /* The binder scopes over the body only, so the definition is
           substituted in the OUTER env. In env', a binder that in_pat
           renamed away from capture (x to x') maps x to x' there too, so
           `let x = f(x) in ...` became `let x' = f(x') in ...`: the
           definition's x, which means the outer one, went unbound. A
           recursive let is no exception: its definition is elaborated to a
           FixF, which binds the name itself. */
        | Let(p, e1, e2) =>
          let (p, e1) = SugaredLet.desugar(p, e1);
          let (env', p') = in_pat(avoid, env, env, p);
          Let(p', go(avoid, env, e1), go(avoid, env', e2)) |> rewrap;
        | Match(e, cases) =>
          Match(
            go(avoid, env, e),
            cases
            |> List.map(~f=((p, e)) => {
                 let (env', p') = in_pat(avoid, env, env, p);
                 (p', go(avoid, env', e));
               }),
          )
          |> rewrap
        | FixF(p, e, None) =>
          let (env', p') = in_pat(avoid, env, env, p);
          FixF(p', go(avoid, env', e), None) |> rewrap;
        | Theorem(p, e1, e2) =>
          let (env', p') = in_pat(avoid, env, env, p);
          Theorem(p', go(avoid, env, e1), go(avoid, env', e2)) |> rewrap;
        | Forall(pat, e) =>
          let (env', pat') = in_pat(avoid, env, env, pat);
          Forall(pat', go(avoid, env', e)) |> rewrap;

        // Other cases: recurse
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | DynamicErrorHole(_)
        | Deferral(_)
        | Atom(_)
        | ListLit(_)
        | Constructor(_)
        | TypFun(_)
        | Tuple(_)
        | TupleExtension(_)
        | LabelLit(_)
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
        | BinOp(_)
        | BuiltinFun(_)
        | Asc(_)
        | LivelitName(_)
        | ProofObject(_)
        | Undefined
        | Module(_)
        | ModuleExp(_) => cont(e)
        };
      },
    exp,
  )

/* The derivation terms that `drv` quotes by name, put in place of the names,
 * for the evaluator (in Transition) and the stepper alike. A name that the
 * environment does not have stays: for the stepper it can still be bound
 * further out. */
and in_drv = (env: Environment.t(Exp.t), drv: Drv.Any.t): Drv.Any.t => {
  let quoted =
      (
        type term,
        x: Var.t,
        ~quote: Var.t => term,
        ~hole: DrvTermBase.type_hole => term,
        ~term_of: Drv.Any.t => option(term),
      )
      : term =>
    switch (Environment.lookup(env, x)) {
    | None => quote(x)
    | Some({ term: Var(y), _ }) => quote(y)
    | Some({ term: DrvQuote(drv, _), _ }) =>
      Option.value(term_of(drv), ~default=hole(AbbrNotDrvTerm))
    | Some(_) => hole(AbbrNotDrvTerm)
    };
  Drv.Any.map_term(
    ~f_exp=
      (cont, e) =>
        switch (e.term) {
        | Quote(x) => {
            ...e,
            term:
              quoted(
                x,
                ~quote=(x): Drv.Exp.term => Quote(x),
                ~hole=(h): Drv.Exp.term => Hole(h),
                ~term_of=
                  fun
                  | Exp({ term, _ }) => Some(term)
                  | Pat(_)
                  | Typ(_)
                  | TPat(_) => None,
              ),
          }
        /* No other form is a name that is quoted. */
        | _ => cont(e)
        },
    ~f_pat=
      (cont, p) =>
        switch (p.term) {
        | Quote(x) => {
            ...p,
            term:
              quoted(
                x,
                ~quote=(x): Drv.Pat.term => Quote(x),
                ~hole=(h): Drv.Pat.term => Hole(h),
                ~term_of=
                  fun
                  | Pat({ term, _ }) => Some(term)
                  | Exp(_)
                  | Typ(_)
                  | TPat(_) => None,
              ),
          }
        /* No other form is a name that is quoted. */
        | _ => cont(p)
        },
    ~f_typ=
      (cont, t) =>
        switch (t.term) {
        | Quote(x) => {
            ...t,
            term:
              quoted(
                x,
                ~quote=(x): Drv.Typ.term => Quote(x),
                ~hole=(h): Drv.Typ.term => Hole(h),
                ~term_of=
                  fun
                  | Typ({ term, _ }) => Some(term)
                  | Exp(_)
                  | Pat(_)
                  | TPat(_) => None,
              ),
          }
        /* No other form is a name that is quoted. */
        | _ => cont(t)
        },
    ~f_tpat=
      (cont, tp) =>
        switch (tp.term) {
        | Quote(x) => {
            ...tp,
            term:
              quoted(
                x,
                ~quote=(x): Drv.TPat.term => Quote(x),
                ~hole=(h): Drv.TPat.term => Hole(h),
                ~term_of=
                  fun
                  | TPat({ term, _ }) => Some(term)
                  | Exp(_)
                  | Pat(_)
                  | Typ(_) => None,
              ),
          }
        /* No other form is a name that is quoted. */
        | _ => cont(tp)
        },
    drv,
  );
}

// Updates a pattern to avoid variable capture
and in_pat =
    (
      avoid: avoid,
      env_outer: Environment.t(Exp.t), // The environment outside the binding form, used in ProofOfs
      env_acc: Environment.t(Exp.t), // The environment being built up to avoid capture
      p: Pat.t,
    )
    : (Environment.t(Exp.t), Pat.t) => {
  switch (p |> Pat.term_of) {
  // Variables: special case
  | Var(x) =>
    let listed = x => Option.is_some(Environment.lookup(env_acc, x));
    if (!listed(x)) {
      (env_acc |> Environment.extend(_, (x, Exp.fresh(Var(x)))), p);
    } else {
      let rec fresh = x =>
        listed(x) || List.mem(avoid, x, ~equal=String.equal)
          ? fresh(Var.next_name(x)) : x;
      let x' = fresh(Var.next_name(x));
      (
        env_acc
        |> Environment.extend(_, (x, Exp.fresh(Var(x'))))
        |> Environment.extend(_, (x', Exp.fresh(Var(x')))),
        Var(x') |> Pat.fresh,
      );
    };

  // Atomic forms
  | Atom(_) => (env_acc, p)
  | Wild => (env_acc, p)
  | Invalid(_) => (env_acc, p)
  | EmptyHole => (env_acc, p)
  | MultiHole(_) => (env_acc, p)
  | Constructor(_, _) => (env_acc, p)
  | LabelLit(_) => (env_acc, p)

  // Containers: recurse one at a time
  | Parens(p1) =>
    let (env', p1') = in_pat(avoid, env_outer, env_acc, p1);
    (env', Parens(p1') |> Pat.fresh);
  | Projector(data, p1) =>
    let (env', p1') = in_pat(avoid, env_outer, env_acc, p1);
    (env', Projector(data, p1') |> Pat.fresh);
  | Tuple(l) =>
    let (env', l') =
      List.fold_map(
        l,
        ~init=env_acc,
        ~f=(env_acc, entry) => {
          let (env_new, p_new) =
            in_pat(avoid, env_outer, env_acc, TupleEntry.value(entry));
          (env_new, TupleEntry.map(_ => p_new, entry));
        },
      );
    (env', Tuple(l') |> Pat.fresh);
  | ListLit(l) =>
    let (env', l') =
      List.fold_map(l, ~init=env_acc, ~f=in_pat(avoid, env_outer));
    (env', ListLit(l') |> Pat.fresh);
  | Cons(p1, p2) =>
    let (env', p1') = in_pat(avoid, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(avoid, env_outer, env', p2);
    (env'', Cons(p1', p2') |> Pat.fresh);
  | Ap(p1, p2) =>
    let (env', p1') = in_pat(avoid, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(avoid, env_outer, env', p2);
    (env'', Ap(p1', p2') |> Pat.fresh);
  | Asc(p1, t) =>
    let t' = in_typ(avoid, env_outer, t);
    let (env', p1') = in_pat(avoid, env_outer, env_acc, p1);
    (env', Asc(p1', t') |> Pat.fresh);
  };
}

and in_typ = (avoid: avoid, env: Environment.t(Exp.t), typ: Typ.t) =>
  Typ.map_term(
    ~f_exp=_ => go(avoid, env),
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
        | Label(_)
        | Parens(_)
        | Projector(_)
        | Rec(_, _)
        | Poly(_, _)
        | ProdProjection(_, _)
        | ProdExtension(_, _)
        | ProofOf(_)
        | Sig(_)
        | DrvQuoteTy(_) => cont(t)
        };
      },
    typ,
  );
