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

let unlimited = () => ();
let rec in_exp = (~visit=unlimited, env: Environment.t(Exp.t), exp: Exp.t) => {
  let free = Exp.free_vars(exp);
  go(~visit, free, prepare(~visit, env, free), exp);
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
and prepare =
    (~visit=unlimited, env: Environment.t(Exp.t), free: list(Var.t)) => {
  let inserted =
    List.filter_map(free, ~f=y =>
      switch (Environment.lookup(env, y)) {
      | Some({ term: Var(x), _ }) when String.equal(x, y) => None
      | Some(v) => Some((y, in_exp(~visit, Environment.empty, v)))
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

and go =
    (~visit=unlimited, avoid: avoid, env: Environment.t(Exp.t), exp: Exp.t) =>
  Exp.map_term(
    ~f_typ=_ => in_typ(~visit, avoid, env),
    ~f_exp=
      (cont, e) => {
        visit();
        let (term, rewrap) = Exp.unwrap(e);
        switch (term) {
        // Variables: lookup if bound. `prepare` (or `in_pat`, for a
        // binder) has already normalised the value.
        | Var(x) =>
          switch (Environment.lookup(env, x)) {
          | Some({ term: Var(y), _ }) when String.equal(y, x) => e
          | Some(e) =>
            /* Prepared values are copied at each use. Charge those copies
               to the same budget as the captured closure. */
            if (!phys_equal(visit, unlimited)) {
              ignore(
                Exp.map_term(
                  ~f_exp=
                    (cont, e) => {
                      visit();
                      cont(e);
                    },
                  e,
                ),
              );
            };
            Exp.replace_all_ids(e);
          | None => e
          }

        | DrvQuote(drv, sort) => DrvQuote(in_drv(env, drv), sort) |> rewrap

        // Forms with environments: look up in new environment
        | Closure(env, e) => in_exp(~visit, env, e)
        | FixF(p, e, Some(env)) =>
          in_exp(~visit, env, FixF(p, e, None) |> rewrap)
        | Fun(p, e, t, n) =>
          let t' = Option.map(~f=in_typ(~visit, avoid, env), t);
          let (env', p') = in_pat(~visit, avoid, env, env, p);
          Fun(p', go(~visit, avoid, env', e), t', n) |> rewrap;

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
          let (env', p') = in_pat(~visit, avoid, env, env, p);
          Let(p', go(~visit, avoid, env, e1), go(~visit, avoid, env', e2))
          |> rewrap;
        | Match(e, cases) =>
          Match(
            go(~visit, avoid, env, e),
            cases
            |> List.map(~f=((p, e)) => {
                 let (env', p') = in_pat(~visit, avoid, env, env, p);
                 (p', go(~visit, avoid, env', e));
               }),
          )
          |> rewrap
        | FixF(p, e, None) =>
          let (env', p') = in_pat(~visit, avoid, env, env, p);
          FixF(p', go(~visit, avoid, env', e), None) |> rewrap;
        | Theorem(p, e1, e2) =>
          let (env', p') = in_pat(~visit, avoid, env, env, p);
          Theorem(
            p',
            go(~visit, avoid, env, e1),
            go(~visit, avoid, env', e2),
          )
          |> rewrap;
        | Forall(pat, e) =>
          let (env', pat') = in_pat(~visit, avoid, env, env, pat);
          Forall(pat', go(~visit, avoid, env', e)) |> rewrap;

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
 * further out. One that stands for a variable that can be quoted (`$y`) takes
 * the name of that: a renamed binder, or a variable without a definition, which
 * then is what is not found. One that stands for any other variable is not
 * found: that has no definition, and its name would look like a variable of the
 * derivation, or keep the quoted one, which the stepper may have renamed. */
and in_drv = (env: Environment.t(Exp.t), drv: Drv.Any.t): Drv.Any.t => {
  let rec unquoted = (d: Exp.t): DrvTermBase.unquoted =>
    switch (d.term) {
    | DrvQuote(drv, _) => Term(drv)
    | Var(y) =>
      String.is_prefix(y, ~prefix="$") ? Name(y) : NoTerm(AbbrNotFound)
    /* The evaluator has one around a variable without a definition. */
    | Closure(_, d) => unquoted(d)
    /* Such a variable keeps the annotation of the name. A derivation term does
       so only where it is not of that type. */
    | Asc(d, _) =>
      switch (unquoted(d)) {
      | Term(_) => NoTerm(AbbrNotDrvTerm)
      | (Name(_) | NoTerm(_)) as variable => variable
      }
    /* Only what is final comes here, as the stepper does not offer to bind a
       quoted name before that (EvaluatorStep.binds_quoted). So any other form
       is no derivation term and does not become one. */
    | _ => NoTerm(AbbrNotDrvTerm)
    };
  Drv.Any.map_quoted(
    x =>
      Environment.lookup(env, x)
      |> Option.value_map(~default=DrvTermBase.Name(x), ~f=unquoted),
    drv,
  );
}

// Updates a pattern to avoid variable capture
and in_pat =
    (
      ~visit=unlimited,
      avoid: avoid,
      env_outer: Environment.t(Exp.t), // The environment outside the binding form, used in ProofOfs
      env_acc: Environment.t(Exp.t), // The environment being built up to avoid capture
      p: Pat.t,
    )
    : (Environment.t(Exp.t), Pat.t) => {
  visit();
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
    let (env', p1') = in_pat(~visit, avoid, env_outer, env_acc, p1);
    (env', Parens(p1') |> Pat.fresh);
  | Projector(data, p1) =>
    let (env', p1') = in_pat(~visit, avoid, env_outer, env_acc, p1);
    (env', Projector(data, p1') |> Pat.fresh);
  | Tuple(l) =>
    let (env', l') =
      List.fold_map(
        l,
        ~init=env_acc,
        ~f=(env_acc, entry) => {
          let (env_new, p_new) =
            in_pat(
              ~visit,
              avoid,
              env_outer,
              env_acc,
              TupleEntry.value(entry),
            );
          (env_new, TupleEntry.map(_ => p_new, entry));
        },
      );
    (env', Tuple(l') |> Pat.fresh);
  | ListLit(l) =>
    let (env', l') =
      List.fold_map(l, ~init=env_acc, ~f=in_pat(~visit, avoid, env_outer));
    (env', ListLit(l') |> Pat.fresh);
  | Cons(p1, p2) =>
    let (env', p1') = in_pat(~visit, avoid, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(~visit, avoid, env_outer, env', p2);
    (env'', Cons(p1', p2') |> Pat.fresh);
  | Ap(p1, p2) =>
    let (env', p1') = in_pat(~visit, avoid, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(~visit, avoid, env_outer, env', p2);
    (env'', Ap(p1', p2') |> Pat.fresh);
  | Asc(p1, t) =>
    let t' = in_typ(~visit, avoid, env_outer, t);
    let (env', p1') = in_pat(~visit, avoid, env_outer, env_acc, p1);
    (env', Asc(p1', t') |> Pat.fresh);
  };
}

/* Only an expression in the type has anything to substitute for. */
and in_typ =
    (~visit=unlimited, avoid: avoid, env: Environment.t(Exp.t), typ: Typ.t) =>
  Typ.map_term(
    ~f_exp=_ => go(~visit, avoid, env),
    ~f_pat=
      (_, _) =>
        failwith("patterns should be handled separately in substitution"),
    typ,
  );

exception Expansion_limit;

let in_exp_bounded = (~max_nodes, env, exp) => {
  let remaining = ref(max_nodes);
  let visit = () => {
    if (remaining^ <= 0) {
      raise(Expansion_limit);
    };
    remaining := remaining^ - 1;
  };
  try(Some(in_exp(~visit, env, exp))) {
  | Expansion_limit => None
  };
};

let in_exp = in_exp(~visit=unlimited);
