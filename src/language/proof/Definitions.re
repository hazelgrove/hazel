/* The program's definitions, as a proof sees them.
 *
 * Goals and facts hold the values of the program's definitions, closed:
 * a theorem's statement, the facts in its namespace and every expression
 * a proof writes are read with the definitions in scope substituted
 * (`read`). A proof variable is bound to itself, and a builtin keeps its
 * name, which the evaluator and the axioms know it by. A goal is shown,
 * and written back into the proof, with each value that is a definition
 * folded back to its name (`fold`). */

let is_definition = (env: Environment.t(Exp.t), x: Var.t): bool =>
  switch (Environment.lookup(env, x)) {
  | Some({term: Var(y), _}) => !String.equal(y, x)
  | Some({term: BuiltinFun(y), _}) => !String.equal(y, x)
  | Some(_) => true
  | None => false
  };

/* `e` with each builtin that `env` binds to itself written as its name. */
let name_builtins = (env: Environment.t(Exp.t), e: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (Exp.term_of(e)) {
        | BuiltinFun(x) when !is_definition(env, x) =>
          Var(x) |> snd(Exp.unwrap(e))
        | _ => continue(e)
        },
    e,
  );

/* A fixpoint unrolled once: its lambda with its own calls inlined. */
let unrolled = (e: Exp.t): Exp.t => {
  let e = Substitution.in_exp(Environment.empty, e);
  switch (Exp.term_of(e)) {
  | FixF(p, body, _) =>
    switch (ProofSyntax.pat_to_name(p)) {
    | Some(f) =>
      Substitution.in_exp(Environment.of_bindings([(f, e)]), body)
    | None => e
    }
  | _ => e
  };
};

/* A recursive function's value as its fixpoint, where it is the fixpoint
 * unrolled once, as evaluation leaves it. The statics name a recursive
 * function `f+`, and its fixpoint's lambda has the same name. */
let rolled = (value: Exp.t): Exp.t =>
  switch (Exp.term_of(value)) {
  | Fun(_, body, _, Some(name)) when String.is_suffix(name, ~suffix="+") =>
    let rec lambda_name = (e: Exp.t) =>
      switch (Exp.term_of(e)) {
      | Parens(e)
      | Asc(e, _) => lambda_name(e)
      | Fun(_, _, _, name) => name
      | _ => None
      };
    let found = ref(None);
    let _: Exp.t =
      Exp.map_term(
        ~f_exp=
          (continue, e) =>
            switch (Exp.term_of(e)) {
            | FixF(_, f, _)
                when
                  Option.is_none(found^)
                  && Option.equal(String.equal, lambda_name(f), Some(name)) =>
              found := Some(e);
              e;
            | _ => continue(e)
            },
        body,
      );
    switch (found^) {
    | Some(fix) when Equality.ignoring_ascriptions.exp(unrolled(fix), value) =>
      Exp.term_of(fix) |> snd(Exp.unwrap(value))
    | Some(_)
    | None => value
    };
  | _ => value
  };

/* `e` with no closures and each recursive function rolled, as a goal is
 * kept after a step. */
let close = (env: Environment.t(Exp.t), e: Exp.t): Exp.t =>
  Substitution.in_exp(Environment.empty, e)
  |> name_builtins(env)
  |> Exp.map_term(~f_exp=(continue, e) => continue(rolled(e)));

/* What is worked out about the definitions of the environment used last:
 * a proof reads and folds many expressions in one scope, and closing a
 * definition, or unrolling it, takes time in its size. Substitution
 * freshens a value's ids each time it inserts it, so a closed value can
 * be shared. */
type cache = {
  env: Environment.t(Exp.t),
  closed: Stdlib.Hashtbl.t(Var.t, Exp.t),
  forms: Stdlib.Hashtbl.t(Var.t, list(Exp.t)),
};

let cache: ref(option(cache)) = ref(None);

let cached = (env: Environment.t(Exp.t)): cache =>
  switch (cache^) {
  | Some(c) when phys_equal(c.env, env) => c
  | Some(_)
  | None =>
    let c = {
      env,
      closed: Stdlib.Hashtbl.create(8),
      forms: Stdlib.Hashtbl.create(8),
    };
    cache := Some(c);
    c;
  };

let memo = (table, key, compute) =>
  switch (Stdlib.Hashtbl.find_opt(table, key)) {
  | Some(v) => v
  | None =>
    let v = compute();
    Stdlib.Hashtbl.add(table, key, v);
    v;
  };

/* `e` with the definitions in `env` substituted, each closed (`close`).
 * A name's ids stay on the value put in its place, so the statics' type
 * for the name types the value. */
let read = (env: Environment.t(Exp.t), e: Exp.t): Exp.t => {
  let bindings =
    Exp.free_vars(e)
    |> List.dedup_and_sort(~compare=String.compare)
    |> List.filter_map(~f=x =>
         switch (Environment.lookup(env, x)) {
         | Some(_) when !is_definition(env, x) =>
           Some((x, Exp.fresh(Var(x))))
         | Some(v) =>
           Some((x, memo(cached(env).closed, x, () => close(env, v))))
         | None => None
         }
       );
  Substitution.in_exp(~keep_ids=true, Environment.of_bindings(bindings), e)
  |> name_builtins(env);
};

/* The value `x` is defined as, closed and with fresh ids. */
let value = (env: Environment.t(Exp.t), x: Var.t): option(Exp.t) =>
  is_definition(env, x) ? Some(read(env, Exp.fresh(Var(x)))) : None;

/* The definition in `env` a function value is, if any: evaluating
 * `len(x :: xs)` leaves the recursive call as `len`'s fixpoint, or that
 * fixpoint unrolled once. Candidates are found by the name the elaborator
 * gives a function (`len+` for a recursive one), and must equal the
 * definition, or its fixpoint unrolled once, up to alpha. */
let named = (env: Environment.t(Exp.t)): (Exp.t => option(Var.t)) => {
  let defines = (name: Var.t, found: Exp.t): bool => {
    let definition =
      memo(cached(env).forms, name, () =>
        switch (value(env, name)) {
        | Some(value) => [value, unrolled(value)]
        | None => []
        }
      );
    List.exists(definition, ~f=form => Equality.semantic.exp(found, form));
  };
  let strip = (suffix: string, name: Var.t): Var.t => {
    let n = ref(String.length(name));
    while (n^ > 0
           && String.equal(String.sub(name, ~pos=n^ - 1, ~len=1), suffix)) {
      decr(n);
    };
    String.sub(name, ~pos=0, ~len=n^);
  };
  /* A builtin's fixpoint has no elaborated name, so its binder's is used,
   * without the primes substitution adds to avoid capture. */
  let rec fn_name = (e: Exp.t): option(Var.t) =>
    switch (Exp.term_of(e)) {
    | Closure(_, inner)
    | Parens(inner) => fn_name(inner)
    | FixF(p, inner, _) =>
      switch (fn_name(inner)) {
      | Some(_) as name => name
      | None => ProofSyntax.pat_to_name(p) |> Option.map(~f=strip("'"))
      }
    | Fun(_, _, _, Some(name)) => Some(strip("+", name))
    | Fun(_, _, _, None)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Wildcard(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | Constructor(_)
    | TypFun(_)
    | Tuple(_)
    | Label(_)
    | ExplicitNonlabel
    | TupLabel(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | Let(_)
    | Theorem(_)
    | Forall(_)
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
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | Module(_)
    | Standard(_)
    | ModuleExp(_)
    | Projector(_) => None
    };
  e =>
    switch (fn_name(e)) {
    | Some(name) when defines(name, e) => Some(name)
    | Some(_)
    | None => None
    };
};

/* `e` with each function value that is a definition in `env` (`named`)
 * written as the definition's name, so `1 + len(xs)` rather than the
 * fixpoint. A value is folded only where the name means that definition,
 * so not under a binder of `e` with the same name. A name keeps the ids
 * of the value it replaces, so a part found in `e` is found by its id in
 * the result. */
let fold = (env: Environment.t(Exp.t), e: Exp.t): Exp.t => {
  let named = named(env);
  let rec go = (bound: list(Var.t), e: Exp.t): Exp.t =>
    Exp.map_term(~f_exp=f_exp(bound), e)
  and f_exp = (bound, continue, e: Exp.t): Exp.t => {
    let (term, rewrap) = Exp.unwrap(e);
    let under = (p: Pat.t) => go(Pat.bound_vars(p) @ bound);
    switch (named(e)) {
    | Some(name) when !List.mem(bound, name, ~equal=String.equal) =>
      Var(name) |> rewrap
    | Some(_)
    | None =>
      switch (term) {
      | Fun(p, body, t, n) => Fun(p, under(p, body), t, n) |> rewrap
      | FixF(p, body, env) => FixF(p, under(p, body), env) |> rewrap
      | Forall(p, body) => Forall(p, under(p, body)) |> rewrap
      | Let(p, def, body) =>
        Let(p, go(bound, def), under(p, body)) |> rewrap
      | Match(scrut, rules) =>
        Match(
          go(bound, scrut),
          List.map(~f=((p, branch)) => (p, under(p, branch)), rules),
        )
        |> rewrap
      /* Names in a closure's body resolve in its own environment. */
      | Closure(_) => e
      | _ => continue(e)
      }
    };
  };
  go([], e);
};
