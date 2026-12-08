/*

    _____       __         __  _ __        __  _
   / ___/__  __/ /_  _____/ /_(_) /___  __/ /_(_)___  ____
   \__ \/ / / / __ \/ ___/ __/ / __/ / / / __/ / __ \/ __ \
  ___/ / /_/ / /_/ (__  ) /_/ / /_/ /_/ / /_/ / /_/ / / / /
 /____/\__,_/_.___/____/\__/_/\__/\__,_/\__/_/\____/_/ /_/


 This file defines capture-avoiding substitution of EXPRESSIONS into every sort.

 RENAMING: a binder is renamed only when it would capture a free variable
 of a value substituted under it, that is, when the binder's name is free
 in env(y) for some y that occurs free in the binder's scope. Shadowing a
 substituted variable, shadowing an outer binder and binding a name twice
 in one pattern rename nothing. A renamed binder takes the first of x',
 x'', ... that names nothing in its scope (free or bound) and nothing in a
 substituted value, so it neither captures nor forces another rename.

 Entries that map a variable to itself are allowed and have no effect.
 When every value in the environment is closed, nothing is renamed.

 POSTCONDITIONS:
  - The resulting expression never contains closures (so this can be used to remove closures after evaluation)

 KNOWN LIMITATIONS:
  - Names inside a Closure's environment are not seen when deciding
    renames, so a variable free only there can still be captured:
    `let f = (fun z -> fun w -> z)(x) in fun x -> f` gives
    `fun x -> fun w -> x`. See issue #3019.
 */

/* Every variable name in `e`, free or bound, in expressions and patterns. */
let names = (e: Exp.t): list(Var.t) => {
  let found = ref([]);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (Exp.term_of(e)) {
          | Var(y) => found := [y, ...found^]
          | _ => ()
          };
          continue(e);
        },
      ~f_pat=
        (continue, p) => {
          switch (Pat.term_of(p)) {
          | Var(y) => found := [y, ...found^]
          | _ => ()
          };
          continue(p);
        },
      e,
    );
  found^;
};

let is_self = (x: Var.t, v: Exp.t): bool =>
  switch (Exp.term_of(v)) {
  | Var(y) => String.equal(x, y)
  | _ => false
  };

/* For each name in a substituted value, the variables whose value
 * mentions it. A binder can only capture a name listed here. */
type mentions = Util.Maps.StringMap.t(list(Var.t));

let mentions_of = (env: Environment.t(Exp.t)): mentions =>
  Environment.fold(
    ((y, v), acc) =>
      is_self(y, v)
        ? acc
        : List.fold_left(
            ~f=
              (acc, n) =>
                Util.Maps.StringMap.update(
                  n,
                  ys => Some([y, ...Option.value(ys, ~default=[])]),
                  acc,
                ),
            ~init=acc,
            names(v),
          ),
    Util.Maps.StringMap.empty,
    env,
  );

let rec in_exp = (env: Environment.t(Exp.t), exp: Exp.t) =>
  go(env, lazy(mentions_of(env)), exp)

and go = (env: Environment.t(Exp.t), mentions: Lazy.t(mentions), exp: Exp.t) =>
  Exp.map_term(
    ~f_typ=_ => in_typ(env),
    ~f_exp=
      (cont, e) => {
        let (term, rewrap) = Exp.unwrap(e);
        let bind = (p, scope) => bind(env, mentions, p, scope);
        switch (term) {
        // Variables: lookup if bound
        | Var(x) =>
          switch (Environment.lookup(env, x)) {
          | Some(v) when is_self(x, v) => e
          | Some(e) => e |> Exp.replace_all_ids |> in_exp(Environment.empty)
          | None => e
          }

        // Forms with environments: look up in new environment
        | Closure(env, e) => in_exp(env, e)
        | FixF(p, e, Some(env)) => in_exp(env, FixF(p, e, None) |> rewrap)

        // Binding forms. A let's or theorem's binder scopes over its body
        // only, so its definition is substituted in the OUTER env. A
        // recursive let is no exception: its definition is elaborated to a
        // FixF, which binds the name itself.
        | Fun(p, e, t, n) =>
          let t' = Option.map(~f=in_typ(env), t);
          let (env', mentions', p') = bind(p, [e]);
          Fun(p', go(env', mentions', e), t', n) |> rewrap;
        | FixF(p, e, None) =>
          let (env', mentions', p') = bind(p, [e]);
          FixF(p', go(env', mentions', e), None) |> rewrap;
        | Let(p, e1, e2) =>
          let (env', mentions', p') = bind(p, [e2]);
          Let(p', go(env, mentions, e1), go(env', mentions', e2)) |> rewrap;
        | Match(e, cases) =>
          Match(
            go(env, mentions, e),
            cases
            |> List.map(~f=((p, e)) => {
                 let (env', mentions', p') = bind(p, [e]);
                 (p', go(env', mentions', e));
               }),
          )
          |> rewrap
        | Theorem(p, e1, e2) =>
          let (env', mentions', p') = bind(p, [e2]);
          Theorem(p', go(env, mentions, e1), go(env', mentions', e2))
          |> rewrap;
        | Forall(pat, e) =>
          let (env', mentions', pat') = bind(pat, [e]);
          Forall(pat', go(env', mentions', e)) |> rewrap;

        // Other cases: recurse
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | DynamicErrorHole(_)
        | Deferral(_)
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

/* The pattern `p` binds over `scope`. Returns the environment and
 * mentions for `scope`, and the pattern, with each binder that would
 * capture renamed. Types in the pattern are substituted in the outer `env`.
 * A rename x to x' is itself a substitution of x' for x, so x' joins the
 * mentions: a binder under it can't take the name x' too. */
and bind =
    (
      env: Environment.t(Exp.t),
      mentions: Lazy.t(mentions),
      p: Pat.t,
      scope: list(Exp.t),
    )
    : (Environment.t(Exp.t), Lazy.t(mentions), Pat.t) => {
  let bound =
    List.dedup_and_sort(~compare=String.compare, Pat.bound_vars(p));
  let is_bound = x => List.mem(bound, x, ~equal=String.equal);
  /* Would binder `x` capture? Only if some y, not shadowed here and free in
   * the scope, maps to a value in which x is free. */
  let captures = x =>
    switch (Util.Maps.StringMap.find_opt(x, Lazy.force(mentions))) {
    | None => false
    | Some(ys) =>
      List.exists(ys, ~f=y =>
        !is_bound(y)
        && (
          switch (Environment.lookup(env, y)) {
          | Some(v) => !is_self(y, v) && Exp.occurs_free_any([x], v)
          | None => false
          }
        )
        && List.exists(scope, ~f=Exp.occurs_free_any([y]))
      )
    };
  let capturing = List.filter(bound, ~f=captures);
  let renames =
    switch (capturing) {
    | [] => []
    | _ =>
      let taken =
        ref(
          bound
          @ List.concat_map(scope, ~f=names)
          @ Util.Maps.StringMap.fold(
              (n, _, acc) => [n, ...acc],
              Lazy.force(mentions),
              [],
            ),
        );
      List.map(
        capturing,
        ~f=x => {
          let x' = Var.free_name(Var.next_name(x), taken^);
          taken := [x', ...taken^];
          (x, x');
        },
      );
    };
  let env' =
    List.fold_left(
      bound,
      ~init=env,
      ~f=(env, x) => {
        let x' =
          List.Assoc.find(renames, x, ~equal=String.equal)
          |> Option.value(~default=x);
        Environment.extend(env, (x, Exp.fresh(Var(x'))));
      },
    );
  let p' =
    Pat.map_term(
      ~f_typ=(_, t) => in_typ(env, t),
      ~f_pat=
        (cont, p) =>
          switch (Pat.term_of(p)) {
          | Var(x) =>
            switch (List.Assoc.find(renames, x, ~equal=String.equal)) {
            | Some(x') =>
              let (_, rewrap) = Pat.unwrap(p);
              rewrap(Var(x'));
            | None => p
            }
          | _ => cont(p)
          },
      p,
    );
  let mentions' =
    switch (renames) {
    | [] => mentions
    | [_, ..._] =>
      lazy(
        List.fold_left(
          renames, ~init=Lazy.force(mentions), ~f=(acc, (x, x')) =>
          Util.Maps.StringMap.update(
            x',
            xs => Some([x, ...Option.value(xs, ~default=[])]),
            acc,
          )
        )
      )
    };
  (env', mentions', p');
}

and in_typ = (env: Environment.t(Exp.t), typ: Typ.t) =>
  Typ.map_term(
    ~f_exp=_ => in_exp(env),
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
        | ProofOf(_)
        | Sig(_)
        | DrvQuoteTy(_) => cont(t)
        };
      },
    typ,
  );
